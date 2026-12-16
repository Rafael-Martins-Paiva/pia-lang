module type S = sig
  type state

  val fail : code:string -> message:string -> Span.t -> 'a
  val current_span : state -> Span.t
  val check_op : state -> string -> bool
  val advance : state -> Token.t
  val match_op : state -> string -> bool
  val match_keyword : state -> string -> bool
  val match_indent : state -> bool
  val expect_op : state -> string -> unit
  val expect_type_ident : state -> string -> string
  val expect_ident : state -> string -> string
  val skip_newlines : state -> unit
  val get_position : state -> int
  val set_position : state -> int -> unit
  val fresh_elided_lifetime : state -> string
end

module Make (P : S) = struct
  let fail = P.fail
  let current_span = P.current_span
  let check_op = P.check_op
  let advance = P.advance
  let match_op = P.match_op
  let match_keyword = P.match_keyword
  let match_indent = P.match_indent
  let fresh_elided_lifetime = P.fresh_elided_lifetime
  let expect_op = P.expect_op
  let expect_type_ident = P.expect_type_ident
  let expect_ident = P.expect_ident
  let skip_newlines = P.skip_newlines
  let get_position = P.get_position
  let set_position = P.set_position

  let rec parse_type state =
    let atom () =
      if match_op state "'" then
        Ast.Named ("'" ^ expect_ident state "lifetime")
      else if match_op state "&" then (
        let lifetime, mutable_ =
          if match_op state "'" then begin
            let name = "'" ^ expect_ident state "lifetime name" in
            let mutable_ = match_keyword state "mut" in
            (name, mutable_)
          end else if match_keyword state "mut" then
            (fresh_elided_lifetime state, true)
          else (fresh_elided_lifetime state, false)
        in
        let inner = parse_type state in
        Ast.Apply
          ( "&" ^ lifetime ^ (if mutable_ then " mut" else ""),
            [ inner ] ))
      else if match_op state "(" then
        let first = parse_type state in
        if match_op state "," then
          let rec tuple accumulated =
            let item = parse_type state in
            let accumulated = item :: accumulated in
            if match_op state "," then tuple accumulated
            else (
              expect_op state ")";
              Ast.TupleOf (List.rev accumulated))
          in
          tuple [ first ]
        else (
          expect_op state ")";
          first)
      else
        let name = expect_type_ident state "type" in
        if match_op state "::" then
          let associated = expect_type_ident state "associated type name" in
          let projection_args =
            if match_op state "[" then
              if match_op state "]" then []
              else
                let rec args accumulated =
                  let arg = parse_type state in
                  let accumulated = arg :: accumulated in
                  if match_op state "," then args accumulated
                  else (
                    expect_op state "]";
                    List.rev accumulated)
                in
                args []
            else []
          in
          Ast.TypeProjection (name, associated, projection_args)
        else
          let rec qualified_name name =
            if match_op state "." then
              qualified_name
                (name ^ "." ^ expect_type_ident state "qualified type name")
            else name
          in
          let name = qualified_name name in
          match name with
          | "unit" -> Ast.Unit
          | "bool" -> Ast.Bool
          | "int" -> Ast.Int
          | "float" -> Ast.Float
          | "str" -> Ast.Str
          | "bytes" -> Ast.Bytes
          | "list" ->
              expect_op state "[";
              let argument = parse_type state in
              expect_op state "]";
              Ast.ListOf argument
          | "option" ->
              expect_op state "[";
              let argument = parse_type state in
              expect_op state "]";
              Ast.OptionOf argument
          | "result" ->
              expect_op state "[";
              let argument = parse_type state in
              expect_op state ",";
              let error_type = parse_type state in
              expect_op state "]";
              Ast.ResultOf (argument, error_type)
          | _ ->
              if match_op state "[" then
                let rec arguments accumulated =
                  let item = parse_type state in
                  let accumulated = item :: accumulated in
                  if match_op state "," then arguments accumulated
                  else (
                    expect_op state "]";
                    List.rev accumulated)
                in
                Ast.Apply
                  ( name,
                    if check_op state "]" then (
                      ignore (advance state);
                      [])
                    else arguments [] )
              else Ast.Named name
    in
    let left = atom () in
    if match_op state "->" then Ast.FunctionOf ([ left ], parse_type state)
    else left

  let parse_type_args state =
    if match_op state "[" then
      if match_op state "]" then []
      else
        let rec args accumulated =
          let type_expr = parse_type state in
          let accumulated = type_expr :: accumulated in
          if match_op state "," then args accumulated
          else (
            expect_op state "]";
            List.rev accumulated)
        in
        args []
    else []

  let parse_type_params_with_constraints state =
    if match_op state "[" then
      if match_op state "]" then []
      else
        let rec params accumulated =
          let name =
            if match_op state "'" then
              "'" ^ expect_ident state "lifetime parameter"
            else expect_type_ident state "type parameter"
          in
          let constraints =
            if match_op state ":" then
              let rec chain accumulated =
                let constraint_name =
                  if match_op state "'" then
                    "'" ^ expect_ident state "lifetime bound target"
                  else expect_type_ident state "type constraint"
                in
                let constraint_args = parse_type_args state in
                let accumulated =
                  (constraint_name, constraint_args) :: accumulated
                in
                if match_op state "+" then chain accumulated
                else List.rev accumulated
              in
              chain []
            else []
          in
          let accumulated = (name, constraints) :: accumulated in
          if match_op state "," then params accumulated
          else (
            expect_op state "]";
            List.rev accumulated)
        in
        params []
    else []

  let parse_type_params state =
    List.map fst (parse_type_params_with_constraints state)

  let add_type_param_constraint accumulated type_param constraint_name =
    let rec scan remaining reversed =
      match remaining with
      | [] -> List.rev ((type_param, [ constraint_name ]) :: reversed)
      | (name, constraints) :: rest when name = type_param ->
          List.rev reversed @ ((name, constraints @ [ constraint_name ]) :: rest)
      | entry :: rest -> scan rest (entry :: reversed)
    in
    scan accumulated []

  let parse_where_constraints state accumulated accumulated_args =
    let rec constraints accumulated accumulated_args =
      let type_param =
        if match_op state "'" then
          "'" ^ expect_ident state "lifetime parameter"
        else expect_type_ident state "type parameter"
      in
      expect_op state ":";
      let rec chain accumulated accumulated_args =
        let constraint_name =
          if match_op state "'" then
            "'" ^ expect_ident state "lifetime bound target"
          else expect_type_ident state "type constraint"
        in
        let constraint_args = parse_type_args state in
        let accumulated =
          add_type_param_constraint accumulated type_param constraint_name
        in
        let accumulated_args =
          (type_param, constraint_name, constraint_args) :: accumulated_args
        in
        if match_op state "+" then chain accumulated accumulated_args
        else (accumulated, accumulated_args)
      in
      let accumulated, accumulated_args = chain accumulated accumulated_args in
      if match_op state "," then constraints accumulated accumulated_args
      else (accumulated, List.rev accumulated_args)
    in
    let saved_position = get_position state in
    skip_newlines state;
    ignore (match_indent state);
    if match_keyword state "where" then constraints accumulated accumulated_args
    else (
      set_position state saved_position;
      (accumulated, accumulated_args))

  let parse_trait_type_params state =
    if match_op state "[" then
      if match_op state "]" then []
      else
        let rec params accumulated =
          let name = expect_type_ident state "trait type parameter" in
          if match_op state ":" then
            fail ~code:"E_PARSE_UNEXPECTED_TOKEN"
              ~message:"trait type parameters cannot have supertraits"
              (current_span state);
          let accumulated = name :: accumulated in
          if match_op state "," then params accumulated
          else (
            expect_op state "]";
            List.rev accumulated)
        in
        params []
    else []
end
