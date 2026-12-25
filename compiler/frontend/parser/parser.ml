type error = { code : string; message : string; span : Span.t }

exception Parse_error of error

let fail ~code ~message span = raise (Parse_error { code; message; span })

type state = {
  tokens : Token.t array;
  mutable position : int;
  file : string;
  mutable elided_counter : int;
  mutable pending_spans : (Ast.expression * Span.t) list;
  (* Nesting depth guard: expression/pattern/block recursion is
     unbounded in the grammar, so a hostile file with 100k nested
     parentheses (or `not not not …`, or deep block indentation)
     would overflow the OCaml stack — a crash in check/LSP/watch
     instead of a diagnostic. *)
  mutable expr_depth : int;
}

(* Expression spans are registered only after the whole file is
   parsed and its AST is promoted to the major heap (see [parse]):
   physical addresses of young minor-heap nodes move on collection,
   which would silently invalidate or collide span table keys. *)
let register_span state expression span =
  state.pending_spans <- (expression, span) :: state.pending_spans

(* Fresh synthetic lifetime for elided references (&T, &mut T,
   &x): unique per occurrence file-wide so each elided position
   infers its own parameter. *)
let fresh_elided_lifetime state =
  state.elided_counter <- state.elided_counter + 1;
  "'__elided" ^ string_of_int state.elided_counter

let current state =
  if state.position < Array.length state.tokens then
    state.tokens.(state.position)
  else state.tokens.(Array.length state.tokens - 1)

let current_span state = (current state).span

let max_expr_depth = 512

let enter_expr state =
  if state.expr_depth >= max_expr_depth then
    fail ~code:"E_PARSE_TOO_DEEP"
      ~message:"nesting too deep (maximum 512 levels)"
      (current_span state);
  state.expr_depth <- state.expr_depth + 1

let leave_expr state = state.expr_depth <- state.expr_depth - 1

let peek state offset =
  let index = min (state.position + offset) (Array.length state.tokens - 1) in
  state.tokens.(index)

let advance state =
  let token = current state in
  if state.position < Array.length state.tokens - 1 then
    state.position <- state.position + 1;
  token

let check_op state op =
  match (current state).kind with Token.Op found -> found = op | _ -> false

let check_keyword state keyword =
  match (current state).kind with
  | Token.Keyword found -> found = keyword
  | _ -> false

let check_newline state =
  match (current state).kind with Token.Newline -> true | _ -> false

let check_indent state =
  match (current state).kind with Token.Indent -> true | _ -> false

let check_dedent state =
  match (current state).kind with Token.Dedent -> true | _ -> false

let check_eof state =
  match (current state).kind with Token.Eof -> true | _ -> false

let match_op state op =
  if check_op state op then (
    ignore (advance state);
    true)
  else false

let match_keyword state keyword =
  if check_keyword state keyword then (
    ignore (advance state);
    true)
  else false

let match_indent state =
  if check_indent state then (
    ignore (advance state);
    true)
  else false

let match_dedent state =
  if check_dedent state then (
    ignore (advance state);
    true)
  else false

let expect_op state op =
  if match_op state op then ()
  else
    fail ~code:"E_PARSE_UNEXPECTED_TOKEN"
      ~message:
        ("expected `" ^ op ^ "`, found " ^ Token.kind_name (current state).kind)
      (current_span state)

let expect_keyword state keyword =
  if match_keyword state keyword then ()
  else
    fail ~code:"E_PARSE_UNEXPECTED_TOKEN"
      ~message:
        ("expected `" ^ keyword ^ "`, found "
        ^ Token.kind_name (current state).kind)
      (current_span state)

let expect_ident state what =
  match (current state).kind with
  | Token.Ident name ->
      ignore (advance state);
      name
  | _ ->
      fail ~code:"E_PARSE_UNEXPECTED_TOKEN"
        ~message:
          ("expected " ^ what ^ ", found "
          ^ Token.kind_name (current state).kind)
        (current_span state)

let expect_type_ident state what =
  match (current state).kind with
  | Token.Ident name ->
      ignore (advance state);
      name
  | Token.Keyword keyword
    when List.mem keyword [ "unit"; "bool"; "int"; "float"; "str"; "bytes" ] ->
      ignore (advance state);
      keyword
  | _ ->
      fail ~code:"E_PARSE_EXPECTED_TYPE"
        ~message:
          ("expected " ^ what ^ ", found "
          ^ Token.kind_name (current state).kind)
        (current_span state)

let expect_newline state =
  if check_newline state then ignore (advance state)
  else
    fail ~code:"E_PARSE_UNEXPECTED_TOKEN"
      ~message:
        ("expected end of line, found " ^ Token.kind_name (current state).kind)
      (current_span state)

let skip_newlines state =
  while check_newline state do
    ignore (advance state)
  done

let attribute_name = Parser_attributes.attribute_name
let split_payload = Parser_attributes.split_payload

let parse_attribute token =
  match token.Token.kind with
  | Token.Attribute raw ->
      let name, payload_raw = attribute_name raw in
      let payload =
        if String.trim payload_raw = "" then [] else split_payload payload_raw
      in
      { Ast.name; payload; span = Some token.span }
  | _ ->
      fail ~code:"E_PARSE_BAD_ATTRIBUTE" ~message:"expected attribute"
        token.span

module Types = Parser_types.Make (struct
  type nonrec state = state

  let fail = fail
  let current_span = current_span
  let check_op = check_op
  let advance = advance
  let match_op = match_op
  let match_keyword = match_keyword
  let match_indent = match_indent
  let expect_op = expect_op
  let expect_type_ident = expect_type_ident
  let expect_ident = expect_ident
  let skip_newlines = skip_newlines
  let get_position state = state.position
  let set_position state position = state.position <- position
  let fresh_elided_lifetime = fresh_elided_lifetime
end)

let rec parse_expression state =
  enter_expr state;
  Fun.protect
    ~finally:(fun () -> leave_expr state)
    (fun () ->
      let span = current_span state in
      let expression = parse_expression_inner state in
      register_span state expression span;
      expression)

and parse_expression_inner state = parse_conditional state

and parse_conditional state =
  let then_value = parse_or state in
  if match_keyword state "if" then (
    let condition = parse_expression state in
    expect_keyword state "else";
    let else_value = parse_expression state in
    Ast.Conditional (condition, then_value, else_value))
  else then_value

and parse_or state =
  let rec loop left =
    if match_keyword state "or" then
      loop (Ast.Binary (Ast.Or, left, parse_and state))
    else left
  in
  loop (parse_and state)

and parse_and state =
  let rec loop left =
    if match_keyword state "and" then
      loop (Ast.Binary (Ast.And, left, parse_not state))
    else left
  in
  loop (parse_not state)

and parse_not state =
  enter_expr state;
  let result =
    if match_keyword state "not" then Ast.Unary (Ast.Not, parse_not state)
    else parse_comparison state
  in
  leave_expr state;
  result

and parse_comparison state =
  let rec loop left =
    let operator =
      if match_op state "==" then Some Ast.Equal
      else if match_op state "!=" then Some Ast.NotEqual
      else if match_op state "<=" then Some Ast.LessEqual
      else if match_op state "<" then Some Ast.Less
      else if match_op state ">=" then Some Ast.GreaterEqual
      else if match_op state ">" then Some Ast.Greater
      else if match_keyword state "in" then Some Ast.In
      else if match_keyword state "is" then
        fail ~code:"E_PARSE_UNEXPECTED_TOKEN"
          ~message:"`is` is reserved; use `==`" (current_span state)
      else None
    in
    match operator with
    | None -> left
    | Some operator -> loop (Ast.Binary (operator, left, parse_bit_or state))
  in
  loop (parse_bit_or state)

and parse_bit_or state =
  let rec loop left =
    if match_op state "|" then
      loop (Ast.Binary (Ast.BitOr, left, parse_bit_xor state))
    else left
  in
  loop (parse_bit_xor state)

and parse_bit_xor state =
  let rec loop left =
    if match_op state "^" then
      loop (Ast.Binary (Ast.BitXor, left, parse_bit_and state))
    else left
  in
  loop (parse_bit_and state)

and parse_bit_and state =
  let rec loop left =
    if match_op state "&" then
      loop (Ast.Binary (Ast.BitAnd, left, parse_shift state))
    else left
  in
  loop (parse_shift state)

and parse_shift state =
  let rec loop left =
    if match_op state "<<" then
      loop (Ast.Binary (Ast.Shl, left, parse_additive state))
    else if match_op state ">>" then
      loop (Ast.Binary (Ast.Shr, left, parse_additive state))
    else left
  in
  loop (parse_additive state)

and parse_additive state =
  let rec loop left =
    if match_op state "+" then
      loop (Ast.Binary (Ast.Add, left, parse_multiplicative state))
    else if match_op state "-" then
      loop (Ast.Binary (Ast.Subtract, left, parse_multiplicative state))
    else left
  in
  loop (parse_multiplicative state)

and parse_multiplicative state =
  let rec loop left =
    if match_op state "*" then
      loop (Ast.Binary (Ast.Multiply, left, parse_unary state))
    else if match_op state "/" then
      loop (Ast.Binary (Ast.Divide, left, parse_unary state))
    else if match_op state "%" then
      loop (Ast.Binary (Ast.Modulo, left, parse_unary state))
    else left
  in
  loop (parse_unary state)

and parse_unary state =
  enter_expr state;
  let result =
    if match_op state "-" then Ast.Unary (Ast.Negate, parse_unary state)
    else if match_op state "~" then Ast.Unary (Ast.BitNot, parse_unary state)
    else if match_keyword state "not" then Ast.Unary (Ast.Not, parse_unary state)
    else if match_op state "*" then
      Ast.Call
        ( Ast.Variable "__deref",
          [ { Ast.name = None; Ast.value = parse_unary state } ] )
    else parse_postfix state
  in
  leave_expr state;
  result

and parse_postfix state =
  let rec loop expression =
    if match_op state "." then
      let name = expect_ident state "field or method name" in
      (* Type-qualified constructors (`Weird.Some(...)`) when the
         qualified name is the final postfix component; longer
         paths (`Math.Deep.add`) keep module resolution. *)
      let qualified =
        match expression with
        | Ast.Variable receiver
          when receiver <> "" && name <> ""
               && receiver.[0] >= 'A'
               && receiver.[0] <= 'Z'
               && name.[0] >= 'A'
               && name.[0] <= 'Z'
               && not (check_op state ".") ->
            Some (receiver ^ "::" ^ name)
        | _ -> None
      in
      if qualified <> None then loop (Ast.Constructor (Option.get qualified))
      else if match_op state "(" then
        let arguments = parse_arguments state in
        let receiver = { Ast.name = None; value = expression } in
        if name = "startswith" then
          loop (Ast.Call (Ast.Variable "starts_with", receiver :: arguments))
        else loop (Ast.Call (Ast.Variable name, receiver :: arguments))
      else loop (Ast.Field (expression, name))
    else if match_op state "(" then
      let arguments = parse_arguments state in
      loop (Ast.Call (expression, arguments))
    else if match_op state "[" then (
      let index = parse_expression state in
      expect_op state "]";
      loop (Ast.Index (expression, index)))
    else if match_op state "?" then loop (Ast.Propagate expression)
    else expression
  in
  loop (parse_primary state)

and parse_arguments state =
  let rec loop accumulated =
    skip_newlines state;
    if match_op state ")" then List.rev accumulated
    else
      let named =
        match ((current state).kind, (peek state 1).kind) with
        | Token.Ident name, Token.Op "=" ->
            ignore (advance state);
            ignore (advance state);
            Some name
        | _ -> None
      in
      let value = parse_expression state in
      let accumulated = { Ast.name = named; value } :: accumulated in
      skip_newlines state;
      if match_op state "," then loop accumulated
      else (
        expect_op state ")";
        List.rev accumulated)
  in
  if match_op state ")" then [] else loop []

and parse_primary state =
  let token = current state in
  match token.kind with
  | Token.IntLit raw ->
      ignore (advance state);
      Ast.Literal (Ast.IntLiteral raw)
  | Token.FloatLit raw ->
      ignore (advance state);
      Ast.Literal (Ast.FloatLiteral raw)
  | Token.StrLit value ->
      ignore (advance state);
      Ast.Literal (Ast.StringLiteral value)
  | Token.BytesLit value ->
      ignore (advance state);
      Ast.Literal (Ast.BytesLiteral value)
  | Token.CharLit codepoint ->
      ignore (advance state);
      Ast.Literal (Ast.CharLiteral codepoint)
  | Token.FStringLit parts ->
      ignore (advance state);
      Ast.FString (parse_fstring_parts state parts)
  | Token.Ident name ->
      ignore (advance state);
      (* `array[...]` / `set[...]` literals: the identifiers are
         reserved in expression position when followed by `[`
         (variables named array/set cannot be indexed). *)
      if (name = "array" || name = "set") && check_op state "[" then (
        ignore (advance state);
        skip_newlines state;
        let items =
          if match_op state "]" then []
          else
            let rec loop accumulated =
              skip_newlines state;
              if match_op state "]" then List.rev accumulated
              else
                let item = parse_expression state in
                let accumulated = item :: accumulated in
                skip_newlines state;
                if match_op state "," then loop accumulated
                else (
                  expect_op state "]";
                  List.rev accumulated)
            in
            loop []
        in
        if name = "array" then Ast.ArrayLiteral items else Ast.SetLiteral items)
      else Ast.Variable name
  | Token.Keyword "true" ->
      ignore (advance state);
      Ast.Literal (Ast.BoolLiteral true)
  | Token.Keyword "false" ->
      ignore (advance state);
      Ast.Literal (Ast.BoolLiteral false)
  | Token.Keyword "unit" ->
      ignore (advance state);
      Ast.Literal Ast.UnitLiteral
  | Token.Keyword "match" -> parse_match_expression state
  | Token.Keyword "fn" ->
      ignore (advance state);
      parse_closure state
  | Token.Keyword "raise" ->
      ignore (advance state);
      Ast.Raise (parse_expression state)
  | Token.Keyword "try" ->
      ignore (advance state);
      parse_try_after_keyword state
  | Token.Op "..." ->
      ignore (advance state);
      Ast.Literal Ast.UnitLiteral
  | Token.Op "(" ->
      ignore (advance state);
      skip_newlines state;
      if match_op state ")" then Ast.Literal Ast.UnitLiteral
      else
        let first = parse_expression state in
        if match_op state "," then
          let rec tuple accumulated =
            let item = parse_expression state in
            let accumulated = item :: accumulated in
            if match_op state "," then tuple accumulated
            else (
              expect_op state ")";
              Ast.Tuple (List.rev accumulated))
          in
          tuple [ first ]
        else (
          expect_op state ")";
          first)
  | Token.Op "&" ->
      ignore (advance state);
      let lifetime, mutable_ =
        if match_op state "'" then
          let name = "'" ^ expect_ident state "lifetime name" in
          let mutable_ = match_keyword state "mut" in
          (name, mutable_)
        else if match_keyword state "mut" then
          (fresh_elided_lifetime state, true)
        else (fresh_elided_lifetime state, false)
      in
      let operand = parse_postfix state in
      Ast.Call
        ( Ast.Variable (if mutable_ then "__ref_mut" else "__ref"),
          [
            { Ast.name = None; Ast.value = operand };
            {
              Ast.name = None;
              Ast.value = Ast.Literal (Ast.StringLiteral lifetime);
            };
          ] )
  | Token.Op "[" ->
      ignore (advance state);
      parse_list_literal state
  | Token.Op "{" ->
      ignore (advance state);
      skip_newlines state;
      if match_op state "}" then Ast.MapLiteral []
      else
        let rec entries accumulated =
          skip_newlines state;
          if match_op state "}" then List.rev accumulated
          else
            let key = parse_expression state in
            expect_op state ":";
            let value = parse_expression state in
            let accumulated = (key, value) :: accumulated in
            skip_newlines state;
            if match_op state "," then entries accumulated
            else (
              expect_op state "}";
              List.rev accumulated)
        in
        Ast.MapLiteral (entries [])
  | _ ->
      fail ~code:"E_PARSE_EXPECTED_EXPRESSION"
        ~message:("expected expression, found " ^ Token.kind_name token.kind)
        token.span

and parse_fstring_parts state raw_parts =
  List.map
    (fun (is_expression, chunk) ->
      if is_expression then
        Ast.FExpression (parse_expression_string state chunk)
      else Ast.FLiteral chunk)
    raw_parts

and parse_expression_string state source =
  let tokens = Lexer.lex ~file:"" source in
  let parser =
    {
      tokens = Array.of_list tokens;
      position = 0;
      file = "";
      elided_counter = 0;
      pending_spans = [];
      expr_depth = 0;
    }
  in
  let expression = parse_expression parser in
  state.pending_spans <- parser.pending_spans @ state.pending_spans;
  (match (current parser).kind with
  | Token.Eof | Token.Newline -> ()
  | _ ->
      fail ~code:"E_PARSE_UNEXPECTED_TOKEN"
        ~message:"unexpected token inside f-string expression"
        (current_span parser));
  expression

and parse_list_literal state =
  (* List comprehensions desugar to an immediately-invoked closure
     accumulating into a synthetic mutable list; the optional filter
     becomes an `if` around the append. The collection is parsed at
     or-level so a trailing filter `if` is not read as a conditional
     (parenthesize conditional collections). *)
  let opening_span = current_span state in
  if match_op state "]" then Ast.List []
  else
    let first = parse_expression state in
    if match_keyword state "for" then (
      let item = expect_ident state "comprehension variable" in
      expect_keyword state "in";
      let collection = parse_or state in
      let condition =
        if match_keyword state "if" then Some (parse_expression state) else None
      in
      expect_op state "]";
      let acc_name =
        "__comprehension_out_" ^ string_of_int opening_span.start_pos.offset
      in
      let append_statement =
        Ast.Assign
          ( acc_name,
            Ast.Binary (Ast.Add, Ast.Variable acc_name, Ast.List [ first ]),
            None )
      in
      let loop_body =
        match condition with
        | None -> [ append_statement ]
        | Some condition ->
            [
              Ast.If
                {
                  Ast.condition;
                  then_body = [ append_statement ];
                  elifs = [];
                  else_body = None;
                  if_span = None;
                };
            ]
      in
      Ast.Call
        ( Ast.Closure
            {
              Ast.closure_type_params = [];
              closure_type_param_constraints = [];
              closure_type_param_constraint_args = [];
              closure_params = [];
              closure_mutable_params = [];
              closure_return = None;
              closure_body =
                Ast.Let
                  {
                    Ast.let_name = acc_name;
                    let_type = None;
                    let_value = Ast.List [];
                    let_mutable = true;
                    let_recursive = false;
                    let_span = None;
                  }
                :: Ast.For (item, collection, loop_body, None)
                :: [ Ast.Return (Some (Ast.Variable acc_name), None) ];
              closure_captures = [];
            },
          [] ))
    else
      let rec loop accumulated =
        skip_newlines state;
        if match_op state "]" then List.rev accumulated
        else if match_op state "," then (
          skip_newlines state;
          if match_op state "]" then List.rev accumulated
          else
            let item = parse_expression state in
            loop (item :: accumulated))
        else (
          expect_op state "]";
          List.rev accumulated)
      in
      Ast.List (loop [ first ])

and parse_closure state =
  let type_params_with_constraints =
    Types.parse_type_params_with_constraints state
  in
  let closure_type_params = List.map fst type_params_with_constraints in
  let nonempty_constraints =
    List.filter
      (fun (_, constraints) -> constraints <> [])
      type_params_with_constraints
  in
  let closure_type_param_constraints =
    List.map
      (fun (name, constraints) ->
        ( name,
          List.map (fun (constraint_name, _) -> constraint_name) constraints ))
      nonempty_constraints
  in
  let closure_type_param_constraint_args =
    List.concat_map
      (fun (name, constraints) ->
        List.map
          (fun (constraint_name, type_args) ->
            (name, constraint_name, type_args))
          constraints)
      nonempty_constraints
  in
  expect_op state "(";
  let rec params accumulated accumulated_mutable =
    if match_op state ")" then
      (List.rev accumulated, List.rev accumulated_mutable)
    else
      let mutable_ = match_keyword state "mut" in
      let name = expect_ident state "closure parameter name" in
      expect_op state ":";
      let type_expr = Types.parse_type state in
      let default =
        if match_op state "=" then Some (parse_expression state) else None
      in
      let accumulated = (name, type_expr, default) :: accumulated in
      let accumulated_mutable =
        if mutable_ then name :: accumulated_mutable else accumulated_mutable
      in
      if match_op state "," then params accumulated accumulated_mutable
      else (
        expect_op state ")";
        (List.rev accumulated, List.rev accumulated_mutable))
  in
  let params, closure_mutable_params =
    if check_op state ")" then (
      ignore (advance state);
      ([], []))
    else params [] []
  in
  let return_type =
    if match_op state "->" then Some (Types.parse_type state) else None
  in
  let closure_type_param_constraints, closure_type_param_constraint_args =
    Types.parse_where_constraints state closure_type_param_constraints
      closure_type_param_constraint_args
  in
  expect_op state ":";
  let body = parse_block state in
  Ast.Closure
    {
      closure_type_params;
      closure_type_param_constraints;
      closure_type_param_constraint_args;
      closure_params = params;
      closure_mutable_params;
      closure_return = return_type;
      closure_body = body;
      closure_captures = [];
    }

and parse_try_after_keyword state =
  expect_op state ":";
  let body = parse_block state in
  let rec cases accumulated =
    skip_newlines state;
    if check_eof state then List.rev accumulated
    else if check_dedent state then List.rev accumulated
    else if check_keyword state "finally" then List.rev accumulated
    else if check_keyword state "case" then (
      ignore (advance state);
      let pattern = parse_pattern state in
      let guard =
        if match_keyword state "if" then Some (parse_expression state) else None
      in
      expect_op state ":";
      let handler = parse_block state in
      cases
        ({
           Ast.pattern;
           guard;
           body = handler;
           span = Some (current_span state);
         }
        :: accumulated))
    else List.rev accumulated
  in
  let handlers = cases [] in
  let finally_body =
    if match_keyword state "finally" then (
      expect_op state ":";
      Some (parse_block state))
    else None
  in
  match finally_body with
  | None ->
      if handlers = [] then
        fail ~code:"E_PARSE_UNEXPECTED_TOKEN"
          ~message:"`try` requires at least one `case` handler"
          (current_span state);
      Ast.Try (body, handlers)
  | Some finalizer -> Ast.TryFinally (body, handlers, finalizer)

and parse_match_expression state =
  match_keyword_discard state;
  parse_match_after_keyword state

and match_keyword_discard state =
  if match_keyword state "match" then ()
  else
    fail ~code:"E_PARSE_UNEXPECTED_TOKEN" ~message:"expected `match`"
      (current_span state)

and parse_match_after_keyword state =
  let scrutinee = parse_expression state in
  expect_op state ":";
  expect_newline state;
  if not (match_indent state) then
    fail ~code:"E_PARSE_EXPECTED_INDENT"
      ~message:"expected indented `case` clauses" (current_span state);
  let rec cases accumulated =
    skip_newlines state;
    if match_dedent state then List.rev accumulated
    else if check_eof state then List.rev accumulated
    else
      let case_span = current_span state in
      expect_keyword state "case";
      let pattern = parse_pattern state in
      let guard =
        if match_keyword state "if" then Some (parse_expression state) else None
      in
      expect_op state ":";
      let body = parse_block state in
      cases ({ Ast.pattern; guard; body; span = Some case_span } :: accumulated)
  in
  Ast.Match (scrutinee, cases [])

and parse_block state =
  enter_expr state;
  if check_newline state then ignore (advance state);
  let result =
    if check_indent state then (
    ignore (advance state);
    let rec statements accumulated =
      skip_newlines state;
      if match_dedent state then List.rev accumulated
      else if check_eof state then List.rev accumulated
      else
        let statement = parse_statement state in
        if check_newline state then ignore (advance state);
        statements (statement :: accumulated)
    in
    statements [])
    else
      let statement = parse_statement state in
      if check_newline state then ignore (advance state);
      [ statement ]
  in
  leave_expr state;
  result

and parse_statement state =
  let span = current_span state in
  if match_keyword state "return" then
    let value =
      match (current state).kind with
      | Token.Newline | Token.Dedent | Token.Eof -> None
      | _ ->
          let value_span = current_span state in
          let expr = parse_expression state in
          register_span state expr value_span;
          Some expr
    in
    Ast.Return (value, Some span)
  else if match_keyword state "let" then (
    let recursive = match_keyword state "rec" in
    let mutable_ = match_keyword state "mut" in
    let name = expect_ident state "variable name" in
    let type_expr =
      if match_op state ":" then Some (Types.parse_type state) else None
    in
    expect_op state "=";
    let value =
      match ((current state).kind, (peek state 1).kind) with
      | Token.Ident constructor_name, (Token.Newline | Token.Dedent | Token.Eof)
        when String.length constructor_name > 0
             && constructor_name.[0] >= 'A'
             && constructor_name.[0] <= 'Z'
             && (not recursive) && type_expr = None ->
          ignore (advance state);
          Ast.ConstructorValue constructor_name
      | _ ->
          let value_span = current_span state in
          let expr = parse_expression state in
          register_span state expr value_span;
          expr
    in
    Ast.Let
      {
        let_name = name;
        let_type = type_expr;
        let_value = value;
        let_mutable = mutable_;
        let_recursive = recursive;
        let_span = Some span;
      })
  else if match_keyword state "mut" then (
    let name = expect_ident state "variable name" in
    let type_expr =
      if match_op state ":" then Some (Types.parse_type state) else None
    in
    expect_op state "=";
    let value_span = current_span state in
    let value = parse_expression state in
    register_span state value value_span;
    Ast.Let
      {
        let_name = name;
        let_type = type_expr;
        let_value = value;
        let_mutable = true;
        let_recursive = false;
        let_span = Some span;
      })
  else if check_keyword state "if" then parse_if state span
  else if match_keyword state "while" then (
    let condition_span = current_span state in
    let condition = parse_expression state in
    register_span state condition condition_span;
    expect_op state ":";
    let body = parse_block state in
    Ast.While (condition, body, Some span))
  else if match_keyword state "for" then (
    let name = expect_ident state "loop variable" in
    expect_keyword state "in";
    let iterable_span = current_span state in
    let iterable = parse_expression state in
    register_span state iterable iterable_span;
    expect_op state ":";
    let body = parse_block state in
    Ast.For (name, iterable, body, Some span))
  else if match_keyword state "with" then (
    let rec bindings accumulated =
      let name =
        if match_keyword state "unsafe" then "unsafe"
        else expect_ident state "capability name"
      in
      expect_op state ":";
      let type_name = expect_type_ident state "capability type" in
      let accumulated = (name, Ast.Named type_name) :: accumulated in
      if match_op state "," then bindings accumulated else List.rev accumulated
    in
    let caps = if check_op state ":" then [] else bindings [] in
    expect_op state ":";
    let body = parse_block state in
    Ast.With (caps, body, Some span))
  else if match_keyword state "borrow" then (
    let mutable_ = match_keyword state "mut" in
    let name = expect_ident state "borrowed variable" in
    let region =
      if match_keyword state "as" then
        if match_op state "'" then
          Some ("'" ^ expect_ident state "borrow lifetime name")
        else Some (expect_ident state "borrow region name")
      else None
    in
    expect_op state ":";
    let body = parse_block state in
    Ast.Borrow (name, mutable_, region, body, Some span))
  else if match_keyword state "spawn_scope" then (
    expect_op state ":";
    let body = parse_block state in
    Ast.SpawnScope (body, Some span))
  else if match_keyword state "select" then (
    expect_op state ":";
    expect_newline state;
    if not (match_indent state) then
      fail ~code:"E_PARSE_EXPECTED_INDENT"
        ~message:"expected indented select cases" (current_span state);
    let rec cases accumulated =
      skip_newlines state;
      if match_dedent state then List.rev accumulated
      else if check_eof state then List.rev accumulated
      else (
        expect_keyword state "case";
        let case_span = current_span state in
        (* `default:` or `<name> = recv(expr)` / `await(expr)` / `readable(expr)` *)
        let kind, name, expr =
          if
            check_keyword state "default"
            ||
            match (current state).kind with
            | Token.Ident "default" -> true
            | _ -> false
          then (
            ignore (advance state);
            (Ast.DefaultCase, None, None))
          else
            let binding = expect_ident state "select case binding" in
            expect_op state "=";
            let head = expect_ident state "select operation" in
            expect_op state "(";
            let argument = parse_expression state in
            expect_op state ")";
            let kind =
              match head with
              | "recv" -> Ast.RecvCase
              | "await" -> Ast.AwaitCase
              | "readable" -> Ast.ReadableCase
              | _ ->
                  fail ~code:"E_PARSE_UNEXPECTED_TOKEN"
                    ~message:
                      "select cases must be recv(...), await(...), or \
                       readable(...)"
                    case_span
            in
            (kind, Some binding, Some argument)
        in
        expect_op state ":";
        let body = parse_block state in
        cases
          ({
             Ast.select_kind = kind;
             select_name = name;
             select_expr = expr;
             select_body = body;
             select_span = Some case_span;
           }
          :: accumulated))
    in
    let cases = cases [] in
    if cases = [] then
      fail ~code:"E_PARSE_UNEXPECTED_TOKEN"
        ~message:"select requires at least one case" span;
    Ast.Select (cases, Some span))
  else if match_keyword state "match" then
    Ast.Expr (parse_match_after_keyword state)
  else if match_keyword state "break" then Ast.Break
  else if match_keyword state "continue" then Ast.Continue
  else if match_keyword state "errdefer" then (
    expect_op state ":";
    let body = parse_block state in
    Ast.Errdefer body)
  else if match_keyword state "raise" then
    Ast.Expr (Ast.Raise (parse_expression state))
  else if match_keyword state "try" then
    Ast.Expr (parse_try_after_keyword state)
  else if
    (match (current state).kind with
    | Token.Ident "assert" -> true
    | _ -> false)
    &&
    match (peek state 1).kind with
    | Token.Op "(" | Token.Newline | Token.Dedent | Token.Eof -> false
    | _ -> true
  then (
    (* Bare assert statement: `assert <condition>` (optionally followed by
       `, <message>`) desugars to the assert builtin call. A parenthesized
       `assert(...)` keeps the ordinary call path below. *)
    ignore (advance state);
    let condition = parse_expression state in
    let arguments =
      { Ast.name = None; value = condition }
      ::
      (if match_op state "," then
         [ { name = None; value = parse_expression state } ]
       else [])
    in
    let call = Ast.Call (Ast.Variable "assert", arguments) in
    register_span state call span;
    Ast.Expr call)
  else if match_op state "*" then (
    (* Deref assignment: *r = v desugars to __set_deref(r, v);
       *r += v desugars to __set_deref(r, __deref(r) + v). *)
    let name = expect_ident state "referenced variable" in
    let compound_op =
      if match_op state "+=" then Some Ast.Add
      else if match_op state "-=" then Some Ast.Subtract
      else if match_op state "*=" then Some Ast.Multiply
      else if match_op state "/=" then Some Ast.Divide
      else if match_op state "%=" then Some Ast.Modulo
      else if match_op state "&=" then Some Ast.BitAnd
      else if match_op state "|=" then Some Ast.BitOr
      else if match_op state "^=" then Some Ast.BitXor
      else if match_op state "<<=" then Some Ast.Shl
      else if match_op state ">>=" then Some Ast.Shr
      else None
    in
    if compound_op = None then expect_op state "=";
    let value =
      match compound_op with
      | None -> parse_expression state
      | Some operator ->
          let current =
            Ast.Call
              ( Ast.Variable "__deref",
                [ { Ast.name = None; Ast.value = Ast.Variable name } ] )
          in
          Ast.Binary (operator, current, parse_expression state)
    in
    Ast.Expr
      (Ast.Call
         ( Ast.Variable "__set_deref",
           [
             { Ast.name = None; Ast.value = Ast.Variable name };
             { Ast.name = None; Ast.value };
           ] )))
  else
    let expression_span = current_span state in
    let expression = parse_expression state in
    register_span state expression expression_span;
    (* Compound assignment (`x += v` and family) desugars to
       `x = x <op> v` over the same targets as plain assignment.
       For index targets the index expression is evaluated twice
       (once for the read, once for the write), exactly as the
       expanded form would. *)
    let compound_op =
      if match_op state "+=" then Some Ast.Add
      else if match_op state "-=" then Some Ast.Subtract
      else if match_op state "*=" then Some Ast.Multiply
      else if match_op state "/=" then Some Ast.Divide
      else if match_op state "%=" then Some Ast.Modulo
      else if match_op state "&=" then Some Ast.BitAnd
      else if match_op state "|=" then Some Ast.BitOr
      else if match_op state "^=" then Some Ast.BitXor
      else if match_op state "<<=" then Some Ast.Shl
      else if match_op state ">>=" then Some Ast.Shr
      else None
    in
    let is_assignment = compound_op <> None || match_op state "=" in
    if is_assignment then
      let value () =
        let value_span = current_span state in
        let result =
          match compound_op with
          | None -> parse_expression state
          | Some operator ->
              Ast.Binary (operator, expression, parse_expression state)
        in
        register_span state result value_span;
        result
      in
      match expression with
      | Ast.Variable name -> Ast.Assign (name, value (), Some span)
      | Ast.Field _ as field_expression -> (
          let rec field_target expression accumulated =
            match expression with
            | Ast.Variable name -> Some (name, accumulated)
            | Ast.Field (record, field) ->
                field_target record (field :: accumulated)
            | _ -> None
          in
          match field_target field_expression [] with
          | Some (name, [ field ]) ->
              Ast.FieldAssign (name, field, value (), Some span)
          | Some (name, path) ->
              Ast.NestedFieldAssign (name, path, value (), Some span)
          | None ->
              fail ~code:"E_PARSE_UNEXPECTED_TOKEN"
                ~message:"invalid field assignment target" span)
      | Ast.Index (Ast.Variable name, index) ->
          Ast.IndexAssign (name, index, value (), Some span)
      | _ ->
          fail ~code:"E_PARSE_UNEXPECTED_TOKEN"
            ~message:
              "assignment target must be a mutable variable, record field, or \
               list element"
            span
    else Ast.Expr expression

and parse_if state span =
  expect_keyword state "if";
  let condition = parse_expression state in
  expect_op state ":";
  let then_body = parse_block state in
  let rec elifs accumulated =
    if match_keyword state "elif" then (
      let condition = parse_expression state in
      expect_op state ":";
      let body = parse_block state in
      elifs ((condition, body) :: accumulated))
    else List.rev accumulated
  in
  let elif_branches = elifs [] in
  let else_body =
    if match_keyword state "else" then (
      expect_op state ":";
      Some (parse_block state))
    else None
  in
  Ast.If
    {
      condition;
      then_body;
      elifs = elif_branches;
      else_body;
      if_span = Some span;
    }

and parse_pattern state =
  enter_expr state;
  let rec alternatives left =
    if match_op state "|" then
      alternatives (Ast.OrPattern (left, parse_pattern_single state))
    else left
  in
  let result = alternatives (parse_pattern_single state) in
  leave_expr state;
  result

and parse_pattern_single state =
  let token = current state in
  match token.kind with
  | Token.Ident "_" ->
      ignore (advance state);
      Ast.AnyPattern
  | Token.Ident name ->
      ignore (advance state);
      let name =
        if match_op state "." then
          name ^ "." ^ expect_ident state "constructor name"
        else name
      in
      if match_op state "(" then
        let rec args accumulated =
          if match_op state ")" then List.rev accumulated
          else
            let item = parse_pattern state in
            let accumulated = item :: accumulated in
            if match_op state "," then args accumulated
            else (
              expect_op state ")";
              List.rev accumulated)
        in
        let rec named_args accumulated =
          if match_op state ")" then List.rev accumulated
          else
            let field = expect_ident state "payload field name" in
            expect_op state "=";
            let item = parse_pattern state in
            let accumulated = (field, item) :: accumulated in
            if match_op state "," then named_args accumulated
            else (
              expect_op state ")";
              List.rev accumulated)
        in
        let named =
          match ((current state).kind, (peek state 1).kind) with
          | Token.Ident _, Token.Op "=" -> true
          | _ -> false
        in
        if match_op state ")" then Ast.ConstructorPattern (name, [])
        else if named then Ast.ConstructorNamedPattern (name, named_args [])
        else Ast.ConstructorPattern (name, args [])
      else if name.[0] >= 'A' && name.[0] <= 'Z' then
        Ast.ConstructorPattern (name, [])
      else if match_op state ":" then
        let _type_hint = Types.parse_type state in
        Ast.VariablePattern name
      else Ast.VariablePattern name
  | Token.IntLit raw ->
      ignore (advance state);
      Ast.LiteralPattern (Ast.IntLiteral raw)
  | Token.FloatLit raw ->
      ignore (advance state);
      Ast.LiteralPattern (Ast.FloatLiteral raw)
  | Token.StrLit value ->
      ignore (advance state);
      Ast.LiteralPattern (Ast.StringLiteral value)
  | Token.BytesLit value ->
      ignore (advance state);
      Ast.LiteralPattern (Ast.BytesLiteral value)
  | Token.CharLit codepoint ->
      ignore (advance state);
      Ast.LiteralPattern (Ast.CharLiteral codepoint)
  | Token.Keyword "true" ->
      ignore (advance state);
      Ast.LiteralPattern (Ast.BoolLiteral true)
  | Token.Keyword "false" ->
      ignore (advance state);
      Ast.LiteralPattern (Ast.BoolLiteral false)
  | Token.Keyword "unit" ->
      ignore (advance state);
      Ast.LiteralPattern Ast.UnitLiteral
  | Token.Op "[" ->
      ignore (advance state);
      let rec args accumulated =
        if match_op state "]" then List.rev accumulated
        else if match_op state "..." then
          let name = expect_ident state "rest pattern name" in
          let accumulated = Ast.RestPattern name :: accumulated in
          if match_op state "," then
            fail ~code:"E_MATCH_PATTERN" ~message:"rest pattern must be last"
              (current_span state)
          else (
            expect_op state "]";
            List.rev accumulated)
        else
          let item = parse_pattern state in
          let accumulated = item :: accumulated in
          if match_op state "," then args accumulated
          else (
            expect_op state "]";
            List.rev accumulated)
      in
      Ast.ListPattern (args [])
  | Token.Op "(" ->
      ignore (advance state);
      let rec args accumulated =
        if match_op state ")" then List.rev accumulated
        else
          let item = parse_pattern state in
          let accumulated = item :: accumulated in
          if match_op state "," then args accumulated
          else (
            expect_op state ")";
            List.rev accumulated)
      in
      Ast.TuplePattern (args [])
  | _ ->
      fail ~code:"E_PARSE_UNEXPECTED_TOKEN"
        ~message:("expected pattern, found " ^ Token.kind_name token.kind)
        token.span

let parse_type = Types.parse_type

let parse_params state =
  let rec loop (accumulated : Ast.parameter list) =
    if match_op state ")" then List.rev accumulated
    else
      let name = expect_ident state "parameter name" in
      expect_op state ":";
      let type_expr = Types.parse_type state in
      let default =
        if match_op state "=" then Some (parse_expression state) else None
      in
      let accumulated =
        ({ name; type_expr; default; span = None } : Ast.parameter)
        :: accumulated
      in
      if match_op state "," then loop accumulated
      else (
        expect_op state ")";
        List.rev accumulated)
  in
  if match_op state ")" then [] else loop []

let parse_type_args = Types.parse_type_args

let parse_type_params_with_constraints =
  Types.parse_type_params_with_constraints

let parse_type_params = Types.parse_type_params
let add_type_param_constraint = Types.add_type_param_constraint
let parse_where_constraints = Types.parse_where_constraints

let _ =
  ( parse_type,
    parse_type_args,
    parse_type_params_with_constraints,
    parse_type_params,
    add_type_param_constraint,
    parse_where_constraints )

let parse_trait_method state =
  let span = current_span state in
  expect_keyword state "def";
  let name = expect_ident state "trait method name" in
  let type_params_with_constraints =
    Types.parse_type_params_with_constraints state
  in
  let type_params = List.map fst type_params_with_constraints in
  let nonempty_constraints =
    List.filter
      (fun (_, constraints) -> constraints <> [])
      type_params_with_constraints
  in
  let type_param_constraints =
    List.map
      (fun (name, constraints) ->
        ( name,
          List.map (fun (constraint_name, _) -> constraint_name) constraints ))
      nonempty_constraints
  in
  let type_param_constraint_args =
    List.concat_map
      (fun (name, constraints) ->
        List.map
          (fun (constraint_name, type_args) ->
            (name, constraint_name, type_args))
          constraints)
      nonempty_constraints
  in
  expect_op state "(";
  let params = parse_params state in
  List.iter
    (fun (param : Ast.parameter) ->
      if param.default <> None then
        fail ~code:"E_PARSE_UNEXPECTED_TOKEN"
          ~message:"trait method parameters cannot have defaults"
          (current_span state))
    params;
  let return_type =
    if match_op state "->" then Some (Types.parse_type state) else None
  in
  let type_param_constraints, type_param_constraint_args =
    Types.parse_where_constraints state type_param_constraints
      type_param_constraint_args
  in
  let default_body =
    if match_op state ":" then Some (parse_block state)
    else (
      expect_newline state;
      None)
  in
  {
    Ast.name;
    type_params;
    type_param_constraints;
    type_param_constraint_args;
    params;
    return_type;
    default_body;
    span = Some span;
  }

let parse_trait_type_params = Types.parse_trait_type_params
let _ = parse_trait_type_params

let parse_trait_item state attributes span =
  let name = expect_type_ident state "trait name" in
  let type_params = Types.parse_trait_type_params state in
  let supertraits =
    if match_keyword state "extends" then
      let rec parse_list accumulated =
        let supertrait = Types.parse_type state in
        let accumulated = supertrait :: accumulated in
        if match_op state "," then parse_list accumulated
        else List.rev accumulated
      in
      parse_list []
    else []
  in
  expect_op state ":";
  expect_newline state;
  if not (match_indent state) then
    fail ~code:"E_PARSE_EXPECTED_INDENT"
      ~message:"expected indented trait methods" (current_span state);
  let rec members associated_types accumulated =
    skip_newlines state;
    if match_dedent state then (List.rev associated_types, List.rev accumulated)
    else if check_eof state then
      (List.rev associated_types, List.rev accumulated)
    else if match_keyword state "type" then (
      let associated_name = expect_type_ident state "associated type name" in
      let assoc_params_with_constraints =
        Types.parse_type_params_with_constraints state
      in
      if
        List.exists
          (fun (_, constraints) -> constraints <> [])
          assoc_params_with_constraints
      then
        fail ~code:"E_PARSE_UNEXPECTED_TOKEN"
          ~message:"associated type parameters cannot have constraints"
          (current_span state);
      let associated_params = List.map fst assoc_params_with_constraints in
      let associated_default =
        if match_op state "=" then (
          let default_type = Types.parse_type state in
          expect_newline state;
          Some default_type)
        else (
          expect_newline state;
          None)
      in
      members
        (({
            Ast.name = associated_name;
            type_params = associated_params;
            default = associated_default;
          }
           : Ast.associated_type_decl)
        :: associated_types)
        accumulated)
    else members associated_types (parse_trait_method state :: accumulated)
  in
  let associated_types, methods = members [] [] in
  Ast.Trait
    {
      name;
      type_params;
      supertraits;
      attributes;
      associated_types;
      methods;
      span = Some span;
    }

let rec parse_item state attributes =
  let span = current_span state in
  let async_ = match_keyword state "async" in
  if async_ && not (check_keyword state "def") then
    fail ~code:"E_PARSE_EXPECTED_DEF" ~message:"expected `def` after `async`"
      (current_span state);
  if match_keyword state "opaque" then
    let name = expect_type_ident state "opaque type name" in
    let type_params = Types.parse_type_params state in
    Ast.Opaque
      {
        name;
        type_params;
        type_param_constraints = [];
        type_param_constraint_args = [];
        attributes;
        fields = [];
        span = Some span;
      }
  else if match_keyword state "trait" then
    parse_trait_item state attributes span
  else if match_keyword state "impl" then (
    let impl_type_params_with_constraints =
      if check_op state "[" then Types.parse_type_params_with_constraints state
      else []
    in
    let impl_type_params = List.map fst impl_type_params_with_constraints in
    let nonempty_constraints =
      List.filter
        (fun (_, constraints) -> constraints <> [])
        impl_type_params_with_constraints
    in
    let impl_type_param_constraints =
      List.map
        (fun (name, constraints) ->
          ( name,
            List.map (fun (constraint_name, _) -> constraint_name) constraints
          ))
        nonempty_constraints
    in
    let impl_type_param_constraint_args =
      List.concat_map
        (fun (name, constraints) ->
          List.map
            (fun (constraint_name, type_args) ->
              (name, constraint_name, type_args))
            constraints)
        nonempty_constraints
    in
    let trait_name = expect_type_ident state "trait name" in
    let trait_type_args = Types.parse_type_args state in
    expect_keyword state "for";
    let target = Types.parse_type state in
    let impl_type_param_constraints, impl_type_param_constraint_args =
      Types.parse_where_constraints state impl_type_param_constraints
        impl_type_param_constraint_args
    in
    expect_op state ":";
    expect_newline state;
    if not (match_indent state) then
      fail ~code:"E_PARSE_EXPECTED_INDENT"
        ~message:"expected indented implementation methods" (current_span state);
    let rec members associated_types accumulated =
      skip_newlines state;
      if match_dedent state then
        (List.rev associated_types, List.rev accumulated)
      else if check_eof state then
        (List.rev associated_types, List.rev accumulated)
      else if match_keyword state "type" then (
        let name = expect_type_ident state "associated type name" in
        let assoc_params_with_constraints =
          Types.parse_type_params_with_constraints state
        in
        if
          List.exists
            (fun (_, constraints) -> constraints <> [])
            assoc_params_with_constraints
        then
          fail ~code:"E_PARSE_UNEXPECTED_TOKEN"
            ~message:"associated type parameters cannot have constraints"
            (current_span state);
        let assoc_params = List.map fst assoc_params_with_constraints in
        expect_op state "=";
        let type_expr = Types.parse_type state in
        expect_newline state;
        members
          ((name, assoc_params, type_expr) :: associated_types)
          accumulated)
      else
        let item = parse_item state [] in
        match item with
        | Ast.Function func -> members associated_types (func :: accumulated)
        | _ ->
            fail ~code:"E_PARSE_UNEXPECTED_TOKEN"
              ~message:
                "implementation blocks contain only method definitions + \
                 associated type definitions"
              (current_span state)
    in
    let associated_types, methods = members [] [] in
    Ast.TraitImpl
      {
        type_params = impl_type_params;
        type_param_constraints = impl_type_param_constraints;
        type_param_constraint_args = impl_type_param_constraint_args;
        trait_name;
        trait_type_args;
        target;
        attributes;
        associated_types;
        methods;
        span = Some span;
      })
  else if match_keyword state "extern" then (
    (* `extern def name(params) -> ret` declares a C function using
       the Pia PValue ABI. The C symbol is the function name unless
       a #[extern(symbol)] attribute overrides it. No body. *)
    expect_keyword state "def";
    let name = expect_ident state "extern function name" in
    if check_op state "[" then
      fail ~code:"E_FFI" ~message:"extern functions cannot have type parameters"
        (current_span state);
    expect_op state "(";
    let params = parse_params state in
    let return_type =
      if match_op state "->" then Some (Types.parse_type state) else None
    in
    let attributes =
      if
        List.exists
          (fun (attribute : Ast.attribute) -> attribute.Ast.name = "extern")
          attributes
      then attributes
      else
        attributes
        @ [ { Ast.name = "extern"; payload = [ name ]; span = None } ]
    in
    Ast.Function
      {
        name;
        type_params = [];
        type_param_constraints = [];
        type_param_constraint_args = [];
        params;
        return_type;
        attributes;
        body = [];
        span = Some span;
      })
  else if match_keyword state "def" then (
    let name = expect_ident state "function name" in
    let type_params_with_constraints =
      Types.parse_type_params_with_constraints state
    in
    let type_params = List.map fst type_params_with_constraints in
    let nonempty_constraints =
      List.filter
        (fun (_, constraints) -> constraints <> [])
        type_params_with_constraints
    in
    let type_param_constraints =
      List.map
        (fun (name, constraints) ->
          ( name,
            List.map (fun (constraint_name, _) -> constraint_name) constraints
          ))
        nonempty_constraints
    in
    let type_param_constraint_args =
      List.concat_map
        (fun (name, constraints) ->
          List.map
            (fun (constraint_name, type_args) ->
              (name, constraint_name, type_args))
            constraints)
        nonempty_constraints
    in
    expect_op state "(";
    let params = parse_params state in
    let return_type =
      if match_op state "->" then Some (Types.parse_type state) else None
    in
    let type_param_constraints, type_param_constraint_args =
      Types.parse_where_constraints state type_param_constraints
        type_param_constraint_args
    in
    expect_op state ":";
    let body = parse_block state in
    Ast.Function
      {
        name;
        type_params;
        type_param_constraints;
        type_param_constraint_args;
        params;
        return_type;
        attributes =
          (if async_ then
             attributes @ [ { Ast.name = "async"; payload = []; span = None } ]
           else attributes);
        body;
        span = Some span;
      })
  else if match_keyword state "record" then (
    let name = expect_type_ident state "record name" in
    let type_params_with_constraints =
      Types.parse_type_params_with_constraints state
    in
    let type_params = List.map fst type_params_with_constraints in
    let nonempty_constraints =
      List.filter
        (fun (_, constraints) -> constraints <> [])
        type_params_with_constraints
    in
    let type_param_constraints =
      List.map
        (fun (name, constraints) ->
          ( name,
            List.map (fun (constraint_name, _) -> constraint_name) constraints
          ))
        nonempty_constraints
    in
    let type_param_constraint_args =
      List.concat_map
        (fun (name, constraints) ->
          List.map
            (fun (constraint_name, type_args) ->
              (name, constraint_name, type_args))
            constraints)
        nonempty_constraints
    in
    let compact_params =
      if match_op state "(" then parse_params state else []
    in
    let type_param_constraints, type_param_constraint_args =
      Types.parse_where_constraints state type_param_constraints
        type_param_constraint_args
    in
    expect_op state ":";
    let fields =
      if match_op state "..." then
        List.map
          (fun (param : Ast.parameter) : Ast.field ->
            {
              name = param.name;
              type_expr = param.type_expr;
              default = param.default;
              span = param.span;
            })
          compact_params
      else (
        expect_newline state;
        if not (match_indent state) then
          fail ~code:"E_PARSE_EXPECTED_INDENT"
            ~message:"expected indented record fields" (current_span state);
        let rec record_fields (accumulated : Ast.field list) =
          skip_newlines state;
          if match_dedent state then List.rev accumulated
          else
            let name = expect_ident state "field name" in
            expect_op state ":";
            let type_expr = Types.parse_type state in
            let default =
              if match_op state "=" then Some (parse_expression state) else None
            in
            expect_newline state;
            record_fields
              (({ name; type_expr; default; span = Some span } : Ast.field)
              :: accumulated)
        in
        record_fields [])
    in
    Ast.Record
      {
        name;
        type_params;
        type_param_constraints;
        type_param_constraint_args;
        attributes;
        fields;
        span = Some span;
      })
  else if match_keyword state "enum" then (
    let name = expect_type_ident state "enum name" in
    let type_params_with_constraints =
      Types.parse_type_params_with_constraints state
    in
    let type_params = List.map fst type_params_with_constraints in
    let nonempty_constraints =
      List.filter
        (fun (_, constraints) -> constraints <> [])
        type_params_with_constraints
    in
    let type_param_constraints =
      List.map
        (fun (name, constraints) ->
          ( name,
            List.map (fun (constraint_name, _) -> constraint_name) constraints
          ))
        nonempty_constraints
    in
    let type_param_constraint_args =
      List.concat_map
        (fun (name, constraints) ->
          List.map
            (fun (constraint_name, type_args) ->
              (name, constraint_name, type_args))
            constraints)
        nonempty_constraints
    in
    let type_param_constraints, type_param_constraint_args =
      Types.parse_where_constraints state type_param_constraints
        type_param_constraint_args
    in
    expect_op state ":";
    expect_newline state;
    if not (match_indent state) then
      fail ~code:"E_PARSE_EXPECTED_INDENT"
        ~message:"expected indented enum cases" (current_span state);
    let rec cases accumulated =
      skip_newlines state;
      if match_dedent state then List.rev accumulated
      else
        let name = expect_type_ident state "enum constructor" in
        let payload, payload_names =
          if match_op state "(" then
            let rec args accumulated accumulated_names =
              if match_op state ")" then
                (List.rev accumulated, List.rev accumulated_names)
              else
                let name, type_expr =
                  match ((current state).kind, (peek state 1).kind) with
                  | Token.Ident payload_name, Token.Op ":" ->
                      ignore (advance state);
                      ignore (advance state);
                      (payload_name, Types.parse_type state)
                  | _ -> ("", Types.parse_type state)
                in
                let accumulated = type_expr :: accumulated in
                let accumulated_names =
                  accumulated_names @ if name = "" then [] else [ name ]
                in
                if match_op state "," then args accumulated accumulated_names
                else (
                  expect_op state ")";
                  (List.rev accumulated, accumulated_names))
            in
            args [] []
          else ([], [])
        in
        expect_newline state;
        cases
          ({ Ast.name; payload; payload_names; span = Some span } :: accumulated)
    in
    Ast.Enum
      {
        name;
        type_params;
        type_param_constraints;
        type_param_constraint_args;
        attributes;
        cases = cases [];
        span = Some span;
      })
  else if match_keyword state "exception" then
    let name = expect_type_ident state "exception name" in
    let type_params = Types.parse_type_params state in
    let payload, payload_names =
      if match_op state "(" then
        let rec args accumulated accumulated_names =
          if match_op state ")" then (List.rev accumulated, accumulated_names)
          else
            let payload_name, type_expr =
              match ((current state).kind, (peek state 1).kind) with
              | Token.Ident name, Token.Op ":" ->
                  ignore (advance state);
                  ignore (advance state);
                  (name, Types.parse_type state)
              | _ -> ("", Types.parse_type state)
            in
            let accumulated = type_expr :: accumulated in
            let accumulated_names =
              accumulated_names
              @ if payload_name = "" then [] else [ payload_name ]
            in
            if match_op state "," then args accumulated accumulated_names
            else (
              expect_op state ")";
              (List.rev accumulated, accumulated_names))
        in
        args [] []
      else ([], [])
    in
    Ast.Exception
      {
        name;
        type_params;
        payload;
        payload_names;
        attributes;
        span = Some span;
      }
  else if match_keyword state "type" then (
    let name = expect_type_ident state "type alias name" in
    let type_params = Types.parse_type_params state in
    expect_op state "=";
    let target = Types.parse_type state in
    Ast.TypeAlias { name; type_params; target; attributes; span = Some span })
  else if match_keyword state "let" then (
    let _mutable_ = match_keyword state "mut" in
    let name = expect_ident state "value name" in
    let type_expr =
      if match_op state ":" then Some (Types.parse_type state) else None
    in
    expect_op state "=";
    let value = parse_expression state in
    Ast.Value { name; type_expr; value; attributes; span = Some span })
  else
    let name = expect_ident state "item" in
    let type_expr =
      if match_op state ":" then Some (Types.parse_type state) else None
    in
    expect_op state "=";
    let value = parse_expression state in
    Ast.Value { name; type_expr; value; attributes; span = Some span }

let rec parse_items state module_attributes items seen_item =
  skip_newlines state;
  if check_eof state then (List.rev module_attributes, List.rev items)
  else if check_dedent state then (List.rev module_attributes, List.rev items)
  else
    let attribute_tokens = ref [] in
    while
      match (current state).kind with Token.Attribute _ -> true | _ -> false
    do
      attribute_tokens := current state :: !attribute_tokens;
      ignore (advance state);
      skip_newlines state
    done;
    let attributes = List.rev_map parse_attribute !attribute_tokens in
    if check_eof state then
      (List.rev (module_attributes @ attributes), List.rev items)
    else if match_keyword state "from" then (
      let module_name = expect_ident state "module name" in
      let rec qualified_module_name name =
        if match_op state "." then
          qualified_module_name (name ^ "." ^ expect_ident state "module name")
        else name
      in
      let module_name = qualified_module_name module_name in
      expect_keyword state "import";
      let rec imports accumulated =
        let name = expect_ident state "name to import" in
        let alias =
          if match_keyword state "as" then Some (expect_ident state "alias")
          else None
        in
        let accumulated =
          { Ast.module_name; name; alias; span = Some (current_span state) }
          :: accumulated
        in
        if match_op state "," then imports accumulated else List.rev accumulated
      in
      let span = current_span state in
      let imported = imports [] in
      let span = span in
      let _ = span in
      let imported_items =
        List.map (fun import_ -> Ast.Import import_) imported
      in
      let module_attributes =
        if (not seen_item) && items = [] then
          module_attributes
          @ List.filter
              (fun (attribute : Ast.attribute) ->
                List.mem attribute.Ast.name
                  [
                    "expose";
                    "cap";
                    "effect";
                    "privileges";
                    "trust";
                    "policy";
                    "confirm";
                  ])
              attributes
        else module_attributes
      in
      let m, i =
        parse_items state module_attributes
          (List.rev_append imported_items items |> List.rev)
          true
      in
      (m, i))
    else if match_keyword state "module" then (
      let name = expect_ident state "nested module name" in
      expect_op state ":";
      expect_newline state;
      if not (match_indent state) then
        fail ~code:"E_PARSE_EXPECTED_INDENT"
          ~message:"expected indented nested module body" (current_span state);
      let inner_attributes, nested_items = parse_items state [] [] false in
      let _closed_nested_module = match_dedent state in
      let nested =
        Ast.Submodule
          {
            name = Some name;
            attributes = attributes @ inner_attributes;
            items = nested_items;
            span = Some (current_span state);
          }
      in
      parse_items state module_attributes (nested :: items) true)
    else
      let module_attr_names =
        [
          "expose"; "cap"; "effect"; "privileges"; "trust"; "policy"; "confirm";
        ]
      in
      let module_attributes, attributes =
        if (not seen_item) && items = [] then
          let m, i =
            List.partition
              (fun (attribute : Ast.attribute) ->
                List.mem attribute.Ast.name module_attr_names)
              attributes
          in
          (module_attributes @ m, i)
        else (module_attributes, attributes)
      in
      let item = parse_item state attributes in
      parse_items state module_attributes (item :: items) true

let parse ~file tokens =
  let parser =
    {
      tokens = Array.of_list tokens;
      position = 0;
      file;
      elided_counter = 0;
      pending_spans = [];
      expr_depth = 0;
    }
  in
  let module_attributes, items = parse_items parser [] [] false in
  let module_ =
    { Ast.name = None; attributes = module_attributes; items; span = None }
  in
  (* Promote the finished AST (and everything it references) to the
     major heap before taking physical addresses for the span table:
     major-heap objects do not move, so keys stay valid for the
     whole checking phase. *)
  Gc.major ();
  List.iter
    (fun (expression, span) -> Ast.register_expression_span expression span)
    (List.rev parser.pending_spans);
  module_

let parse_source ~file contents =
  let tokens = Lexer.lex ~file contents in
  parse ~file tokens

let parse_or_diagnostic ~file contents =
  match parse_source ~file contents with
  | module_ -> Ok module_
  | exception Parse_error error ->
      Error
        [
          Diagnostic.error ~code:error.code ~message:error.message
            ~span:error.span ();
        ]
  | exception Lexer.Lexer_error error ->
      Error
        [
          Diagnostic.error ~code:error.code ~message:error.message
            ~span:error.span ();
        ]
