(* Reconstruct a synthetic Ast.module_ from a generated .piai contract so
   the checker can typecheck importers against the contract alone
   (separate compilation, check-only). Only schema 0.3 is accepted;
   it renders exposed exceptions, traits with their implementations
   (associated types and trait type arguments), and default
   expressions over a reconstructible subset, so all of those cross
   the contract boundary. Function bodies are absent, so the driver
   rejects builds that would need contract-only modules unless
   objects are linked. *)

exception Load_error of string

let fail message = raise (Load_error message)
let get_string_opt obj key = Option.bind (Json.get key obj) Json.as_string

let get_list_opt obj key =
  match Json.get key obj with Some (Json.Arr items) -> Some items | _ -> None

let get_bool_opt obj key =
  match Json.get key obj with Some (Json.Bool value) -> Some value | _ -> None

let string_list obj key =
  match get_list_opt obj key with
  | Some items -> List.filter_map Json.as_string items
  | None -> []

(* ---- rendered type parser ------------------------------------------- *)

type type_parser = { source : string; mutable index : int }

let parser_peek parser =
  if parser.index < String.length parser.source then
    Some parser.source.[parser.index]
  else None

let rec parser_skip_ws parser =
  match parser_peek parser with
  | Some (' ' | '\t') ->
      parser.index <- parser.index + 1;
      parser_skip_ws parser
  | _ -> ()

let parser_is_ident_char c =
  (c >= 'a' && c <= 'z')
  || (c >= 'A' && c <= 'Z')
  || (c >= '0' && c <= '9')
  || c = '_'

let parser_ident parser =
  parser_skip_ws parser;
  let start = parser.index in
  (* Lifetime arguments render with a leading apostrophe
     (`Box['a, T]`); accept it as part of the identifier. *)
  if parser_peek parser = Some '\'' then parser.index <- parser.index + 1;
  let rec scan () =
    match parser_peek parser with
    | Some c when parser_is_ident_char c ->
        parser.index <- parser.index + 1;
        scan ()
    | _ -> ()
  in
  scan ();
  if parser.index = start then fail "expected type name in contract type";
  String.sub parser.source start (parser.index - start)

let normalize_named ~module_name segments =
  let joined = String.concat "::" segments in
  let prefix = module_name ^ "::" in
  if String.starts_with ~prefix joined then
    String.sub joined (String.length prefix)
      (String.length joined - String.length prefix)
  else String.concat "." segments

let rec parse_rendered_type ~module_name parser =
  parser_skip_ws parser;
  match parser_peek parser with
  | Some '(' -> (
      parser.index <- parser.index + 1;
      parser_skip_ws parser;
      let elements =
        match parser_peek parser with
        | Some ')' ->
            parser.index <- parser.index + 1;
            []
        | _ ->
            let rec elements acc =
              let element = parse_rendered_type ~module_name parser in
              parser_skip_ws parser;
              match parser_peek parser with
              | Some ',' ->
                  parser.index <- parser.index + 1;
                  elements (element :: acc)
              | Some ')' ->
                  parser.index <- parser.index + 1;
                  List.rev (element :: acc)
              | _ -> fail "expected `,` or `)` in contract type"
            in
            elements []
      in
      parser_skip_ws parser;
      if parser_peek parser = Some '-' then (
        (* function type: `(params) -> ret` *)
        if
          parser.index + 1 >= String.length parser.source
          || parser.source.[parser.index + 1] <> '>'
        then fail "malformed arrow in contract type";
        parser.index <- parser.index + 2;
        let return_type = parse_rendered_type ~module_name parser in
        Ast.FunctionOf (elements, return_type))
      else
        match elements with
        | [] -> Ast.Unit
        | [ single ] -> single
        | _ -> Ast.TupleOf elements)
  | Some _ ->
      let segments =
        let first = parser_ident parser in
        let rec more acc =
          parser_skip_ws parser;
          if
            parser.index + 1 < String.length parser.source
            && parser.source.[parser.index] = ':'
            && parser.source.[parser.index + 1] = ':'
          then (
            parser.index <- parser.index + 2;
            more (parser_ident parser :: acc))
          else if parser_peek parser = Some '.' then (
            parser.index <- parser.index + 1;
            more (parser_ident parser :: acc))
          else List.rev acc
        in
        more [ first ]
      in
      parser_skip_ws parser;
      let type_args =
        match parser_peek parser with
        | Some '[' ->
            parser.index <- parser.index + 1;
            let rec args acc =
              let arg = parse_rendered_type ~module_name parser in
              parser_skip_ws parser;
              match parser_peek parser with
              | Some ',' ->
                  parser.index <- parser.index + 1;
                  args (arg :: acc)
              | Some ']' ->
                  parser.index <- parser.index + 1;
                  List.rev (arg :: acc)
              | _ -> fail "expected `,` or `]` in contract type"
            in
            Some (args [])
        | _ -> None
      in
      let base = normalize_named ~module_name segments in
      let is_capitalized segment =
        segment <> "" && segment.[0] >= 'A' && segment.[0] <= 'Z'
      in
      let plain =
        match (segments, type_args) with
        | [ param; associated ], None
          when is_capitalized param && is_capitalized associated ->
            (* `X::Item` / `Self::Item` projections render with `::`;
               two capitalized segments cannot be a module-qualified
               named type (those carry the lowercase module prefix). *)
            Ast.TypeProjection (param, associated, [])
        | [ param; associated ], Some arguments
          when is_capitalized param && is_capitalized associated ->
            Ast.TypeProjection (param, associated, arguments)
        | [ "unit" ], None -> Ast.Unit
        | [ "bool" ], None -> Ast.Bool
        | [ "int" ], None -> Ast.Int
        | [ "float" ], None -> Ast.Float
        | [ "str" ], None -> Ast.Str
        | [ "bytes" ], None -> Ast.Bytes
        | [ "list" ], Some [ element ] -> Ast.ListOf element
        | [ "option" ], Some [ element ] -> Ast.OptionOf element
        | [ "result" ], Some [ ok; error ] -> Ast.ResultOf (ok, error)
        | _, Some arguments -> Ast.Apply (base, arguments)
        | _, None -> Ast.Named base
      in
      parser_skip_ws parser;
      if parser_peek parser = Some '-' then (
        if
          parser.index + 1 >= String.length parser.source
          || parser.source.[parser.index + 1] <> '>'
        then fail "malformed arrow in contract type";
        parser.index <- parser.index + 2;
        Ast.FunctionOf ([ plain ], parse_rendered_type ~module_name parser))
      else plain
  | None -> fail "unexpected end of contract type"

let parse_type_string ~module_name source =
  let parser = { source; index = 0 } in
  let parsed = parse_rendered_type ~module_name parser in
  parser_skip_ws parser;
  if parser.index <> String.length source then
    fail ("trailing characters in contract type `" ^ source ^ "`");
  parsed

let parse_return_type ~module_name signature =
  match parse_type_string ~module_name signature with
  | Ast.FunctionOf (_, return_type) -> return_type
  | _ -> fail ("unsupported function signature in contract: `" ^ signature ^ "`")

(* Structured type encoding (schema 0.1): types cross the contract
   boundary as JSON objects, never as rendered prose. *)
let rec type_of_json ~module_name json =
  match json with
  | Json.Obj fields -> (
      let field name =
        match List.assoc_opt name fields with
        | Some value -> value
        | None -> fail ("contract type missing field `" ^ name ^ "`")
      in
      let kind =
        match List.assoc_opt "kind" fields with
        | Some (Json.Str kind) -> kind
        | _ -> fail "contract type missing kind"
      in
      let string_field name =
        match field name with
        | Json.Str value -> value
        | _ -> fail ("contract type field `" ^ name ^ "` must be a string")
      in
      let list_field name =
        match field name with
        | Json.Arr items -> items
        | _ -> fail ("contract type field `" ^ name ^ "` must be an array")
      in
      let item = type_of_json ~module_name in
      match kind with
      | "unit" -> Ast.Unit
      | "bool" -> Ast.Bool
      | "int" -> Ast.Int
      | "float" -> Ast.Float
      | "str" -> Ast.Str
      | "bytes" -> Ast.Bytes
      | "error" -> Ast.Named "error"
      | "var" -> Ast.Named (string_field "name")
      | "list" -> Ast.ListOf (item (field "element"))
      | "option" -> Ast.OptionOf (item (field "element"))
      | "result" -> Ast.ResultOf (item (field "ok"), item (field "error"))
      | "tuple" -> (
          match List.map item (list_field "items") with
          | [] -> Ast.Unit
          | [ single ] -> single
          | items -> Ast.TupleOf items)
      | "named" -> (
          let name = string_field "name" in
          let args = List.map item (list_field "args") in
          let segments =
            String.split_on_char ':' name |> List.filter (( <> ) "")
          in
          let capitalized segment =
            segment <> "" && segment.[0] >= 'A' && segment.[0] <= 'Z'
          in
          match segments with
          | [ param; associated ]
            when capitalized param && capitalized associated ->
              Ast.TypeProjection (param, associated, args)
          | _ -> if args = [] then Ast.Named name else Ast.Apply (name, args))
      | "fun" ->
          Ast.FunctionOf
            (List.map item (list_field "params"), item (field "return"))
      | "fun_named" ->
          Ast.FunctionOf
            ( List.map
                (fun param ->
                  match param with
                  | Json.Obj _ -> item (field_of param "type")
                  | _ -> fail "contract fun_named param must be an object")
                (list_field "params"),
              item (field "return") )
      | other -> fail ("unknown contract type kind `" ^ other ^ "`"))
  | _ -> fail "contract type must be a JSON object (schema 0.1)"

and field_of json name =
  match json with
  | Json.Obj fields -> (
      match List.assoc_opt name fields with
      | Some value -> value
      | None -> fail ("contract type missing field `" ^ name ^ "`"))
  | _ -> fail "contract type must be a JSON object (schema 0.1)"

(* Render an Ast.type_expr back to the textual grammar the trait
   substitution pipeline consumes (trait_type_args, associated
   types, supertrait args). *)
let rec rendered_of_type_expr = function
  | Ast.Unit -> "unit"
  | Ast.Bool -> "bool"
  | Ast.Int -> "int"
  | Ast.Float -> "float"
  | Ast.Str -> "str"
  | Ast.Bytes -> "bytes"
  | Ast.Named name -> name
  | Ast.Apply (name, args) ->
      name ^ "["
      ^ String.concat ", " (List.map rendered_of_type_expr args)
      ^ "]"
  | Ast.ListOf item -> "list[" ^ rendered_of_type_expr item ^ "]"
  | Ast.OptionOf item -> "option[" ^ rendered_of_type_expr item ^ "]"
  | Ast.ResultOf (ok, error) ->
      "result[" ^ rendered_of_type_expr ok ^ ", "
      ^ rendered_of_type_expr error
      ^ "]"
  | Ast.TupleOf items ->
      "(" ^ String.concat ", " (List.map rendered_of_type_expr items) ^ ")"
  | Ast.FunctionOf (params, return_) ->
      "("
      ^ String.concat ", " (List.map rendered_of_type_expr params)
      ^ ") -> "
      ^ rendered_of_type_expr return_
  | Ast.TypeProjection (base, associated, args) ->
      base ^ "::" ^ associated
      ^
      if args = [] then ""
      else "[" ^ String.concat ", " (List.map rendered_of_type_expr args) ^ "]"

(* ---- synthetic defaults for primitive types -------------------------- *)

let rec default_for_type = function
  | Ast.Unit -> Some (Ast.Literal Ast.UnitLiteral)
  | Ast.Bool -> Some (Ast.Literal (Ast.BoolLiteral false))
  | Ast.Int -> Some (Ast.Literal (Ast.IntLiteral "0"))
  | Ast.Float -> Some (Ast.Literal (Ast.FloatLiteral "0.0"))
  | Ast.Str -> Some (Ast.Literal (Ast.StringLiteral ""))
  | Ast.Bytes -> Some (Ast.Literal (Ast.BytesLiteral ""))
  | Ast.ListOf _ -> Some (Ast.List [])
  | Ast.OptionOf _ -> Some (Ast.Variable "None")
  | Ast.TupleOf elements ->
      let defaults = List.map default_for_type elements in
      if List.for_all Option.is_some defaults then
        Some (Ast.Tuple (List.map Option.get defaults))
      else None
  | Ast.ResultOf (ok, _) -> (
      match default_for_type ok with
      | Some value ->
          Some (Ast.Call (Ast.Constructor "Ok", [ { Ast.name = None; value } ]))
      | None -> None)
  | _ -> None

(* ---- default expression decoding -------------------------------------- *)

let rec expression_of_json value =
  let items_of key =
    match get_list_opt value key with Some items -> items | None -> []
  in
  let decode_all jsons =
    let rec loop acc = function
      | [] -> Some (List.rev acc)
      | json :: rest -> (
          match expression_of_json json with
          | Some decoded -> loop (decoded :: acc) rest
          | None -> None)
    in
    loop [] jsons
  in
  let sub key = Option.bind (Json.get key value) expression_of_json in
  match get_string_opt value "kind" with
  | Some "int" ->
      Option.map
        (fun raw -> Ast.Literal (Ast.IntLiteral raw))
        (get_string_opt value "value")
  | Some "float" ->
      Option.map
        (fun raw -> Ast.Literal (Ast.FloatLiteral raw))
        (get_string_opt value "value")
  | Some "char" ->
      Option.bind (get_string_opt value "value") (fun raw ->
          Option.map
            (fun codepoint -> Ast.Literal (Ast.CharLiteral codepoint))
            (int_of_string_opt raw))
  | Some "bool" ->
      Option.map
        (fun flag -> Ast.Literal (Ast.BoolLiteral flag))
        (get_bool_opt value "value")
  | Some "str" ->
      Option.map
        (fun text -> Ast.Literal (Ast.StringLiteral text))
        (get_string_opt value "value")
  | Some "bytes" ->
      Option.map
        (fun text -> Ast.Literal (Ast.BytesLiteral text))
        (get_string_opt value "value")
  | Some "unit" -> Some (Ast.Literal Ast.UnitLiteral)
  | Some "var" ->
      Option.map (fun name -> Ast.Variable name) (get_string_opt value "name")
  | Some "ctor" ->
      Option.map
        (fun name -> Ast.Constructor name)
        (get_string_opt value "name")
  | Some "ctor_value" ->
      Option.map
        (fun name -> Ast.ConstructorValue name)
        (get_string_opt value "name")
  | Some "list" ->
      Option.map (fun items -> Ast.List items) (decode_all (items_of "items"))
  | Some "tuple" ->
      Option.map (fun items -> Ast.Tuple items) (decode_all (items_of "items"))
  | Some "call" -> (
      match sub "callee" with
      | None -> None
      | Some callee ->
          let decoded =
            List.map
              (fun argument ->
                match
                  Option.bind (Json.get "value" argument) expression_of_json
                with
                | Some value ->
                    Some { Ast.name = get_string_opt argument "name"; value }
                | None -> None)
              (items_of "args")
          in
          if List.for_all Option.is_some decoded then
            Some (Ast.Call (callee, List.map Option.get decoded))
          else None)
  | Some "binary" -> (
      let operator =
        match get_string_opt value "op" with
        | Some "add" -> Some Ast.Add
        | Some "subtract" -> Some Ast.Subtract
        | Some "multiply" -> Some Ast.Multiply
        | Some "divide" -> Some Ast.Divide
        | Some "modulo" -> Some Ast.Modulo
        | Some "equal" -> Some Ast.Equal
        | Some "not_equal" -> Some Ast.NotEqual
        | Some "less" -> Some Ast.Less
        | Some "less_equal" -> Some Ast.LessEqual
        | Some "greater" -> Some Ast.Greater
        | Some "greater_equal" -> Some Ast.GreaterEqual
        | Some "and" -> Some Ast.And
        | Some "or" -> Some Ast.Or
        | Some "in" -> Some Ast.In
        | Some "bitand" -> Some Ast.BitAnd
        | Some "bitor" -> Some Ast.BitOr
        | Some "bitxor" -> Some Ast.BitXor
        | Some "shl" -> Some Ast.Shl
        | Some "shr" -> Some Ast.Shr
        | _ -> None
      in
      match (operator, sub "left", sub "right") with
      | Some operator, Some left, Some right ->
          Some (Ast.Binary (operator, left, right))
      | _ -> None)
  | Some "unary" -> (
      let operator =
        match get_string_opt value "op" with
        | Some "negate" -> Some Ast.Negate
        | Some "not" -> Some Ast.Not
        | Some "bitnot" -> Some Ast.BitNot
        | _ -> None
      in
      match (operator, sub "value") with
      | Some operator, Some operand -> Some (Ast.Unary (operator, operand))
      | _ -> None)
  | Some "field" -> (
      match (sub "record", get_string_opt value "name") with
      | Some record, Some name -> Some (Ast.Field (record, name))
      | _ -> None)
  | Some "index" -> (
      match (sub "collection", sub "index") with
      | Some collection, Some index -> Some (Ast.Index (collection, index))
      | _ -> None)
  | Some "conditional" -> (
      match (sub "condition", sub "then_value", sub "else_value") with
      | Some condition, Some then_value, Some else_value ->
          Some (Ast.Conditional (condition, then_value, else_value))
      | _ -> None)
  | Some "fstring" ->
      let decoded =
        List.map
          (fun part ->
            match get_string_opt part "kind" with
            | Some "lit" ->
                Option.map
                  (fun text -> Ast.FLiteral text)
                  (get_string_opt part "value")
            | Some "expr" ->
                Option.map
                  (fun expression -> Ast.FExpression expression)
                  (Option.bind (Json.get "value" part) expression_of_json)
            | _ -> None)
          (items_of "parts")
      in
      if List.for_all Option.is_some decoded then
        Some (Ast.FString (List.map Option.get decoded))
      else None
  | _ -> None

(* A rendered default expression wins over the primitive synthesis;
   unencodable or absent defaults fall back to it. *)
let default_of_json obj type_expr =
  match Json.get "default" obj with
  | Some (Json.Obj _ as encoded) -> (
      match expression_of_json encoded with
      | Some expression -> Some expression
      | None -> default_for_type type_expr)
  | _ -> default_for_type type_expr

let rec statement_of_json ~module_name value =
  let sub_expr key = Option.bind (Json.get key value) expression_of_json in
  let sub_block key =
    match Json.get key value with
    | Some (Json.Arr items) -> block_of_json ~module_name items
    | _ -> None
  in
  match get_string_opt value "kind" with
  | Some "expr" ->
      Option.map (fun expression -> Ast.Expr expression) (sub_expr "value")
  | Some "let" -> (
      match (get_string_opt value "name", sub_expr "value") with
      | Some name, Some let_value ->
          let type_expr =
            match Json.get "type" value with
            | Some json -> Some (type_of_json ~module_name json)
            | _ -> None
          in
          Some
            (Ast.Let
               {
                 Ast.let_name = name;
                 let_type = type_expr;
                 let_value;
                 let_mutable =
                   (match Json.get "mutable" value with
                   | Some (Json.Bool flag) -> flag
                   | _ -> false);
                 let_recursive =
                   (match Json.get "recursive" value with
                   | Some (Json.Bool flag) -> flag
                   | _ -> false);
                 let_span = None;
               })
      | _ -> None)
  | Some "assign" -> (
      match (get_string_opt value "name", sub_expr "value") with
      | Some name, Some value -> Some (Ast.Assign (name, value, None))
      | _ -> None)
  | Some "field_assign" -> (
      match
        ( get_string_opt value "name",
          get_string_opt value "field",
          sub_expr "value" )
      with
      | Some name, Some field, Some value ->
          Some (Ast.FieldAssign (name, field, value, None))
      | _ -> None)
  | Some "nested_field_assign" -> (
      match (get_string_opt value "name", sub_expr "value") with
      | Some name, Some assigned ->
          Some
            (Ast.NestedFieldAssign
               (name, string_list value "path", assigned, None))
      | _ -> None)
  | Some "index_assign" -> (
      match
        (get_string_opt value "name", sub_expr "index", sub_expr "value")
      with
      | Some name, Some index, Some value ->
          Some (Ast.IndexAssign (name, index, value, None))
      | _ -> None)
  | Some "return" -> (
      match Json.get "value" value with
      | Some (Json.Obj _ as encoded) ->
          Option.map
            (fun expression -> Ast.Return (Some expression, None))
            (expression_of_json encoded)
      | _ -> Some (Ast.Return (None, None)))
  | Some "if" -> (
      let elifs =
        match Json.get "elifs" value with
        | Some (Json.Arr elif_items) ->
            let decoded =
              List.map
                (fun elif ->
                  match
                    ( sub_expr_of elif "condition",
                      sub_block_of ~module_name elif "then_body" )
                  with
                  | Some condition, Some body -> Some (condition, body)
                  | _ -> None)
                elif_items
            in
            if List.for_all Option.is_some decoded then
              Some (List.map Option.get decoded)
            else None
        | _ -> None
      in
      match (sub_expr "condition", sub_block "then_body", elifs) with
      | Some condition, Some then_body, Some elifs -> (
          match Json.get "else_body" value with
          | Some (Json.Arr _) ->
              Option.map
                (fun else_body ->
                  Ast.If
                    {
                      Ast.condition;
                      then_body;
                      elifs;
                      else_body = Some else_body;
                      if_span = None;
                    })
                (sub_block "else_body")
          | _ ->
              Some
                (Ast.If
                   {
                     Ast.condition;
                     then_body;
                     elifs;
                     else_body = None;
                     if_span = None;
                   }))
      | _ -> None)
  | Some "while" -> (
      match (sub_expr "condition", sub_block "body") with
      | Some condition, Some body -> Some (Ast.While (condition, body, None))
      | _ -> None)
  | Some "for" -> (
      match
        (get_string_opt value "name", sub_expr "collection", sub_block "body")
      with
      | Some name, Some collection, Some body ->
          Some (Ast.For (name, collection, body, None))
      | _ -> None)
  | Some "with" ->
      let capabilities =
        match Json.get "capabilities" value with
        | Some (Json.Arr caps) ->
            List.filter_map
              (fun cap ->
                match
                  (get_string_opt cap "name", get_string_opt cap "type")
                with
                | Some name, Some type_text ->
                    Some (name, parse_type_string ~module_name type_text)
                | _ -> None)
              caps
        | _ -> []
      in
      Option.map
        (fun body -> Ast.With (capabilities, body, None))
        (sub_block "body")
  | Some "break" -> Some Ast.Break
  | Some "continue" -> Some Ast.Continue
  | Some "errdefer" ->
      Option.map (fun body -> Ast.Errdefer body) (sub_block "body")
  | _ -> None

and sub_expr_of value key = Option.bind (Json.get key value) expression_of_json

and sub_block_of ~module_name value key =
  match Json.get key value with
  | Some (Json.Arr items) -> block_of_json ~module_name items
  | _ -> None

and block_of_json ~module_name items =
  let decoded = List.map (statement_of_json ~module_name) items in
  if List.for_all Option.is_some decoded then Some (List.map Option.get decoded)
  else None

(* ---- item synthesis --------------------------------------------------- *)

let attribute ~name ~payload = { Ast.name; payload; span = None }

let list_attribute kind payload =
  match payload with [] -> [] | _ -> [ attribute ~name:kind ~payload ]

let privilege_param_of_json param =
  match (get_string_opt param "name", Json.get "value" param) with
  | Some param_name, Some value -> (
      match (get_string_opt value "kind", Json.get "value" value) with
      | Some "int", Some (Json.Int number) ->
          Some (param_name, Check_attributes.PInt number)
      | Some "int_list", Some (Json.Arr items) ->
          let numbers = List.filter_map Json.as_int items in
          if List.length numbers = List.length items then
            Some (param_name, Check_attributes.PIntList numbers)
          else None
      | Some "str_list", Some (Json.Arr items) ->
          let texts = List.filter_map Json.as_string items in
          if List.length texts = List.length items then
            Some (param_name, Check_attributes.PStrList texts)
          else None
      | _ -> None)
  | _ -> None

let privilege_of_json entry =
  match (get_string_opt entry "name", get_list_opt entry "params") with
  | Some name, Some params ->
      let decoded = List.map privilege_param_of_json params in
      if List.for_all Option.is_some decoded then
        Some
          {
            Check_attributes.priv_name = name;
            priv_params = List.map Option.get decoded;
          }
      else None
  | _ -> None

(* Present-but-empty is meaningful (`#[privileges()]` forbids every
   privilege), so presence in the JSON yields an attribute even when
   the list is empty; an absent field yields none. A malformed entry
   or parameter rejects the whole contract (fail-closed): silently
   dropping a bound would widen the privilege beyond what the
   contract states. *)
let privileges_attribute_of_json obj key =
  match Json.get key obj with
  | Some (Json.Arr entries) ->
      let decoded = List.map privilege_of_json entries in
      if not (List.for_all Option.is_some decoded) then
        fail ("malformed privilege entry in .piai contract (`" ^ key ^ "`)");
      [
        attribute ~name:"privileges"
          ~payload:
            (List.map Option.get decoded
            |> List.map Check_attributes.privilege_string);
      ]
  | Some Json.Null -> []
  | Some _ -> fail ("malformed privileges in .piai contract (`" ^ key ^ "`)")
  | _ -> []

let parse_constraints ~module_name obj =
  match get_list_opt obj "type_param_constraints" with
  | None -> ([], [])
  | Some entries ->
      let simple = ref [] in
      let with_args = ref [] in
      List.iter
        (fun entry ->
          match
            (get_string_opt entry "name", get_list_opt entry "constraints")
          with
          | Some param, Some constraints ->
              List.iter
                (fun constraint_json ->
                  match Json.as_string constraint_json with
                  | Some text ->
                      if String.contains text '[' then
                        match parse_type_string ~module_name text with
                        | Ast.Apply (trait_name, args) ->
                            (* Mirror the parser: arg'd constraints also
                               appear in the simple name list (projection
                               parameter discovery reads that list). *)
                            simple := (param, [ trait_name ]) :: !simple;
                            with_args := (param, trait_name, args) :: !with_args
                        | Ast.Named trait_name ->
                            simple := (param, [ trait_name ]) :: !simple
                        | _ -> ()
                      else simple := (param, [ text ]) :: !simple
                  | None -> ())
                constraints
          | _ -> ())
        entries;
      (List.rev !simple, List.rev !with_args)

(* `parse_constraints` yields one simple entry per constraint; merge
   them back into one list per type parameter, preserving order. *)
let merge_simple_constraints simple =
  List.fold_left
    (fun accumulated (param, names) ->
      match List.assoc_opt param accumulated with
      | Some existing ->
          List.remove_assoc param accumulated @ [ (param, existing @ names) ]
      | None -> accumulated @ [ (param, names) ])
    [] simple

let field_of_json ~module_name ~with_default obj =
  match (get_string_opt obj "name", Json.get "type" obj) with
  | Some name, Some type_json ->
      let type_expr = type_of_json ~module_name type_json in
      let has_default =
        match get_bool_opt obj "has_default" with
        | Some value -> value
        | None -> false
      in
      Some
        ({
           Ast.name;
           type_expr;
           default =
             (if with_default && has_default then default_of_json obj type_expr
              else None);
           span = None;
         }
          : Ast.field)
  | _ -> None

let is_positional_name name =
  String.starts_with ~prefix:"arg" name
  && String.length name > 3
  && String.for_all
       (fun c -> c >= '0' && c <= '9')
       (String.sub name 3 (String.length name - 3))

let item_of_json ~module_name obj =
  match get_string_opt obj "kind" with
  | Some "record" -> (
      match get_string_opt obj "name" with
      | Some name ->
          let fields =
            match get_list_opt obj "fields" with
            | Some fields ->
                List.filter_map
                  (field_of_json ~module_name ~with_default:true)
                  fields
            | None -> []
          in
          let simple_constraints, constraint_args =
            parse_constraints ~module_name obj
          in
          Some
            (Ast.Record
               {
                 Ast.name;
                 type_params = string_list obj "type_params";
                 type_param_constraints =
                   merge_simple_constraints simple_constraints;
                 type_param_constraint_args = constraint_args;
                 attributes =
                   ((match string_list obj "derive" with
                    | [] -> []
                    | payload -> [ attribute ~name:"derive" ~payload ])
                   @
                   if get_bool_opt obj "linear" = Some true then
                     [ attribute ~name:"linear" ~payload:[] ]
                   else []);
                 fields;
                 span = None;
               })
      | None -> None)
  | Some "enum" -> (
      match get_string_opt obj "name" with
      | Some name ->
          let cases =
            match get_list_opt obj "constructors" with
            | Some constructors ->
                List.filter_map
                  (fun constructor ->
                    match get_string_opt constructor "name" with
                    | None -> None
                    | Some case_name ->
                        let params =
                          match get_list_opt constructor "params" with
                          | Some params -> params
                          | None -> []
                        in
                        let payload =
                          List.filter_map
                            (fun param ->
                              match Json.get "type" param with
                              | Some json ->
                                  Some (type_of_json ~module_name json)
                              | None -> None)
                            params
                        in
                        let names =
                          List.filter_map
                            (fun param -> get_string_opt param "name")
                            params
                        in
                        let payload_names =
                          if
                            names <> [] && List.for_all is_positional_name names
                          then []
                          else if List.length names = List.length payload then
                            names
                          else []
                        in
                        Some
                          {
                            Ast.name = case_name;
                            payload;
                            payload_names;
                            span = None;
                          })
                  constructors
            | None -> []
          in
          let simple_constraints, constraint_args =
            parse_constraints ~module_name obj
          in
          Some
            (Ast.Enum
               {
                 Ast.name;
                 type_params = string_list obj "type_params";
                 type_param_constraints =
                   merge_simple_constraints simple_constraints;
                 type_param_constraint_args = constraint_args;
                 attributes =
                   ((match string_list obj "derive" with
                    | [] -> []
                    | payload -> [ attribute ~name:"derive" ~payload ])
                   @
                   if get_bool_opt obj "linear" = Some true then
                     [ attribute ~name:"linear" ~payload:[] ]
                   else []);
                 cases;
                 span = None;
               })
      | None -> None)
  | Some "exception" -> (
      match get_string_opt obj "name" with
      | Some name ->
          let params =
            match get_list_opt obj "params" with
            | Some params -> params
            | None -> []
          in
          let payload =
            List.filter_map
              (fun param ->
                match Json.get "type" param with
                | Some json -> Some (type_of_json ~module_name json)
                | None -> None)
              params
          in
          let names =
            List.filter_map (fun param -> get_string_opt param "name") params
          in
          let payload_names =
            if names <> [] && List.for_all is_positional_name names then []
            else if List.length names = List.length payload then names
            else []
          in
          Some
            (Ast.Exception
               {
                 Ast.name;
                 type_params = string_list obj "type_params";
                 payload;
                 payload_names;
                 attributes = [];
                 span = None;
               })
      | None -> None)
  | Some "opaque" -> (
      match get_string_opt obj "name" with
      | Some name ->
          Some
            (Ast.Opaque
               {
                 Ast.name;
                 type_params = string_list obj "type_params";
                 type_param_constraints = [];
                 type_param_constraint_args = [];
                 attributes =
                   (if get_bool_opt obj "linear" = Some true then
                      [ attribute ~name:"linear" ~payload:[] ]
                    else []);
                 fields = [];
                 span = None;
               })
      | None -> None)
  | Some "function" -> (
      match
        (get_string_opt obj "name", get_string_opt obj "type_signature")
      with
      | Some name, Some signature ->
          let simple_constraints, constraint_args =
            parse_constraints ~module_name obj
          in
          let lifetime_bound_constraints =
            match get_list_opt obj "lifetime_bounds" with
            | None -> []
            | Some bounds ->
                List.filter_map
                  (fun bound ->
                    match
                      (get_string_opt bound "from", get_string_opt bound "to")
                    with
                    | Some source, Some target -> Some (source, [ target ])
                    | _ -> None)
                  bounds
          in
          let params =
            match get_list_opt obj "params" with
            | Some params ->
                List.filter_map
                  (fun param ->
                    match
                      (get_string_opt param "name", Json.get "type" param)
                    with
                    | Some param_name, Some type_json ->
                        let type_expr = type_of_json ~module_name type_json in
                        let has_default =
                          match get_bool_opt param "has_default" with
                          | Some value -> value
                          | None -> false
                        in
                        Some
                          ({
                             Ast.name = param_name;
                             type_expr;
                             default =
                               (if has_default then
                                  default_of_json param type_expr
                                else None);
                             span = None;
                           }
                            : Ast.parameter)
                    | _ -> None)
                  params
            | None -> []
          in
          let data_attributes =
            match Json.get "data" obj with
            | Some data when List.mem "secret" (string_list data "output") ->
                list_attribute "data" [ "secret" ]
            | _ -> []
          in
          Some
            (Ast.Function
               {
                 Ast.name;
                 type_params =
                   string_list obj "type_params"
                   @ string_list obj "lifetime_params";
                 type_param_constraints =
                   merge_simple_constraints
                     (simple_constraints @ lifetime_bound_constraints);
                 type_param_constraint_args = constraint_args;
                 params;
                 return_type =
                   Some
                     (match Json.get "return_type" obj with
                     | Some json -> type_of_json ~module_name json
                     | None -> parse_return_type ~module_name signature);
                 attributes =
                   (list_attribute "cap" (string_list obj "required_cap")
                   @ list_attribute "effect" (string_list obj "effects")
                   @ privileges_attribute_of_json obj "privileges"
                   @ data_attributes
                   @
                   match get_string_opt obj "extern" with
                   | Some symbol ->
                       [ attribute ~name:"extern" ~payload:[ symbol ] ]
                   | None -> []);
                 body = [];
                 span = None;
               })
      | _ -> None)
  | Some "value" -> (
      match
        ( get_string_opt obj "name",
          match Json.get "type" obj with
          | Some _ as json -> json
          | None -> Json.get "type_signature" obj )
      with
      | Some name, Some (Json.Obj _ as json) -> (
          let type_expr = type_of_json ~module_name json in
          match default_for_type type_expr with
          | Some value ->
              Some
                (Ast.Value
                   {
                     Ast.name;
                     type_expr = Some type_expr;
                     value;
                     attributes = [];
                     span = None;
                   })
          | None -> None)
      | _ -> None)
  | _ -> None

(* Substitute whole identifier tokens (including `A::B` chains such as
   `Self::Item`) in a rendered type string. Used to specialize trait
   method signatures for a reconstructed implementation: `Self` becomes
   the target type, trait type parameters become the impl's type
   arguments, and `Self::Assoc` becomes the associated type. *)
let substitute_rendered replacements text =
  (* [replacements] entries are (key, gat_params, rendered_value): a
     generic associated projection `Key[args]` in the input is replaced
     by the associated type with its parameters substituted by the
     bracket arguments; plain entries have no parameters. *)
  let is_ident_start c =
    (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || c = '_'
  in
  let is_ident_char c = is_ident_start c || (c >= '0' && c <= '9') in
  let split_top_level str =
    let parts = ref [] in
    let current = Buffer.create 16 in
    let depth = ref 0 in
    String.iter
      (fun char ->
        match char with
        | '[' | '(' ->
            incr depth;
            Buffer.add_char current char
        | ']' | ')' ->
            decr depth;
            Buffer.add_char current char
        | ',' when !depth = 0 ->
            parts := Buffer.contents current :: !parts;
            Buffer.clear current
        | char -> Buffer.add_char current char)
      str;
    parts := Buffer.contents current :: !parts;
    List.map String.trim (List.rev !parts)
  in
  let read_bracket_args text index =
    let length = String.length text in
    if !index < length && text.[!index] = '[' then (
      incr index;
      let start = !index in
      let depth = ref 1 in
      while !index < length && !depth > 0 do
        (match text.[!index] with
        | '[' -> incr depth
        | ']' -> decr depth
        | _ -> ());
        if !depth > 0 then incr index
      done;
      let inside = String.sub text start (!index - start) in
      if !index < length then incr index;
      if String.trim inside = "" then [] else split_top_level inside)
    else []
  in
  let rec substitute replacements text =
    let buffer = Buffer.create (String.length text + 16) in
    let length = String.length text in
    let index = ref 0 in
    let read_ident () =
      let start = !index in
      while !index < length && is_ident_char text.[!index] do
        incr index
      done;
      String.sub text start (!index - start)
    in
    while !index < length do
      let char = text.[!index] in
      if is_ident_start char then
        let first = read_ident () in
        let combined =
          if
            !index + 2 < length
            && text.[!index] = ':'
            && text.[!index + 1] = ':'
            && is_ident_start text.[!index + 2]
          then (
            index := !index + 2;
            first ^ "::" ^ read_ident ())
          else first
        in
        match
          List.find_opt (fun (key, _, _) -> key = combined) replacements
        with
        | Some (_, [], replacement) -> Buffer.add_string buffer replacement
        | Some (_, params, replacement) ->
            let args = read_bracket_args text index in
            if List.length args = List.length params then
              Buffer.add_string buffer
                (substitute
                   (List.map2 (fun p a -> (p, [], a)) params args @ replacements)
                   replacement)
            else Buffer.add_string buffer combined
        | None -> Buffer.add_string buffer combined
      else (
        Buffer.add_char buffer char;
        incr index)
    done;
    Buffer.contents buffer
  in
  substitute replacements text

let trait_items_of_json ~module_name obj =
  match get_string_opt obj "name" with
  | None -> []
  | Some trait_name ->
      let type_params = string_list obj "type_params" in
      let raw_methods =
        match get_list_opt obj "methods" with
        | None -> []
        | Some methods ->
            List.filter_map
              (fun meth ->
                match get_string_opt meth "name" with
                | None -> None
                | Some name ->
                    let params =
                      match get_list_opt meth "params" with
                      | None -> []
                      | Some params ->
                          List.filter_map
                            (fun param ->
                              match
                                ( get_string_opt param "name",
                                  Json.get "type" param )
                              with
                              | Some param_name, Some type_json ->
                                  Some
                                    ( param_name,
                                      rendered_of_type_expr
                                        (type_of_json ~module_name type_json) )
                              | _ -> None)
                            params
                    in
                    let return_text =
                      match Json.get "return_type" meth with
                      | Some json ->
                          rendered_of_type_expr (type_of_json ~module_name json)
                      | None -> "unit"
                    in
                    let default_body =
                      match Json.get "default_body" meth with
                      | Some (Json.Arr items) ->
                          block_of_json ~module_name items
                      | _ -> None
                    in
                    let simple_constraints, constraint_args =
                      parse_constraints ~module_name meth
                    in
                    let lifetime_bound_constraints =
                      match get_list_opt meth "lifetime_bounds" with
                      | None -> []
                      | Some bounds ->
                          List.filter_map
                            (fun bound ->
                              match
                                ( get_string_opt bound "from",
                                  get_string_opt bound "to" )
                              with
                              | Some source, Some target ->
                                  Some (source, [ target ])
                              | _ -> None)
                            bounds
                    in
                    let simple_constraints =
                      merge_simple_constraints
                        (simple_constraints @ lifetime_bound_constraints)
                    in
                    let rendered_constraints =
                      match get_list_opt meth "type_param_constraints" with
                      | None -> []
                      | Some entries ->
                          List.concat_map
                            (fun entry ->
                              match get_string_opt entry "name" with
                              | None -> []
                              | Some param ->
                                  List.filter_map
                                    (fun constraint_json ->
                                      match Json.as_string constraint_json with
                                      | Some rendered -> Some (param, rendered)
                                      | None -> None)
                                    (match get_list_opt entry "constraints" with
                                    | Some items -> items
                                    | None -> []))
                            entries
                    in
                    Some
                      ( name,
                        string_list meth "type_params"
                        @ string_list meth "lifetime_params",
                        params,
                        return_text,
                        default_body,
                        simple_constraints,
                        constraint_args,
                        rendered_constraints ))
              methods
      in
      let trait_decl =
        Ast.Trait
          {
            Ast.name = trait_name;
            type_params;
            supertraits =
              (match get_list_opt obj "supertraits" with
              | None -> []
              | Some entries ->
                  List.map
                    (fun entry ->
                      let name =
                        Option.value ~default:"" (get_string_opt entry "name")
                      in
                      let args =
                        match Json.get "type_args" entry with
                        | Some (Json.Arr items) ->
                            List.map
                              (fun item ->
                                rendered_of_type_expr
                                  (type_of_json ~module_name item))
                              items
                        | _ -> []
                      in
                      let text =
                        if args = [] then name
                        else name ^ "[" ^ String.concat ", " args ^ "]"
                      in
                      parse_type_string ~module_name text)
                    entries);
            attributes = [];
            associated_types =
              (match get_list_opt obj "associated_types" with
              | None -> []
              | Some entries ->
                  List.filter_map
                    (fun entry ->
                      match Json.as_string entry with
                      | Some name ->
                          Some { Ast.name; type_params = []; default = None }
                      | None -> (
                          match get_string_opt entry "name" with
                          | None -> None
                          | Some name ->
                              let default =
                                match Json.get "default" entry with
                                | Some (Json.Str type_text) ->
                                    Some
                                      (parse_type_string ~module_name type_text)
                                | _ -> None
                              in
                              Some
                                {
                                  Ast.name;
                                  type_params = string_list entry "params";
                                  default;
                                }))
                    entries);
            methods =
              List.map
                (fun ( name,
                       method_type_params,
                       params,
                       return_text,
                       default_body,
                       simple_constraints,
                       constraint_args,
                       _ ) ->
                  {
                    Ast.name;
                    type_params = method_type_params;
                    type_param_constraints = simple_constraints;
                    type_param_constraint_args = constraint_args;
                    params =
                      List.map
                        (fun (param_name, type_text) ->
                          {
                            Ast.name = param_name;
                            type_expr = parse_type_string ~module_name type_text;
                            default = None;
                            span = None;
                          })
                        params;
                    return_type =
                      Some (parse_type_string ~module_name return_text);
                    default_body;
                    span = None;
                  })
                raw_methods;
            span = None;
          }
      in
      let impl_items =
        match get_list_opt obj "implementations" with
        | None -> []
        | Some implementations ->
            List.filter_map
              (fun impl ->
                match get_string_opt impl "target" with
                | None -> None
                | Some target_text ->
                    let trait_arg_texts =
                      match Json.get "trait_type_args" impl with
                      | Some (Json.Arr items) ->
                          List.map
                            (fun item ->
                              rendered_of_type_expr
                                (type_of_json ~module_name item))
                            items
                      | _ -> string_list impl "trait_type_args"
                    in
                    let associated =
                      match get_list_opt impl "associated_types" with
                      | None -> []
                      | Some entries ->
                          List.filter_map
                            (fun entry ->
                              match
                                ( get_string_opt entry "name",
                                  Json.get "type" entry )
                              with
                              | Some name, Some type_json ->
                                  Some
                                    ( name,
                                      string_list entry "params",
                                      rendered_of_type_expr
                                        (type_of_json ~module_name type_json) )
                              | _ -> None)
                            entries
                    in
                    let replacements =
                      ("Self", [], target_text)
                      :: List.map2
                           (fun param arg -> (param, [], arg))
                           type_params trait_arg_texts
                      @ List.map
                          (fun (name, assoc_params, type_text) ->
                            ("Self::" ^ name, assoc_params, type_text))
                          associated
                    in
                    let substitute text =
                      parse_type_string ~module_name
                        (substitute_rendered replacements text)
                    in
                    let methods =
                      List.filter_map
                        (fun method_name ->
                          match
                            List.find_opt
                              (fun (name, _, _, _, _, _, _, _) ->
                                name = method_name)
                              raw_methods
                          with
                          | None -> None
                          | Some
                              ( _,
                                method_type_params,
                                params,
                                return_text,
                                _,
                                _,
                                _,
                                rendered_constraints ) ->
                              Some
                                {
                                  Ast.name = method_name;
                                  type_params = method_type_params;
                                  type_param_constraints =
                                    (let entries =
                                       List.filter_map
                                         (fun (param, rendered) ->
                                           match
                                             parse_type_string ~module_name
                                               (substitute_rendered replacements
                                                  rendered)
                                           with
                                           | Ast.Apply (cname, cargs) ->
                                               Some (param, cname, cargs)
                                           | Ast.Named cname ->
                                               Some (param, cname, [])
                                           | _ -> None)
                                         rendered_constraints
                                     in
                                     List.fold_left
                                       (fun accumulated (param, _, _) ->
                                         if
                                           List.exists
                                             (fun existing -> existing = param)
                                             accumulated
                                         then accumulated
                                         else accumulated @ [ param ])
                                       [] entries
                                     |> List.map (fun param ->
                                            ( param,
                                              List.filter_map
                                                (fun (p, cname, _) ->
                                                  if p = param then Some cname
                                                  else None)
                                                entries )));
                                  type_param_constraint_args =
                                    List.filter_map
                                      (fun (param, rendered) ->
                                        match
                                          parse_type_string ~module_name
                                            (substitute_rendered replacements
                                               rendered)
                                        with
                                        | Ast.Apply (cname, cargs) ->
                                            Some (param, cname, cargs)
                                        | Ast.Named cname ->
                                            Some (param, cname, [])
                                        | _ -> None)
                                      rendered_constraints;
                                  params =
                                    List.map
                                      (fun (param_name, type_text) ->
                                        {
                                          Ast.name = param_name;
                                          type_expr = substitute type_text;
                                          default = None;
                                          span = None;
                                        })
                                      params;
                                  return_type = Some (substitute return_text);
                                  attributes = [];
                                  body = [];
                                  span = None;
                                })
                        (string_list impl "methods")
                    in
                    let impl_constraints, impl_constraint_args =
                      parse_constraints ~module_name impl
                    in
                    let impl_lifetime_bound_constraints =
                      match get_list_opt impl "lifetime_bounds" with
                      | None -> []
                      | Some bounds ->
                          List.filter_map
                            (fun bound ->
                              match
                                ( get_string_opt bound "from",
                                  get_string_opt bound "to" )
                              with
                              | Some source, Some target ->
                                  Some (source, [ target ])
                              | _ -> None)
                            bounds
                    in
                    Some
                      (Ast.TraitImpl
                         {
                           type_params = string_list impl "type_params";
                           type_param_constraints =
                             merge_simple_constraints
                               (impl_constraints
                              @ impl_lifetime_bound_constraints);
                           type_param_constraint_args = impl_constraint_args;
                           Ast.trait_name;
                           trait_type_args =
                             List.map
                               (parse_type_string ~module_name)
                               trait_arg_texts;
                           target = parse_type_string ~module_name target_text;
                           attributes = [];
                           associated_types =
                             List.map
                               (fun (name, assoc_params, type_text) ->
                                 (name, assoc_params, substitute type_text))
                               associated;
                           methods;
                           span = None;
                         }))
              implementations
      in
      trait_decl :: impl_items

let items_of_json ~module_name obj =
  match get_string_opt obj "kind" with
  | Some "trait" -> trait_items_of_json ~module_name obj
  | _ -> (
      match item_of_json ~module_name obj with
      | Some item -> [ item ]
      | None -> [])

(* ---- external type references in contract signatures ------------- *)

(* Split a qualified name ("mod.path.Type" from rendered text or
   "mod.path::Type" from structured JSON) into (module, type). Only
   lowercase module prefixes qualify: capitalized prefixes are type
   projections or nested locals, which never need an import. Types
   belonging to the contract's own module were already normalized to
   local names (or nested remainders, whose prefix is capitalized). *)
let qualified_external_type ~module_name name =
  let length = String.length name in
  let rec scan index found =
    if index >= length then found
    else if index + 1 < length && name.[index] = ':' && name.[index + 1] = ':'
    then scan (index + 2) (Some (index, 2))
    else if name.[index] = '.' then scan (index + 1) (Some (index, 1))
    else scan (index + 1) found
  in
  match scan 0 None with
  | None -> None
  | Some (index, sep_length) ->
      let module_part = String.sub name 0 index in
      let type_part =
        String.sub name (index + sep_length) (length - index - sep_length)
      in
      let first_is_lower =
        module_part <> ""
        &&
        let c = module_part.[0] in
        (c >= 'a' && c <= 'z') || c = '_'
      in
      let own_prefix =
        String.starts_with ~prefix:(module_name ^ "::") name
        || String.starts_with ~prefix:(module_name ^ ".") name
      in
      if
        first_is_lower && type_part <> "" && module_part <> module_name
        && not own_prefix
      then Some (module_part, type_part)
      else None

let rec collect_refs acc = function
  | Ast.Named name -> name :: acc
  | Ast.Apply (name, args) -> List.fold_left collect_refs (name :: acc) args
  | Ast.TypeProjection (_, _, args) -> List.fold_left collect_refs acc args
  | Ast.ListOf item | Ast.OptionOf item -> collect_refs acc item
  | Ast.ResultOf (ok, error) -> collect_refs (collect_refs acc ok) error
  | Ast.TupleOf items -> List.fold_left collect_refs acc items
  | Ast.FunctionOf (params, return_type) ->
      collect_refs (List.fold_left collect_refs acc params) return_type
  | Ast.Unit | Ast.Bool | Ast.Int | Ast.Float | Ast.Str | Ast.Bytes -> acc

let collect_params_refs acc (params : Ast.parameter list) =
  List.fold_left
    (fun acc (param : Ast.parameter) -> collect_refs acc param.Ast.type_expr)
    acc params

let collect_constraint_refs acc constraints args =
  let names =
    List.concat_map snd constraints @ List.map (fun (_, trait, _) -> trait) args
  in
  let acc = names @ acc in
  List.fold_left
    (fun acc (_, _, types) -> List.fold_left collect_refs acc types)
    acc args

let collect_function_refs acc (func : Ast.function_decl) =
  let acc = collect_params_refs acc func.Ast.params in
  let acc =
    collect_constraint_refs acc func.Ast.type_param_constraints
      func.Ast.type_param_constraint_args
  in
  match func.Ast.return_type with
  | Some return_type -> collect_refs acc return_type
  | None -> acc

let collect_item_refs acc item =
  match item with
  | Ast.Function func -> collect_function_refs acc func
  | Ast.Record (decl : Ast.record_decl) | Ast.Opaque (decl : Ast.record_decl) ->
      List.fold_left
        (fun acc (field : Ast.field) -> collect_refs acc field.Ast.type_expr)
        acc decl.Ast.fields
  | Ast.Enum (decl : Ast.enum_decl) ->
      List.fold_left
        (fun acc (case : Ast.enum_case) ->
          List.fold_left collect_refs acc case.Ast.payload)
        acc decl.Ast.cases
  | Ast.Exception (decl : Ast.exception_decl) ->
      List.fold_left collect_refs acc decl.Ast.payload
  | Ast.TypeAlias (decl : Ast.type_alias_decl) ->
      collect_refs acc decl.Ast.target
  | Ast.Value (decl : Ast.value_decl) -> (
      match decl.Ast.type_expr with
      | Some type_expr -> collect_refs acc type_expr
      | None -> acc)
  | Ast.Trait (decl : Ast.trait_decl) ->
      let acc = List.fold_left collect_refs acc decl.Ast.supertraits in
      let acc =
        List.fold_left
          (fun acc assoc ->
            match assoc.Ast.default with
            | Some type_expr -> collect_refs acc type_expr
            | None -> acc)
          acc decl.Ast.associated_types
      in
      List.fold_left
        (fun acc method_ ->
          let acc = collect_params_refs acc method_.Ast.params in
          let acc =
            collect_constraint_refs acc method_.Ast.type_param_constraints
              method_.Ast.type_param_constraint_args
          in
          match method_.Ast.return_type with
          | Some return_type -> collect_refs acc return_type
          | None -> acc)
        acc decl.Ast.methods
  | Ast.TraitImpl (decl : Ast.trait_impl_decl) ->
      let acc = List.fold_left collect_refs acc decl.Ast.trait_type_args in
      let acc = collect_refs acc decl.Ast.target in
      let acc =
        List.fold_left collect_refs acc
          (List.map
             (fun (_, _, type_expr) -> type_expr)
             decl.Ast.associated_types)
      in
      List.fold_left collect_function_refs acc decl.Ast.methods
  | Ast.Import _ | Ast.Submodule _ -> acc

(* A contract's signatures can reference types owned by other modules
   (e.g. std_fs::FsError). The synthetic module gets an import for
   each such external type so the loader registers the owning module
   before the checker resolves signatures against the contract. *)
let synthesized_imports ~module_name items =
  let refs = List.fold_left collect_item_refs [] items in
  let pairs =
    refs
    |> List.filter_map (qualified_external_type ~module_name)
    |> List.sort_uniq compare
  in
  List.map
    (fun (import_module, name) ->
      Ast.Import
        { Ast.module_name = import_module; Ast.name; alias = None; span = None })
    pairs

let load ~contents =
  let contract =
    try Json.parse contents
    with Json.Parse_error message ->
      fail ("invalid .piai contract: " ^ message)
  in
  (match get_string_opt contract "schema_version" with
  | Some "0.1" -> ()
  | Some other ->
      fail ("unsupported .piai schema_version `" ^ other ^ "` (expected 0.1)")
  | None -> fail "missing schema_version in .piai contract");
  let module_object =
    match Json.get "module" contract with
    | Some module_object -> module_object
    | None -> fail "missing module object in .piai contract"
  in
  let module_name =
    match get_string_opt module_object "name" with
    | Some name -> name
    | None -> fail "missing module name in .piai contract"
  in
  let items =
    match get_list_opt contract "exposed_items" with
    | Some items -> List.concat_map (items_of_json ~module_name) items
    | None -> fail "missing exposed_items in .piai contract"
  in
  let items = synthesized_imports ~module_name items @ items in
  let expose_payload = string_list contract "expose_list" in
  let module_ =
    {
      Ast.name = Some module_name;
      attributes =
        (match expose_payload with
        | [] -> []
        | _ -> [ attribute ~name:"expose" ~payload:expose_payload ])
        @ list_attribute "cap" (string_list contract "module_cap_ceiling")
        @ list_attribute "effect" (string_list contract "module_effects")
        @ privileges_attribute_of_json contract "module_privileges";
      items;
      span = None;
    }
  in
  (module_name, module_)

let load_file path =
  let contents =
    try
      let channel = open_in_bin path in
      Fun.protect
        ~finally:(fun () -> close_in_noerr channel)
        (fun () ->
          let length = in_channel_length channel in
          really_input_string channel length)
    with Sys_error message -> fail message
  in
  let module_name, module_ = load ~contents in
  (module_name, contents, module_)
