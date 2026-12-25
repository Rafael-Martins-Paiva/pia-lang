let json_string value =
  let output = Buffer.create (String.length value + 8) in
  Buffer.add_char output '"';
  String.iter
    (fun char ->
      match char with
      | '"' -> Buffer.add_string output "\\\""
      | '\\' -> Buffer.add_string output "\\\\"
      | '\n' -> Buffer.add_string output "\\n"
      | '\r' -> Buffer.add_string output "\\r"
      | '\t' -> Buffer.add_string output "\\t"
      | '\b' -> Buffer.add_string output "\\b"
      | '\012' -> Buffer.add_string output "\\f"
      | char when Char.code char < 0x20 ->
          Buffer.add_string output (Printf.sprintf "\\u%04x" (Char.code char))
      | char -> Buffer.add_char output char)
    value;
  Buffer.add_char output '"';
  Buffer.contents output

let json_list render items =
  "[" ^ String.concat "," (List.map render items) ^ "]"

let json_object fields =
  "{"
  ^ String.concat ","
      (List.map (fun (name, value) -> json_string name ^ ":" ^ value) fields)
  ^ "}"

let json_string_list values = json_list json_string values
let sorted_strings values = List.sort_uniq String.compare values

let rec checked_type_name type_ =
  match Check_types.prune type_ with
  | Check_types.TUnit -> "unit"
  | Check_types.TBool -> "bool"
  | Check_types.TInt -> "int"
  | Check_types.TFloat -> "float"
  | Check_types.TStr -> "str"
  | Check_types.TBytes -> "bytes"
  | Check_types.TList item -> "list[" ^ checked_type_name item ^ "]"
  | Check_types.TTuple items ->
      "(" ^ String.concat ", " (List.map checked_type_name items) ^ ")"
  | Check_types.TOption item -> "option[" ^ checked_type_name item ^ "]"
  | Check_types.TResult (ok, error) ->
      "result[" ^ checked_type_name ok ^ ", " ^ checked_type_name error ^ "]"
  | Check_types.TNamed (name, args) ->
      if args = [] then name
      else
        name ^ "[" ^ String.concat ", " (List.map checked_type_name args) ^ "]"
  | Check_types.TFun (params, return) ->
      "("
      ^ String.concat ", " (List.map checked_type_name params)
      ^ ") -> " ^ checked_type_name return
  | Check_types.TFunNamed (params, return) ->
      let rendered_params =
        List.map
          (fun (name, type_, default) ->
            name ^ ": " ^ checked_type_name type_
            ^ if default <> None then " =?" else "")
          params
      in
      "("
      ^ String.concat ", " rendered_params
      ^ ") -> " ^ checked_type_name return
  | Check_types.TFunGeneric generic ->
      checked_type_name
        (Check_types.TFunNamed
           (generic.generic_named_params, generic.generic_return))
  | Check_types.TVar var -> if var.name = "_" then "unknown" else var.name
  | Check_types.TError -> "error"

(* Structured type encoding (schema 0.1): types cross the
   contract boundary as JSON objects, not rendered strings, so
   the loader never re-parses prose. checked_type_name above is
   retained only for the human-readable type_signature fields. *)
let rec ty_json type_ =
  match Check_types.prune type_ with
  | Check_types.TUnit -> json_object [ ("kind", json_string "unit") ]
  | Check_types.TBool -> json_object [ ("kind", json_string "bool") ]
  | Check_types.TInt -> json_object [ ("kind", json_string "int") ]
  | Check_types.TFloat -> json_object [ ("kind", json_string "float") ]
  | Check_types.TStr -> json_object [ ("kind", json_string "str") ]
  | Check_types.TBytes -> json_object [ ("kind", json_string "bytes") ]
  | Check_types.TError -> json_object [ ("kind", json_string "error") ]
  | Check_types.TVar var ->
      json_object
        [
          ("kind", json_string "var");
          ("name", json_string (if var.name = "_" then "unknown" else var.name));
        ]
  | Check_types.TList element ->
      json_object [ ("kind", json_string "list"); ("element", ty_json element) ]
  | Check_types.TOption element ->
      json_object
        [ ("kind", json_string "option"); ("element", ty_json element) ]
  | Check_types.TResult (ok, error) ->
      json_object
        [
          ("kind", json_string "result");
          ("ok", ty_json ok);
          ("error", ty_json error);
        ]
  | Check_types.TTuple items ->
      json_object
        [ ("kind", json_string "tuple"); ("items", json_list ty_json items) ]
  | Check_types.TNamed (name, args) ->
      json_object
        [
          ("kind", json_string "named");
          ("name", json_string name);
          ("args", json_list ty_json args);
        ]
  | Check_types.TFun (params, return_) ->
      json_object
        [
          ("kind", json_string "fun");
          ("params", json_list ty_json params);
          ("return", ty_json return_);
        ]
  | Check_types.TFunNamed (params, return_) ->
      json_object
        [
          ("kind", json_string "fun_named");
          ( "params",
            json_list
              (fun (name, type_, _) ->
                json_object
                  [ ("name", json_string name); ("type", ty_json type_) ])
              params );
          ("return", ty_json return_);
        ]
  | Check_types.TFunGeneric generic ->
      ty_json
        (Check_types.TFunNamed
           (generic.generic_named_params, generic.generic_return))

let rec ast_ty_json = function
  | Ast.Unit -> json_object [ ("kind", json_string "unit") ]
  | Ast.Bool -> json_object [ ("kind", json_string "bool") ]
  | Ast.Int -> json_object [ ("kind", json_string "int") ]
  | Ast.Float -> json_object [ ("kind", json_string "float") ]
  | Ast.Str -> json_object [ ("kind", json_string "str") ]
  | Ast.Bytes -> json_object [ ("kind", json_string "bytes") ]
  | Ast.Named name ->
      json_object
        [
          ("kind", json_string "named");
          ("name", json_string name);
          ("args", json_list (fun value -> value) []);
        ]
  | Ast.Apply (name, args) ->
      json_object
        [
          ("kind", json_string "named");
          ("name", json_string name);
          ("args", json_list ast_ty_json args);
        ]
  | Ast.ListOf element ->
      json_object
        [ ("kind", json_string "list"); ("element", ast_ty_json element) ]
  | Ast.OptionOf element ->
      json_object
        [ ("kind", json_string "option"); ("element", ast_ty_json element) ]
  | Ast.ResultOf (ok, error) ->
      json_object
        [
          ("kind", json_string "result");
          ("ok", ast_ty_json ok);
          ("error", ast_ty_json error);
        ]
  | Ast.TupleOf items ->
      json_object
        [
          ("kind", json_string "tuple"); ("items", json_list ast_ty_json items);
        ]
  | Ast.FunctionOf (params, return_) ->
      json_object
        [
          ("kind", json_string "fun");
          ("params", json_list ast_ty_json params);
          ("return", ast_ty_json return_);
        ]
  | Ast.TypeProjection (base, associated, args) ->
      json_object
        [
          ("kind", json_string "named");
          ("name", json_string (base ^ "::" ^ associated));
          ("args", json_list ast_ty_json args);
        ]

let trust_clause_json clause =
  match clause with
  | Check_attributes.TSigned key ->
      json_object [ ("kind", json_string "signed"); ("key", json_string key) ]
  | Check_attributes.THash hash ->
      json_object [ ("kind", json_string "hash"); ("hash", json_string hash) ]
  | Check_attributes.TRequireSigned key ->
      json_object
        [
          ("kind", json_string "require_signed");
          ("key", match key with None -> "null" | Some key -> json_string key);
        ]
  | Check_attributes.TRejectIfUnsigned ->
      json_object [ ("kind", json_string "reject_if_unsigned") ]
  | Check_attributes.TRoot key ->
      json_object [ ("kind", json_string "root"); ("key", json_string key) ]
  | Check_attributes.TAllow pattern ->
      json_object
        [ ("kind", json_string "allow"); ("pattern", json_string pattern) ]

let trust_clause_name = Check_attributes.trust_clause_name

let privilege_param_value_json = function
  | Check_attributes.PInt value ->
      json_object
        [ ("kind", json_string "int"); ("value", string_of_int value) ]
  | Check_attributes.PIntList values ->
      json_object
        [
          ("kind", json_string "int_list");
          ("value", json_list string_of_int values);
        ]
  | Check_attributes.PStrList values ->
      json_object
        [
          ("kind", json_string "str_list");
          ("value", json_list json_string values);
        ]

let privilege_json privilege =
  json_object
    [
      ("name", json_string privilege.Check_attributes.priv_name);
      ( "params",
        json_list
          (fun (param_name, value) ->
            json_object
              [
                ("name", json_string param_name);
                ("value", privilege_param_value_json value);
              ])
          privilege.Check_attributes.priv_params );
    ]

let privileges_json privileges =
  json_list privilege_json (Check_attributes.sort_privileges privileges)

let inferred name inferred_requirements =
  match Hashtbl.find_opt inferred_requirements name with
  | Some requirements -> requirements
  | None -> Security_checks.empty

let data_labels attributes =
  match Check_attributes.attribute "data" attributes with
  | None -> [ "public" ]
  | Some attribute ->
      if attribute.payload = [] then [ "public" ] else attribute.payload

let exposed checked_module name =
  checked_module.Checker.checked_exposed_all
  || List.mem name checked_module.checked_exposed_names

let rec type_dependencies type_ =
  match Check_types.prune type_ with
  | Check_types.TNamed (name, args) ->
      name :: List.concat_map type_dependencies args
  | Check_types.TList item | Check_types.TOption item -> type_dependencies item
  | Check_types.TResult (ok, error) ->
      type_dependencies ok @ type_dependencies error
  | Check_types.TTuple items -> List.concat_map type_dependencies items
  | Check_types.TFun (params, return) ->
      List.concat_map type_dependencies params @ type_dependencies return
  | Check_types.TFunNamed (params, return) ->
      List.concat_map type_dependencies
        (List.map (fun (_, type_, _) -> type_) params)
      @ type_dependencies return
  | _ -> []

(* Default expressions travel in the contract as a small JSON tree over
   the expression subset that has a faithful reconstruction (literals,
   variables, constructors, calls, operators, field/index, conditional,
   f-strings). Anything outside the subset encodes as null and the
   loader falls back to a synthesized primitive default. *)
let rec expression_json_opt expression =
  let obj kind fields =
    Some (json_object (("kind", json_string kind) :: fields))
  in
  match expression with
  | Ast.Literal (Ast.IntLiteral raw) -> obj "int" [ ("value", json_string raw) ]
  | Ast.Literal (Ast.FloatLiteral raw) ->
      obj "float" [ ("value", json_string raw) ]
  | Ast.Literal (Ast.CharLiteral codepoint) ->
      obj "char" [ ("value", json_string (string_of_int codepoint)) ]
  | Ast.Literal (Ast.BoolLiteral value) ->
      obj "bool" [ ("value", if value then "true" else "false") ]
  | Ast.Literal (Ast.StringLiteral value) ->
      obj "str" [ ("value", json_string value) ]
  | Ast.Literal (Ast.BytesLiteral value) ->
      obj "bytes" [ ("value", json_string value) ]
  | Ast.Literal Ast.UnitLiteral -> obj "unit" []
  | Ast.Variable name -> obj "var" [ ("name", json_string name) ]
  | Ast.Constructor name -> obj "ctor" [ ("name", json_string name) ]
  | Ast.ConstructorValue name -> obj "ctor_value" [ ("name", json_string name) ]
  | Ast.List items ->
      let encoded = List.map expression_json_opt items in
      if List.for_all Option.is_some encoded then
        obj "list"
          [
            ( "items",
              json_list (fun value -> value) (List.map Option.get encoded) );
          ]
      else None
  | Ast.Tuple items ->
      let encoded = List.map expression_json_opt items in
      if List.for_all Option.is_some encoded then
        obj "tuple"
          [
            ( "items",
              json_list (fun value -> value) (List.map Option.get encoded) );
          ]
      else None
  | Ast.Call (callee, arguments) -> (
      match expression_json_opt callee with
      | None -> None
      | Some callee_json ->
          let encoded =
            List.map
              (fun (argument : Ast.argument) ->
                Option.map
                  (fun value ->
                    json_object
                      [
                        ( "name",
                          match argument.Ast.name with
                          | Some name -> json_string name
                          | None -> "null" );
                        ("value", value);
                      ])
                  (expression_json_opt argument.value))
              arguments
          in
          if List.for_all Option.is_some encoded then
            obj "call"
              [
                ("callee", callee_json);
                ( "args",
                  json_list (fun value -> value) (List.map Option.get encoded)
                );
              ]
          else None)
  | Ast.Binary (operator, left, right) -> (
      let name =
        match operator with
        | Ast.Add -> "add"
        | Ast.Subtract -> "subtract"
        | Ast.Multiply -> "multiply"
        | Ast.Divide -> "divide"
        | Ast.Modulo -> "modulo"
        | Ast.Equal -> "equal"
        | Ast.NotEqual -> "not_equal"
        | Ast.Less -> "less"
        | Ast.LessEqual -> "less_equal"
        | Ast.Greater -> "greater"
        | Ast.GreaterEqual -> "greater_equal"
        | Ast.And -> "and"
        | Ast.Or -> "or"
        | Ast.In -> "in"
        | Ast.BitAnd -> "bitand"
        | Ast.BitOr -> "bitor"
        | Ast.BitXor -> "bitxor"
        | Ast.Shl -> "shl"
        | Ast.Shr -> "shr"
      in
      match (expression_json_opt left, expression_json_opt right) with
      | Some left_json, Some right_json ->
          obj "binary"
            [
              ("op", json_string name);
              ("left", left_json);
              ("right", right_json);
            ]
      | _ -> None)
  | Ast.Unary (operator, value) -> (
      match expression_json_opt value with
      | None -> None
      | Some value_json ->
          obj "unary"
            [
              ( "op",
                json_string
                  (match operator with
                  | Ast.Negate -> "negate"
                  | Ast.Not -> "not"
                  | Ast.BitNot -> "bitnot") );
              ("value", value_json);
            ])
  | Ast.Field (record, name) -> (
      match expression_json_opt record with
      | None -> None
      | Some record_json ->
          obj "field" [ ("record", record_json); ("name", json_string name) ])
  | Ast.Index (collection, index) -> (
      match (expression_json_opt collection, expression_json_opt index) with
      | Some collection_json, Some index_json ->
          obj "index" [ ("collection", collection_json); ("index", index_json) ]
      | _ -> None)
  (* `?` in a default value is not serializable into the contract;
     the loader falls back to a synthesized primitive default. *)
  | Ast.Propagate _ -> None
  | Ast.Conditional (condition, then_value, else_value) -> (
      match
        ( expression_json_opt condition,
          expression_json_opt then_value,
          expression_json_opt else_value )
      with
      | Some condition_json, Some then_json, Some else_json ->
          obj "conditional"
            [
              ("condition", condition_json);
              ("then_value", then_json);
              ("else_value", else_json);
            ]
      | _ -> None)
  | Ast.FString parts ->
      let encoded =
        List.map
          (fun part ->
            match part with
            | Ast.FLiteral value ->
                Some
                  (json_object
                     [
                       ("kind", json_string "lit"); ("value", json_string value);
                     ])
            | Ast.FExpression expression ->
                Option.map
                  (fun value ->
                    json_object
                      [ ("kind", json_string "expr"); ("value", value) ])
                  (expression_json_opt expression))
          parts
      in
      if List.for_all Option.is_some encoded then
        obj "fstring"
          [
            ( "parts",
              json_list (fun value -> value) (List.map Option.get encoded) );
          ]
      else None
  | Ast.CallIndirect _ | Ast.Closure _ | Ast.Match _ | Ast.Raise _ | Ast.Try _
  | Ast.TryFinally _ | Ast.MapLiteral _ | Ast.SetLiteral _ | Ast.ArrayLiteral _
    ->
      None

let default_json default =
  match default with
  | None -> "null"
  | Some expression -> (
      match expression_json_opt expression with
      | Some encoded -> encoded
      | None -> "null")

let param_json param =
  json_object
    [
      ("name", json_string param.Check_registry.param_name);
      ("type", ty_json param.param_type);
      ( "has_default",
        if Option.is_some param.param_default then "true" else "false" );
      ("default", default_json param.param_default);
    ]

let rendered_constraint info type_param constraint_name =
  let type_args =
    match
      List.find_opt
        (fun (param, name, _) -> param = type_param && name = constraint_name)
        info.Check_registry.func_type_constraint_args
    with
    | Some (_, _, type_args) -> type_args
    | None -> []
  in
  constraint_name ^ Check_traits.rendered_type_args type_args

let rendered_type_constraint type_info type_param constraint_name =
  let type_args =
    match
      List.find_opt
        (fun (param, name, _) -> param = type_param && name = constraint_name)
        type_info.Check_patterns.type_param_constraint_args
    with
    | Some (_, _, type_args) -> type_args
    | None -> []
  in
  constraint_name ^ Check_traits.rendered_type_args type_args

let function_json_of_info (checked_module : Checker.checked_module)
    (info : Check_registry.function_info) inferred_requirements =
  let inferred_requirements =
    inferred info.func_qualified_name inferred_requirements
  in
  let required_cap =
    match info.func_caps with
    | Some caps -> caps
    | None -> inferred_requirements.caps
  in
  let effects =
    match info.func_effects with
    | Some effects -> effects
    | None -> inferred_requirements.effects
  in
  let required_privileges =
    match info.func_privileges with
    | Some privileges -> privileges
    | None -> inferred_requirements.privs
  in
  let module_privilege_ceiling =
    match checked_module.checked_module_privileges with
    | Some privileges -> privileges
    | None -> []
  in
  let module_cap_ceiling =
    match checked_module.checked_module_caps with
    | Some caps -> caps
    | None -> []
  in
  let module_effect_ceiling =
    match checked_module.checked_module_effects with
    | Some effects -> effects
    | None -> []
  in
  let trust = checked_module.checked_module_trust @ info.func_trust in
  let param_types =
    List.map (fun param -> param.Check_registry.param_type) info.func_params
  in
  let type_signature =
    checked_type_name (Check_types.TFun (param_types, info.func_return))
  in
  json_object
    [
      ("kind", json_string "function");
      ("name", json_string info.func_short_name);
      ( "extern",
        match info.Check_registry.func_extern with
        | Some symbol -> json_string symbol
        | None -> "null" );
      ("type_signature", json_string type_signature);
      ("return_type", ty_json info.func_return);
      ("type_params", json_string_list info.func_type_params);
      ( "lifetime_params",
        json_string_list info.Check_registry.func_lifetime_params );
      ( "lifetime_bounds",
        json_list
          (fun (source, target) ->
            json_object
              [ ("from", json_string source); ("to", json_string target) ])
          info.Check_registry.func_lifetime_bounds );
      ( "type_param_constraints",
        json_list
          (fun (name, constraints) ->
            json_object
              [
                ("name", json_string name);
                ( "constraints",
                  json_string_list
                    (List.map (rendered_constraint info name) constraints) );
              ])
          info.func_type_constraints );
      ("params", json_list param_json info.func_params);
      ("required_cap", json_string_list (sorted_strings required_cap));
      ("caller_required_cap", json_string_list (sorted_strings required_cap));
      ( "module_cap_ceiling",
        json_string_list (sorted_strings module_cap_ceiling) );
      ("effects", json_string_list (sorted_strings effects));
      ("caller_required_effect", json_string_list (sorted_strings effects));
      ( "effect_module_ceiling",
        json_string_list (sorted_strings module_effect_ceiling) );
      ("privileges", privileges_json required_privileges);
      ("caller_required_privileges", privileges_json required_privileges);
      ("module_privilege_ceiling", privileges_json module_privilege_ceiling);
      ("trust", json_list trust_clause_json trust);
      ("trust_inherited", "true");
      ( "data",
        json_object
          [
            ( "output",
              json_string_list
                (if info.func_secret_return then [ "secret" ] else [ "public" ])
            );
            ("input", json_string_list [ "public" ]);
          ] );
      ("origin", json_string checked_module.checked_module_path);
      ( "hash",
        json_string
          ("sha256:" ^ Sha256.sha256_hex checked_module.checked_module_source)
      );
    ]

let function_json (checked_module : Checker.checked_module)
    (checked_function : Checker.checked_function) inferred_requirements =
  function_json_of_info checked_module
    checked_function.Checker.checked_function_info inferred_requirements

let type_json (checked_module : Checker.checked_module) type_info =
  let name = type_info.Check_patterns.type_short_name in
  let opaque =
    List.exists
      (fun (attribute : Ast.attribute) -> attribute.name = "opaque")
      type_info.type_attributes
  in
  let kind, fields, constructors =
    match type_info.kind with
    | Check_patterns.RecordType _ when opaque -> ("opaque", [], [])
    | Check_patterns.RecordType record_fields ->
        let fields =
          List.map
            (fun field ->
              json_object
                [
                  ("name", json_string field.Check_patterns.field_name);
                  ("type", ty_json field.field_type);
                  ("exposed", "true");
                  ( "has_default",
                    if Option.is_some field.field_default then "true"
                    else "false" );
                  ("default", default_json field.field_default);
                ])
            record_fields
        in
        let params =
          List.map
            (fun field ->
              json_object
                [
                  ("name", json_string field.Check_patterns.field_name);
                  ("type", ty_json field.field_type);
                  ( "has_default",
                    if Option.is_some field.field_default then "true"
                    else "false" );
                  ("default", default_json field.field_default);
                ])
            record_fields
        in
        let constructor =
          json_object
            [
              ("name", json_string name);
              ("params", json_list (fun value -> value) params);
              ("exposed", "true");
            ]
        in
        ("record", fields, [ constructor ])
    | Check_patterns.EnumType enum_cases ->
        let constructors =
          List.map
            (fun case ->
              let payload_names =
                if case.Check_patterns.enum_payload_names = [] then
                  List.mapi
                    (fun index _ -> "arg" ^ string_of_int index)
                    case.enum_payload
                else case.enum_payload_names
              in
              let params =
                List.map2
                  (fun name type_ ->
                    json_object
                      [ ("name", json_string name); ("type", ty_json type_) ])
                  payload_names case.enum_payload
              in
              json_object
                [
                  ("name", json_string case.enum_case_name);
                  ("params", json_list (fun value -> value) params);
                  ("exposed", "true");
                ])
            enum_cases
        in
        ("enum", [], constructors)
  in
  json_object
    [
      ("kind", json_string kind);
      ("name", json_string name);
      ( "type_signature",
        json_string
          (if type_info.type_params = [] then name
           else name ^ "[" ^ String.concat ", " type_info.type_params ^ "]") );
      ("type_params", json_string_list type_info.type_params);
      ( "type_param_constraints",
        json_list
          (fun (name, constraints) ->
            json_object
              [
                ("name", json_string name);
                ( "constraints",
                  json_string_list
                    (List.map
                       (rendered_type_constraint type_info name)
                       constraints) );
              ])
          type_info.Check_patterns.type_param_constraints );
      ( "linear",
        if
          List.exists
            (fun (attribute : Ast.attribute) -> attribute.Ast.name = "linear")
            type_info.Check_patterns.type_attributes
        then "true"
        else "false" );
      ( "derive",
        json_string_list
          (match
             Check_attributes.attribute "derive"
               type_info.Check_patterns.type_attributes
           with
          | Some attribute -> attribute.payload
          | None -> []) );
      ("fields", json_list (fun value -> value) fields);
      ("constructors", json_list (fun value -> value) constructors);
      ("origin", json_string checked_module.checked_module_path);
      ( "hash",
        json_string
          ("sha256:" ^ Sha256.sha256_hex checked_module.checked_module_source)
      );
    ]

(* Default-body statements encode over the same reconstructible subset
   as default expressions; anything outside it encodes the whole body
   as null and the loader falls back to no default. *)
let rec statement_json_opt statement =
  let obj kind fields =
    Some (json_object (("kind", json_string kind) :: fields))
  in
  let expr_field key expression =
    Option.map (fun value -> (key, value)) (expression_json_opt expression)
  in
  match statement with
  | Ast.Expr expression -> (
      match expr_field "value" expression with
      | Some field -> obj "expr" [ field ]
      | None -> None)
  | Ast.Let let_decl -> (
      match expr_field "value" let_decl.let_value with
      | None -> None
      | Some value_field ->
          obj "let"
            [
              ("name", json_string let_decl.let_name);
              ( "type",
                match let_decl.let_type with
                | Some type_expr -> ast_ty_json type_expr
                | None -> "null" );
              value_field;
              ("mutable", if let_decl.let_mutable then "true" else "false");
              ("recursive", if let_decl.let_recursive then "true" else "false");
            ])
  | Ast.Assign (name, value, _) -> (
      match expr_field "value" value with
      | Some value_field ->
          obj "assign" [ ("name", json_string name); value_field ]
      | None -> None)
  | Ast.FieldAssign (name, field, value, _) -> (
      match expr_field "value" value with
      | Some value_field ->
          obj "field_assign"
            [
              ("name", json_string name);
              ("field", json_string field);
              value_field;
            ]
      | None -> None)
  | Ast.NestedFieldAssign (name, path, value, _) -> (
      match expr_field "value" value with
      | Some value_field ->
          obj "nested_field_assign"
            [
              ("name", json_string name);
              ("path", json_string_list path);
              value_field;
            ]
      | None -> None)
  | Ast.IndexAssign (name, index, value, _) -> (
      match (expr_field "index" index, expr_field "value" value) with
      | Some index_field, Some value_field ->
          obj "index_assign"
            [ ("name", json_string name); index_field; value_field ]
      | _ -> None)
  | Ast.Return (value, _) -> (
      match value with
      | None -> obj "return" [ ("value", "null") ]
      | Some expression -> (
          match expr_field "value" expression with
          | Some value_field -> obj "return" [ value_field ]
          | None -> None))
  | Ast.If if_stmt -> (
      let elifs =
        List.map
          (fun (condition, body) ->
            match (expr_field "condition" condition, block_json_opt body) with
            | Some condition_field, Some body_json ->
                Some (json_object [ condition_field; ("then_body", body_json) ])
            | _ -> None)
          if_stmt.elifs
      in
      let else_json =
        match if_stmt.else_body with
        | None -> Some "null"
        | Some body -> block_json_opt body
      in
      match
        ( expr_field "condition" if_stmt.condition,
          block_json_opt if_stmt.then_body,
          else_json )
      with
      | Some condition_field, Some then_json, Some else_json
        when List.for_all Option.is_some elifs ->
          obj "if"
            [
              condition_field;
              ("then_body", then_json);
              ( "elifs",
                json_list (fun value -> value) (List.map Option.get elifs) );
              ("else_body", else_json);
            ]
      | _ -> None)
  | Ast.While (condition, body, _) -> (
      match (expr_field "condition" condition, block_json_opt body) with
      | Some condition_field, Some body_json ->
          obj "while" [ condition_field; ("body", body_json) ]
      | _ -> None)
  | Ast.For (name, collection, body, _) -> (
      match (expr_field "collection" collection, block_json_opt body) with
      | Some collection_field, Some body_json ->
          obj "for"
            [
              ("name", json_string name); collection_field; ("body", body_json);
            ]
      | _ -> None)
  | Ast.With (capabilities, body, _) -> (
      match block_json_opt body with
      | None -> None
      | Some body_json ->
          obj "with"
            [
              ( "capabilities",
                json_list
                  (fun (name, type_expr) ->
                    json_object
                      [
                        ("name", json_string name);
                        ("type", json_string (Check_types.render_type type_expr));
                      ])
                  capabilities );
              ("body", body_json);
            ])
  | Ast.Borrow _ | Ast.SpawnScope _ | Ast.Select _ -> None
  | Ast.Break -> obj "break" []
  | Ast.Continue -> obj "continue" []
  | Ast.Errdefer body -> (
      match block_json_opt body with
      | None -> None
      | Some body_json -> obj "errdefer" [ ("body", body_json) ])

and block_json_opt statements =
  let encoded = List.map statement_json_opt statements in
  if List.for_all Option.is_some encoded then
    Some (json_list (fun value -> value) (List.map Option.get encoded))
  else None

let trait_method_json checked_module
    (trait_method : Check_registry.trait_method_info) =
  let params =
    List.map
      (fun (name, type_) ->
        {
          Check_registry.param_name = name;
          param_type = type_;
          param_default = None;
        })
      trait_method.trait_method_params
  in
  let type_signature =
    Check_types.TFun
      ( List.map snd trait_method.trait_method_params,
        trait_method.trait_method_return )
  in
  json_object
    [
      ("name", json_string trait_method.trait_method_name);
      ( "type_params",
        json_string_list
          (List.filter
             (fun name -> not (String.starts_with ~prefix:"'" name))
             trait_method.trait_method_type_params) );
      ( "lifetime_params",
        json_string_list trait_method.trait_method_lifetime_params );
      ( "lifetime_bounds",
        json_list
          (fun (source, target) ->
            json_object
              [ ("from", json_string source); ("to", json_string target) ])
          trait_method.trait_method_lifetime_bounds );
      ( "type_param_constraints",
        json_list
          (fun (name, constraints) ->
            json_object
              [
                ("name", json_string name);
                ( "constraints",
                  json_string_list
                    (List.map
                       (fun constraint_name ->
                         let arg_tys =
                           match
                             List.find_opt
                               (fun (param, cname, _) ->
                                 param = name && cname = constraint_name)
                               trait_method.trait_method_type_constraint_args
                           with
                           | Some (_, _, tys) -> tys
                           | None -> []
                         in
                         constraint_name
                         ^ Check_traits.rendered_type_args arg_tys)
                       constraints) );
              ])
          trait_method.trait_method_type_constraints );
      ("type_signature", json_string (checked_type_name type_signature));
      ("params", json_list param_json params);
      ("return_type", ty_json trait_method.trait_method_return);
      ( "has_default_body",
        if Option.is_some trait_method.trait_method_default then "true"
        else "false" );
      ( "default_body",
        match trait_method.trait_method_default with
        | None -> "null"
        | Some body -> (
            match block_json_opt body with
            | Some encoded -> encoded
            | None -> "null") );
      ("origin", json_string checked_module.Checker.checked_module_path);
    ]

(* Implementation entries in the registry are per-method; the contract
   groups them by (target type key, rendered trait type arguments) into
   one implementation object per impl block. *)
let impl_groups_json registry trait_key =
  let entries =
    match Hashtbl.find_opt registry.Check_registry.trait_impls trait_key with
    | Some entries -> entries
    | None -> []
  in
  let groups : (string * string, Check_registry.trait_impl_info list) Hashtbl.t
      =
    Hashtbl.create 8
  in
  List.iter
    (fun impl ->
      let key =
        ( impl.Check_registry.impl_type_key,
          Check_traits.rendered_type_args impl.impl_trait_type_args )
      in
      let current =
        match Hashtbl.find_opt groups key with
        | Some group -> group
        | None -> []
      in
      Hashtbl.replace groups key (impl :: current))
    entries;
  Hashtbl.fold
    (fun (type_key, _) group accumulated ->
      let first = List.hd group in
      let impl =
        json_object
          [
            ("target", json_string type_key);
            ( "type_params",
              json_string_list first.Check_registry.impl_type_params );
            ( "lifetime_params",
              json_string_list
                (List.filter
                   (fun name -> String.starts_with ~prefix:"'" name)
                   first.Check_registry.impl_type_params) );
            ( "lifetime_bounds",
              json_list
                (fun (source, target) ->
                  json_object
                    [ ("from", json_string source); ("to", json_string target) ])
                first.Check_registry.impl_lifetime_bounds );
            ( "type_param_constraints",
              json_list
                (fun (param, constraints) ->
                  json_object
                    [
                      ("name", json_string param);
                      ( "constraints",
                        json_string_list
                          (List.map
                             (fun cname ->
                               let arg_tys =
                                 match
                                   List.find_opt
                                     (fun (p, n, _) -> p = param && n = cname)
                                     first.Check_registry.impl_constraints
                                 with
                                 | Some (_, _, tys) -> tys
                                 | None -> []
                               in
                               cname ^ Check_traits.rendered_type_args arg_tys)
                             constraints) );
                    ])
                (List.fold_left
                   (fun accumulated (param, cname, _) ->
                     match List.assoc_opt param accumulated with
                     | Some existing ->
                         List.remove_assoc param accumulated
                         @ [ (param, existing @ [ cname ]) ]
                     | None -> accumulated @ [ (param, [ cname ]) ])
                   [] first.Check_registry.impl_constraints) );
            ( "trait_type_args",
              json_list ty_json first.Check_registry.impl_trait_type_args );
            ( "associated_types",
              json_list
                (fun (name, assoc_params, type_) ->
                  json_object
                    [
                      ("name", json_string name);
                      ("params", json_string_list assoc_params);
                      ("type", ty_json type_);
                    ])
                first.Check_registry.impl_associated_types );
            ( "methods",
              json_string_list
                (sorted_strings
                   (List.map
                      (fun entry -> entry.Check_registry.impl_method_name)
                      group)) );
          ]
      in
      impl :: accumulated)
    groups []
  |> List.sort String.compare

let exception_json (checked_module : Checker.checked_module) registry
    qualified_name payload =
  let short_name = Check_pattern_util.constructor_short qualified_name in
  let names =
    match
      Hashtbl.find_opt registry.Check_registry.exception_payload_names
        qualified_name
    with
    | Some names -> names
    | None -> []
  in
  let payload_names =
    if names = [] then
      List.mapi (fun index _ -> "arg" ^ string_of_int index) payload
    else names
  in
  let type_params =
    match
      Hashtbl.find_opt registry.Check_registry.exception_type_params
        qualified_name
    with
    | Some params -> params
    | None -> []
  in
  let params =
    List.map2
      (fun name type_ ->
        json_object [ ("name", json_string name); ("type", ty_json type_) ])
      payload_names payload
  in
  json_object
    [
      ("kind", json_string "exception");
      ("name", json_string short_name);
      ( "type_signature",
        json_string
          (if type_params = [] then short_name
           else short_name ^ "[" ^ String.concat ", " type_params ^ "]") );
      ("type_params", json_string_list type_params);
      ("payload_names", json_string_list payload_names);
      ("params", json_list (fun value -> value) params);
      ("origin", json_string checked_module.Checker.checked_module_path);
      ( "hash",
        json_string
          ("sha256:"
          ^ Sha256.sha256_hex checked_module.Checker.checked_module_source) );
    ]

let trait_json (checked_module : Checker.checked_module) registry trait_key
    (trait : Check_registry.trait_info) =
  let impls = impl_groups_json registry trait_key in
  json_object
    [
      ("kind", json_string "trait");
      ("name", json_string trait.trait_short_name);
      ( "type_signature",
        json_string
          (if trait.trait_type_params = [] then trait.trait_short_name
           else
             trait.trait_short_name ^ "["
             ^ String.concat ", " trait.trait_type_params
             ^ "]") );
      ("type_params", json_string_list trait.trait_type_params);
      ( "supertraits",
        json_list
          (fun (super_key, super_args) ->
            json_object
              [
                ("name", json_string super_key);
                ("type_args", json_list ty_json super_args);
              ])
          trait.trait_supertraits );
      ( "associated_types",
        json_list
          (fun name ->
            json_object
              [
                ("name", json_string name);
                ( "params",
                  json_string_list
                    (match
                       List.assoc_opt name
                         trait.Check_registry.trait_associated_type_params
                     with
                    | Some params -> params
                    | None -> []) );
                ( "default",
                  match
                    List.assoc_opt name
                      trait.Check_registry.trait_associated_defaults
                  with
                  | Some default_type -> ty_json default_type
                  | None -> "null" );
              ])
          trait.trait_associated_types );
      ( "methods",
        json_list (trait_method_json checked_module) trait.trait_methods );
      ("implementations", json_list (fun value -> value) impls);
      ("origin", json_string checked_module.Checker.checked_module_path);
      ( "hash",
        json_string
          ("sha256:"
          ^ Sha256.sha256_hex checked_module.Checker.checked_module_source) );
    ]

let value_json_of_info (checked_module : Checker.checked_module)
    (info : Check_registry.value_info) =
  json_object
    [
      ("kind", json_string "value");
      ("name", json_string info.value_short_name);
      ("type_signature", json_string (checked_type_name info.value_type));
      ("type", ty_json info.value_type);
      ( "data",
        json_string_list
          (if info.value_secret then [ "secret" ] else [ "public" ]) );
      ("origin", json_string checked_module.checked_module_path);
      ( "hash",
        json_string
          ("sha256:" ^ Sha256.sha256_hex checked_module.checked_module_source)
      );
    ]

let value_json (checked_module : Checker.checked_module) value =
  value_json_of_info checked_module value.Checker.checked_value_info

let hex_encode bytes =
  let output = Buffer.create (String.length bytes * 2) in
  String.iter
    (fun byte ->
      Buffer.add_string output (Printf.sprintf "%02x" (Char.code byte)))
    bytes;
  Buffer.contents output

let generate ?sign_seed ~registry ~checked_modules
    (checked_module : Checker.checked_module) =
  let render signature_json =
    let inferred_requirements =
      Security_checks.check ~registry checked_modules
    in
    let module_name = checked_module.Checker.checked_module_name in
    let source_hash =
      "sha256:" ^ Sha256.sha256_hex checked_module.checked_module_source
    in
    (* Facade re-exports owned by this module: (exposed short name,
       origin-qualified name) for every registry re-export whose
       facade key lives under this module and whose short name is
       exposed here. Rendered below from the origin declarations. *)
    let facade_prefix = Check_registry.module_key module_name ^ "::" in
    let reexport_entries =
      Hashtbl.fold
        (fun facade_key origin_key accumulated ->
          if String.starts_with ~prefix:facade_prefix facade_key then
            let short =
              String.sub facade_key
                (String.length facade_prefix)
                (String.length facade_key - String.length facade_prefix)
            in
            if exposed checked_module short then
              (short, origin_key) :: accumulated
            else accumulated
          else accumulated)
        registry.Check_registry.reexports []
    in
    let reexported_function_infos =
      List.filter_map
        (fun (_short, origin_key) ->
          Hashtbl.find_opt registry.Check_registry.functions
            (Check_registry.canonical registry origin_key))
        reexport_entries
    in
    let functions =
      checked_module.checked_functions
      |> List.filter (fun checked_function ->
             checked_function.Checker.checked_function_info.func_exposed)
      |> List.map (fun checked_function ->
             function_json_of_info checked_module
               checked_function.Checker.checked_function_info
               inferred_requirements)
    in
    let functions =
      (* Extern declarations have no checked body; render them from
         the registry so exposed externs cross contract boundaries. *)
      let externs =
        Hashtbl.fold
          (fun _ info accumulated ->
            if
              info.Check_registry.func_module = module_name
              && info.Check_registry.func_extern <> None
              && info.Check_registry.func_exposed
            then info :: accumulated
            else accumulated)
          registry.Check_registry.functions []
        |> List.sort (fun left right ->
               compare left.Check_registry.func_qualified_name
                 right.Check_registry.func_qualified_name)
        |> List.map (fun info ->
               function_json_of_info checked_module info inferred_requirements)
      in
      functions @ externs
      @ List.filter_map
          (fun (short, origin_key) ->
            match
              Hashtbl.find_opt registry.Check_registry.functions
                (Check_registry.canonical registry origin_key)
            with
            | None -> None
            | Some info ->
                Some
                  (function_json_of_info checked_module
                     { info with func_short_name = short }
                     inferred_requirements))
          reexport_entries
    in
    let values =
      checked_module.checked_values
      |> List.filter (fun checked_value ->
             exposed checked_module
               checked_value.Checker.checked_value_info.value_short_name)
      |> List.map (value_json checked_module)
    in
    let traits =
      let module_prefix = module_name ^ "::" in
      Hashtbl.fold
        (fun trait_key trait accumulated ->
          if
            (trait_key = trait.Check_registry.trait_short_name
            || String.starts_with ~prefix:module_prefix trait_key)
            && exposed checked_module trait.trait_short_name
          then trait_json checked_module registry trait_key trait :: accumulated
          else accumulated)
        registry.Check_registry.traits []
      |> List.sort (fun left right -> compare left right)
    in
    let types =
      Hashtbl.fold
        (fun _ type_info accumulated ->
          if
            type_info.Check_patterns.type_module = module_name
            && exposed checked_module type_info.type_short_name
          then type_json checked_module type_info :: accumulated
          else accumulated)
        registry.Check_registry.types []
      |> List.sort (fun left right -> compare left right)
    in
    let exceptions =
      let module_prefix = module_name ^ "::" in
      Hashtbl.fold
        (fun qualified_name payload accumulated ->
          let short_name =
            Check_pattern_util.constructor_short qualified_name
          in
          if
            String.starts_with ~prefix:module_prefix qualified_name
            && exposed checked_module short_name
          then
            exception_json checked_module registry qualified_name payload
            :: accumulated
          else accumulated)
        registry.Check_registry.exception_payloads []
      |> List.sort (fun left right -> compare left right)
    in
    let trust = checked_module.checked_module_trust in
    let exposed_items =
      functions @ values @ types @ traits @ exceptions
      @ List.filter_map
          (fun (short, origin_key) ->
            match
              Hashtbl.find_opt registry.Check_registry.values
                (Check_registry.canonical registry origin_key)
            with
            | None -> None
            | Some info ->
                Some
                  (value_json_of_info checked_module
                     { info with value_short_name = short }))
          reexport_entries
      @ List.filter_map
          (fun (short, origin_key) ->
            match
              Hashtbl.find_opt registry.Check_registry.types
                (Check_registry.canonical registry origin_key)
            with
            | None -> None
            | Some info ->
                Some
                  (type_json checked_module
                     { info with type_short_name = short }))
          reexport_entries
      @ List.filter_map
          (fun (short, origin_key) ->
            let canonical_key = Check_registry.canonical registry origin_key in
            match
              Hashtbl.find_opt registry.Check_registry.traits canonical_key
            with
            | None -> None
            | Some info ->
                Some
                  (trait_json checked_module registry canonical_key
                     { info with trait_short_name = short }))
          reexport_entries
      @ List.filter_map
          (fun (_short, origin_key) ->
            let canonical_key = Check_registry.canonical registry origin_key in
            match
              Hashtbl.find_opt registry.Check_registry.exception_payloads
                canonical_key
            with
            | None -> None
            | Some payload ->
                Some
                  (exception_json checked_module registry canonical_key payload))
          reexport_entries
    in
    let exposed_items =
      List.sort (fun left right -> compare left right) exposed_items
    in
    json_object
      [
        ("schema_version", json_string "0.1");
        ( "module",
          json_object
            [
              ("name", json_string module_name);
              ("version", json_string "0.1.0");
              ("origin", json_string checked_module.checked_module_path);
              ("package", "null");
              ("hash", json_string source_hash);
              ("provenance_signature", signature_json);
              ( "trust_root",
                match
                  List.find_opt
                    (fun clause ->
                      match clause with
                      | Check_attributes.TRoot _ -> true
                      | _ -> false)
                    trust
                with
                | Some (Check_attributes.TRoot key) -> json_string key
                | _ -> "null" );
              ( "allowlist",
                json_string_list
                  (List.filter_map
                     (fun clause ->
                       match clause with
                       | Check_attributes.TAllow pattern -> Some pattern
                       | _ -> None)
                     trust) );
              ( "policy",
                json_object
                  [
                    ( "no_expose_all",
                      if
                        List.mem "no_expose_all"
                          checked_module.checked_module_policy
                      then "true"
                      else "false" );
                    ( "no_expose_all_in_release",
                      if
                        List.mem "no_expose_all_in_release"
                          checked_module.checked_module_policy
                      then "true"
                      else "false" );
                    ( "require_trusted_imports",
                      if
                        List.mem "require_trusted_imports"
                          checked_module.checked_module_policy
                      then "true"
                      else "false" );
                    ( "no_ambient_capabilities",
                      if
                        List.mem "no_ambient_capabilities"
                          checked_module.checked_module_policy
                      then "true"
                      else "false" );
                    ( "no_dynamic_eval",
                      if
                        List.mem "no_dynamic_eval"
                          checked_module.checked_module_policy
                      then "true"
                      else "false" );
                    ( "extra",
                      json_string_list checked_module.checked_module_policy );
                  ] );
            ] );
        ( "module_cap_ceiling",
          json_string_list
            (match checked_module.checked_module_caps with
            | Some caps -> caps
            | None -> []) );
        ( "module_effects",
          json_string_list
            (match checked_module.checked_module_effects with
            | Some effects -> effects
            | None -> []) );
        ( "module_privileges",
          match checked_module.checked_module_privileges with
          | Some privileges -> privileges_json privileges
          | None -> "null" );
        ("trust", json_list trust_clause_json trust);
        ("exposed_items", json_list (fun value -> value) exposed_items);
        ( "dependencies",
          json_string_list
            (let rec collect accumulated type_ =
               match Check_types.prune type_ with
               | Check_types.TNamed (name, args) ->
                   let accumulated =
                     if String.contains name ':' then name :: accumulated
                     else accumulated
                   in
                   List.fold_left collect accumulated args
               | Check_types.TList item | Check_types.TOption item ->
                   collect accumulated item
               | Check_types.TResult (ok, error) ->
                   let accumulated = collect accumulated ok in
                   collect accumulated error
               | Check_types.TTuple items ->
                   List.fold_left collect accumulated items
               | Check_types.TFun (params, return) ->
                   let accumulated =
                     List.fold_left collect accumulated params
                   in
                   collect accumulated return
               | Check_types.TFunNamed (params, return) ->
                   let accumulated =
                     List.fold_left collect accumulated
                       (List.map (fun (_, type_, _) -> type_) params)
                   in
                   collect accumulated return
               | _ -> accumulated
             in
             let rec collect_funcs accumulated = function
               | [] -> List.rev accumulated
               | checked_function :: rest ->
                   let info = checked_function.Checker.checked_function_info in
                   if info.func_exposed then
                     let accumulated =
                       List.fold_left collect accumulated
                         (List.map
                            (fun param -> param.Check_registry.param_type)
                            info.func_params)
                     in
                     let accumulated = collect accumulated info.func_return in
                     collect_funcs accumulated rest
                   else collect_funcs accumulated rest
             in
             let dependencies =
               collect_funcs [] checked_module.checked_functions
             in
             let dependencies =
               List.fold_left
                 (fun accumulated (info : Check_registry.function_info) ->
                   let accumulated =
                     List.fold_left collect accumulated
                       (List.map
                          (fun param -> param.Check_registry.param_type)
                          info.func_params)
                   in
                   collect accumulated info.func_return)
                 dependencies reexported_function_infos
             in
             sorted_strings dependencies) );
        ( "expose_list",
          if checked_module.checked_exposed_all then json_string_list [ "all" ]
          else json_string_list checked_module.checked_exposed_names );
        ("confirm", json_string_list checked_module.checked_module_confirmations);
      ]
  in
  match sign_seed with
  | None -> render "null"
  | Some seed ->
      (* Sign the canonical rendering (schema 0.1): parse the
         rendered contract, drop provenance_signature, canonicalize
         (sorted keys, JCS escapes), sign those bytes, and splice
         the signature object back in place. Verification mirrors
         this exactly, so formatting choices of the generator are
         no longer part of the trust assumption. *)
      let unsigned_obj =
        Contract_trust.without_provenance (Pia__Json.parse (render "null"))
      in
      let canonical = Pia__Json.canonical_render unsigned_obj in
      let public = Ed25519.public_key_of_seed seed in
      let key_id = String.sub (Sha256.hex public) 0 16 in
      let signature_obj =
        Pia__Json.Obj
          [
            ("algorithm", Pia__Json.Str "ed25519");
            ("key_id", Pia__Json.Str key_id);
            ( "signature",
              Pia__Json.Str (hex_encode (Ed25519.sign seed canonical)) );
          ]
      in
      Pia__Json.render
        (Contract_trust.with_provenance unsigned_obj signature_obj)
