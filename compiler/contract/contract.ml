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
  | Check_types.TVar var -> if var.name = "_" then "unknown" else var.name
  | Check_types.TError -> "error"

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
  | Check_types.TNamed (name, args) -> name :: List.concat_map type_dependencies args
  | Check_types.TList item | Check_types.TOption item -> type_dependencies item
  | Check_types.TResult (ok, error) -> type_dependencies ok @ type_dependencies error
  | Check_types.TTuple items -> List.concat_map type_dependencies items
  | Check_types.TFun (params, return) ->
      List.concat_map type_dependencies params @ type_dependencies return
  | Check_types.TFunNamed (params, return) ->
      List.concat_map type_dependencies
        (List.map (fun (_, type_, _) -> type_) params)
      @ type_dependencies return
  | _ -> []

let param_json param =
  json_object
    [
      ("name", json_string param.Check_registry.param_name);
      ("type", json_string (checked_type_name param.param_type));
      ( "has_default",
        if Option.is_some param.param_default then "true" else "false" );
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

let function_json (checked_module : Checker.checked_module)
    (checked_function : Checker.checked_function) inferred_requirements =
  let info = checked_function.Checker.checked_function_info in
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
      ("type_signature", json_string type_signature);
      ("type_params", json_string_list info.func_type_params);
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
                  ("type", json_string (checked_type_name field.field_type));
                  ("exposed", "true");
                  ( "has_default",
                    if Option.is_some field.field_default then "true"
                    else "false" );
                ])
            record_fields
        in
        let params =
          List.map
            (fun field ->
              json_object
                [
                  ("name", json_string field.Check_patterns.field_name);
                  ("type", json_string (checked_type_name field.field_type));
                  ( "has_default",
                    if Option.is_some field.field_default then "true"
                    else "false" );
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
                      [
                        ("name", json_string name);
                        ("type", json_string (checked_type_name type_));
                      ])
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
      ("fields", json_list (fun value -> value) fields);
      ("constructors", json_list (fun value -> value) constructors);
      ("origin", json_string checked_module.checked_module_path);
      ( "hash",
        json_string
          ("sha256:" ^ Sha256.sha256_hex checked_module.checked_module_source)
      );
    ]

let trait_method_json checked_module (trait_method : Check_registry.trait_method_info) =
  let params =
    List.map
      (fun (name, type_) ->
        { Check_registry.param_name = name; param_type = type_; param_default = None })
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
      ("type_signature", json_string (checked_type_name type_signature));
      ("params", json_list param_json params);
      ( "return_type",
        json_string (checked_type_name trait_method.trait_method_return) );
      ("origin", json_string checked_module.Checker.checked_module_path);
    ]

let trait_json (checked_module : Checker.checked_module) registry trait_key
    (trait : Check_registry.trait_info) =
  let impls =
    match Hashtbl.find_opt registry.Check_registry.trait_impls trait_key with
    | Some impls ->
        List.sort_uniq String.compare
          (List.map (fun impl -> impl.Check_registry.impl_type_key) impls)
    | None -> []
  in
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
      ( "methods",
        json_list (trait_method_json checked_module) trait.trait_methods );
      ("implementations", json_string_list impls);
      ("origin", json_string checked_module.Checker.checked_module_path);
      ( "hash",
        json_string
          ("sha256:"
          ^ Sha256.sha256_hex checked_module.Checker.checked_module_source
          ) );
    ]

let value_json (checked_module : Checker.checked_module) value =
  let info = value.Checker.checked_value_info in
  json_object
    [
      ("kind", json_string "value");
      ("name", json_string info.value_short_name);
      ("type_signature", json_string (checked_type_name info.value_type));
      ( "data",
        json_string_list
          (if info.value_secret then [ "secret" ] else [ "public" ]) );
      ("origin", json_string checked_module.checked_module_path);
      ( "hash",
        json_string
          ("sha256:" ^ Sha256.sha256_hex checked_module.checked_module_source)
      );
    ]

let generate ~registry ~checked_modules
    (checked_module : Checker.checked_module) =
  let inferred_requirements = Security_checks.check ~registry checked_modules in
  let module_name = checked_module.Checker.checked_module_name in
  let source_hash =
    "sha256:" ^ Sha256.sha256_hex checked_module.checked_module_source
  in
  let functions =
    checked_module.checked_functions
    |> List.filter (fun checked_function ->
           checked_function.Checker.checked_function_info.func_exposed)
    |> List.map (fun checked_function ->
           function_json checked_module checked_function inferred_requirements)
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
  let trust = checked_module.checked_module_trust in
  let exposed_items = functions @ values @ types @ traits in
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
            ("provenance_signature", "null");
            ( "trust_root",
              match
                List.find_opt
                  (fun clause ->
                    match clause with Check_attributes.TRoot _ -> true | _ -> false)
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
             | Check_types.TList item | Check_types.TOption item -> collect accumulated item
             | Check_types.TResult (ok, error) ->
                 let accumulated = collect accumulated ok in
                 collect accumulated error
             | Check_types.TTuple items -> List.fold_left collect accumulated items
             | Check_types.TFun (params, return) ->
                 let accumulated = List.fold_left collect accumulated params in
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
                 let info =
                   checked_function.Checker.checked_function_info
                 in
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
           sorted_strings (collect_funcs [] checked_module.checked_functions))
      );
      ( "expose_list",
        if checked_module.checked_exposed_all then json_string_list [ "all" ]
        else json_string_list checked_module.checked_exposed_names );
      ("confirm", json_string_list checked_module.checked_module_confirmations);
    ]
