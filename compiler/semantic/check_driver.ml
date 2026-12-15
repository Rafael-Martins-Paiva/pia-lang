type checked_function = Check_function.checked_function = {
  checked_function_info : Check.function_info;
  checked_function_body : Ast.statement list;
}

type checked_value = Check_values.checked_value = {
  checked_value_info : Check.value_info;
  checked_value_expression : Ast.expression;
}

type checked_module = {
  checked_module_name : string;
  checked_module_path : string;
  checked_module_source : string;
  checked_module_attributes : Ast.attribute list;
  checked_functions : checked_function list;
  checked_values : checked_value list;
  checked_exposed_names : string list;
  checked_exposed_all : bool;
  checked_module_caps : string list option;
  checked_module_effects : string list option;
  checked_module_trust : Check.trust_clause list;
  checked_module_policy : string list;
  checked_module_confirmations : string list;
}

type result = { registry : Check.registry; modules : checked_module list }

let attr = Check_registration.attr
let payload = Check_registration.payload
let expose_spec = Check_registration.expose_spec
let collect_defined_names = Check_driver_pure.collect_defined_names
let render_type = Check_driver_pure.render_type
let checked_type_name = Check_driver_pure.checked_type_name

let type_of registry current_module aliases type_expr =
  Check.type_of current_module aliases registry type_expr

let check_known registry current_module aliases type_expr =
  Check.check_type_known current_module aliases registry type_expr

let register_module_shell = Check_registration.register_module_shell
let check_duplicate_names = Check_registration.check_duplicate_names
let register_type_shells = Check_registration.register_type_shells
let scheme_vars = Check_registration.scheme_vars
let scheme_env = Check_registration.scheme_env

let check_known_with_params registry current_module aliases type_params
    type_expr =
  Check.check_type_known_with_params current_module aliases registry type_params
    type_expr

let type_of_with_params registry current_module aliases type_env type_expr =
  Check.type_of_with_params current_module aliases registry type_env type_expr

let complete_type_defs registry module_name (module_ : Ast.module_) aliases =
  List.iter
    (fun item ->
      match item with
      | Ast.Record record ->
          let qualified_name = Check.qualified module_name record.name in
          check_duplicate_names ~code:"E_TYPE_PARAM" ~kind:"type parameter"
            record.type_params;
          let vars = scheme_vars record.type_params in
          let type_env = scheme_env record.type_params vars in
          let fields =
            List.map
              (fun (field : Ast.field) ->
                check_known_with_params registry module_name aliases
                  record.type_params field.type_expr;
                {
                  Check.field_name = field.name;
                  field_type =
                    type_of_with_params registry module_name aliases type_env
                      field.type_expr;
                  field_default = field.default;
                })
              record.fields
          in
          check_duplicate_names ~code:"E_TYPE_CONSTRUCTOR_FIELD_DUPLICATE"
            ~kind:"field"
            (List.map (fun field -> field.Check.field_name) fields);
          let type_info = Hashtbl.find registry.Check.types qualified_name in
          Hashtbl.replace registry.Check.types qualified_name
            { type_info with kind = Check.RecordType fields }
      | Ast.Enum enum -> (
          let qualified_name = Check.qualified module_name enum.name in
          check_duplicate_names ~code:"E_TYPE_PARAM" ~kind:"type parameter"
            enum.type_params;
          let type_info = Hashtbl.find registry.Check.types qualified_name in
          let vars = scheme_vars enum.type_params in
          let type_env = scheme_env enum.type_params vars in
          let cases =
            List.map
              (fun (case : Ast.enum_case) ->
                List.iter
                  (check_known_with_params registry module_name aliases
                     enum.type_params)
                  case.payload;
                if
                  case.payload_names <> []
                  && List.length case.payload_names <> List.length case.payload
                then
                  Check.fail ~code:"E_MATCH_PATTERN_FIELD"
                    ~message:
                      "named enum payload fields must name every payload value"
                    ();
                check_duplicate_names ~code:"E_TYPE_CONSTRUCTOR_FIELD_DUPLICATE"
                  ~kind:"payload" case.payload_names;
                {
                  Check.enum_case_name = case.name;
                  enum_payload =
                    List.map
                      (type_of_with_params registry module_name aliases type_env)
                      case.payload;
                  enum_payload_names = case.payload_names;
                })
              enum.cases
          in
          check_duplicate_names ~code:"E_EXPOSE_DUPLICATE" ~kind:"constructor"
            (List.map (fun case -> case.Check.enum_case_name) cases);
          match type_info.kind with
          | _ ->
              Hashtbl.replace registry.Check.types qualified_name
                { type_info with kind = Check.EnumType cases })
      | Ast.TypeAlias type_alias ->
          check_known_with_params registry module_name aliases
            type_alias.type_params type_alias.target;
          let vars = scheme_vars type_alias.type_params in
          let type_env = scheme_env type_alias.type_params vars in
          let _expanded =
            type_of_with_params registry module_name aliases type_env
              type_alias.target
          in
          ()
      | Ast.Exception exception_ ->
          check_duplicate_names ~code:"E_TYPE_PARAM" ~kind:"type parameter"
            exception_.type_params;
          let vars = scheme_vars exception_.type_params in
          let type_env = scheme_env exception_.type_params vars in
          List.iter
            (check_known_with_params registry module_name aliases
               exception_.type_params)
            exception_.payload;
          let payload =
            List.map
              (type_of_with_params registry module_name aliases type_env)
              exception_.payload
          in
          let payload_names = exception_.payload_names in
          check_duplicate_names ~code:"E_TYPE_CONSTRUCTOR_FIELD_DUPLICATE"
            ~kind:"payload" payload_names;
          if
            payload_names <> []
            && List.length payload_names <> List.length payload
          then
            Check.fail ~code:"E_MATCH_PATTERN_FIELD"
              ~message:
                "named exception payload fields must name every payload value"
              ();
          let constructor_name = Check.qualified module_name exception_.name in
          Hashtbl.replace registry.Check.exception_payloads constructor_name
            payload;
          Hashtbl.replace registry.Check.exception_payload_names
            constructor_name payload_names;
          Hashtbl.replace registry.Check.exception_type_params constructor_name
            exception_.type_params
      | _ -> ())
    module_.items

let check_item_attributes = Check_registration.check_item_attributes
let known_type_constraints = Check_registration.known_type_constraints
let canonical_type_constraint = Check_registration.canonical_type_constraint

let register_traits registry modules aliases =
  let register_module_traits (module_name, _, _, (module_ : Ast.module_)) =
    List.iter
      (fun item ->
        match item with
        | Ast.Trait trait ->
            Check.check_duplicate_attributes trait.attributes;
            check_item_attributes trait.attributes;
            check_duplicate_names ~code:"E_TYPE_PARAM" ~kind:"trait method"
              (List.map
                 (fun (trait_method : Ast.trait_method_decl) ->
                   trait_method.name)
                 trait.methods);
            check_duplicate_names ~code:"E_TYPE_PARAM" ~kind:"associated type"
              trait.associated_types;
            if List.mem "Self" trait.associated_types then
              Check.fail ~code:"E_TYPE_PARAM"
                ~message:
                  "associated type `Self` conflicts with checked receiver type \
                   `Self`"
                ();
            if
              List.exists
                (fun name -> List.mem name trait.type_params)
                trait.associated_types
            then
              Check.fail ~code:"E_TYPE_PARAM"
                ~message:
                  "associated type name conflicts with trait type parameter" ();
            let trait_key = Check.qualified module_name trait.name in
            if List.mem trait.name Check.known_type_constraints then
              Check.fail ~code:"E_TRAIT_DUPLICATE"
                ~message:
                  ("trait name `" ^ trait.name
                 ^ "` conflicts with checked type constraint `" ^ trait.name
                 ^ "`")
                ();
            if Hashtbl.mem registry.Check.traits trait_key then
              Check.fail ~code:"E_TRAIT_DUPLICATE"
                ~message:("duplicate trait `" ^ trait.name ^ "`")
                ();
            check_duplicate_names ~code:"E_TYPE_PARAM"
              ~kind:"trait type parameter" trait.type_params;
            if List.mem "Self" trait.type_params then
              Check.fail ~code:"E_TYPE_PARAM"
                ~message:
                  "trait type parameter `Self` conflicts with checked receiver \
                   type `Self`"
                ();
            let trait_type_params = trait.type_params in
            let self_var =
              match Check.fresh_named_var "Self" with
              | Check.TVar var -> var
              | _ -> failwith "fresh var"
            in
            let trait_vars = scheme_vars trait_type_params in
            let associated_names =
              List.map (fun name -> "Self::" ^ name) trait.associated_types
            in
            let associated_vars = scheme_vars associated_names in
            let type_env =
              ("Self", Check.TVar self_var)
              :: scheme_env trait_type_params trait_vars
              @ scheme_env associated_names associated_vars
            in
            let check_type type_expr =
              Check.check_type_known_with_params module_name aliases registry
                (("Self" :: trait_type_params) @ associated_names)
                type_expr;
              Check.type_of_with_params module_name aliases registry type_env
                type_expr
            in
            let methods =
              List.map
                (fun (trait_method : Ast.trait_method_decl) ->
                  check_duplicate_names ~code:"E_TYPE_PARAM" ~kind:"parameter"
                    (List.map
                       (fun (param : Ast.parameter) -> param.name)
                       trait_method.params);
                  (match trait_method.params with
                  | [] ->
                      Check.fail ~code:"E_TRAIT_METHOD"
                        ~message:
                          ("trait method `" ^ trait_method.name
                         ^ "` requires first parameter type `Self`")
                        ()
                  | first_param :: _ -> (
                      match first_param.type_expr with
                      | Ast.Named "Self" -> ()
                      | _ ->
                          Check.fail ~code:"E_TRAIT_METHOD"
                            ~message:
                              ("trait method `" ^ trait_method.name
                             ^ "` first parameter must have type `Self`")
                            ()));
                  {
                    Check.trait_method_name = trait_method.name;
                    trait_method_params =
                      List.map
                        (fun (param : Ast.parameter) ->
                          (param.name, check_type param.type_expr))
                        trait_method.params;
                    trait_method_return =
                      (match trait_method.return_type with
                      | None -> Check.TUnit
                      | Some type_expr -> check_type type_expr);
                  })
                trait.methods
            in
            Hashtbl.replace registry.Check.traits trait_key
              {
                Check.trait_qualified_name = trait_key;
                trait_short_name = trait.name;
                trait_type_params;
                trait_associated_types = trait.associated_types;
                trait_methods = methods;
              }
        | _ -> ())
      module_.items
  in
  List.iter register_module_traits modules

let checked_impl_type module_name aliases registry type_expr =
  Check.check_type_known module_name aliases registry type_expr;
  Check.type_of module_name aliases registry type_expr

let checked_associated_type module_name aliases registry type_param_names
    type_expr =
  let vars = scheme_vars type_param_names in
  let type_env = scheme_env type_param_names vars in
  Check.check_type_known_with_params module_name aliases registry
    type_param_names type_expr;
  Check.type_of_with_params module_name aliases registry type_env type_expr

let impl_runtime_tag registry type_ =
  match Check.prune type_ with
  | Check.TUnit -> "P_UNIT"
  | Check.TBool -> "P_BOOL"
  | Check.TInt -> "P_INT"
  | Check.TFloat -> "P_FLOAT"
  | Check.TStr -> "P_STR"
  | Check.TBytes -> "P_BYTES"
  | Check.TList _ -> "P_LIST"
  | Check.TTuple _ -> "P_TUPLE"
  | Check.TNamed (name, _) -> (
      match Hashtbl.find_opt registry.Check.types name with
      | Some type_info -> (
          match type_info.Check.kind with
          | Check.EnumType _ -> "P_ENUM"
          | _ -> "P_RECORD")
      | None -> "P_RECORD")
  | _ -> "P_UNIT"

let impl_runtime_name type_ =
  match Check.prune type_ with
  | Check.TNamed (name, _) -> Check.constructor_short name
  | Check.TStr -> ""
  | Check.TBytes -> ""
  | _ -> ""

let safe_component value =
  String.map
    (fun char ->
      match char with
      | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '_' -> char
      | _ -> '_')
    value

let find_trait_method (trait : Check.trait_info) name =
  List.find_opt
    (fun (trait_method : Check.trait_method_info) ->
      trait_method.trait_method_name = name)
    trait.trait_methods

let checked_type_to_ast = Check_driver_pure.checked_type_to_ast

let expand_trait_impls registry modules =
  let expand_module
      (module_name, module_path, module_source, (module_ : Ast.module_)) =
    let aliases = Check.aliases () in
    List.iter
      (fun item ->
        match item with
        | Ast.Import import_ ->
            let target_module = Check.module_key import_.module_name in
            let alias =
              match import_.alias with
              | Some name -> name
              | None -> import_.name
            in
            let target_name = target_module ^ "::" ^ import_.name in
            Hashtbl.replace aliases.Check.names alias target_name;
            Hashtbl.replace aliases.Check.type_names alias target_name
        | _ -> ())
      module_.items;
    let check_type type_expr =
      checked_impl_type module_name aliases registry type_expr
    in
    let generated_items =
      List.filter_map
        (fun item ->
          match item with
          | Ast.TraitImpl impl ->
              Check.check_duplicate_attributes impl.attributes;
              check_item_attributes impl.attributes;
              let trait_key =
                if Hashtbl.mem registry.Check.traits impl.trait_name then
                  impl.trait_name
                else
                  let relative_name =
                    Check.qualified module_name impl.trait_name
                  in
                  if Hashtbl.mem registry.Check.traits relative_name then
                    relative_name
                  else impl.trait_name
              in
              if not (Hashtbl.mem registry.Check.traits trait_key) then
                Check.fail ~code:"E_TRAIT_UNKNOWN"
                  ~message:("unknown trait `" ^ impl.trait_name ^ "`")
                  ();
              let trait = Hashtbl.find registry.Check.traits trait_key in
              let method_type_params =
                [ "Self" ] @ trait.trait_type_params
                @ List.map
                    (fun name -> "Self::" ^ name)
                    trait.trait_associated_types
              in
              let check_method_type type_expr =
                checked_associated_type module_name aliases registry
                  method_type_params type_expr
              in
              Check.check_type_known module_name aliases registry impl.target;
              let target_type =
                Check.type_of module_name aliases registry impl.target
              in
              let checked_trait_type_args =
                List.map check_type impl.trait_type_args
              in
              let expected_type_args = List.length trait.trait_type_params in
              let actual_type_args = List.length checked_trait_type_args in
              if expected_type_args <> actual_type_args then
                Check.fail ~code:"E_TYPE_ARITY"
                  ~message:
                    ("trait `" ^ trait.trait_short_name ^ "` expects "
                    ^ string_of_int expected_type_args
                    ^ " type argument(s), got "
                    ^ string_of_int actual_type_args)
                  ();
              (match Check.prune target_type with
              | Check.TFun _ | Check.TFunNamed _ | Check.TOption _
              | Check.TResult _
              | Check.TNamed ("exn", _)
              | Check.TError ->
                  Check.fail ~code:"E_TRAIT_IMPL_TARGET"
                    ~message:
                      "trait implementations require checked concrete target \
                       types"
                    ()
              | _ -> ());
              if Check.type_contains_vars target_type then
                Check.fail ~code:"E_TRAIT_IMPL_TARGET"
                  ~message:
                    "trait implementation target cannot contain type parameters"
                  ();
              if List.exists Check.type_contains_vars checked_trait_type_args
              then
                Check.fail ~code:"E_TRAIT_IMPL_TARGET"
                  ~message:"trait type arguments cannot contain type parameters"
                  ();
              let type_key = Check.trait_type_key target_type in
              let rendered_trait_type_args =
                Check.rendered_type_args checked_trait_type_args
              in
              let current_impls =
                match Hashtbl.find_opt registry.Check.trait_impls trait_key with
                | Some impls -> impls
                | None -> []
              in
              if
                List.exists
                  (fun existing ->
                    existing.Check.impl_type_key = type_key
                    && Check.rendered_type_args
                         existing.Check.impl_trait_type_args
                       = rendered_trait_type_args)
                  current_impls
              then
                Check.fail ~code:"E_TRAIT_IMPL_DUPLICATE"
                  ~message:
                    ("duplicate implementation of `" ^ trait.trait_short_name
                   ^ rendered_trait_type_args ^ "` for `" ^ type_key ^ "`")
                  ();
              check_duplicate_names ~code:"E_TRAIT_METHOD"
                ~kind:"implementation method"
                (List.map
                   (fun (func : Ast.function_decl) -> func.name)
                   impl.methods);
              check_duplicate_names ~code:"E_TRAIT_ASSOC_DUPLICATE"
                ~kind:"associated type"
                (List.map (fun (name, _) -> name) impl.associated_types);
              List.iter
                (fun required ->
                  match List.assoc_opt required impl.associated_types with
                  | Some _ -> ()
                  | None ->
                      Check.fail ~code:"E_TRAIT_ASSOC_MISSING"
                        ~message:
                          ("missing associated type `" ^ required
                         ^ "` for trait `" ^ trait.trait_short_name ^ "`")
                        ())
                trait.trait_associated_types;
              List.iter
                (fun (name, _) ->
                  if not (List.mem name trait.trait_associated_types) then
                    Check.fail ~code:"E_TRAIT_ASSOC_UNKNOWN"
                      ~message:
                        ("unknown associated type `" ^ name ^ "` for trait `"
                       ^ trait.trait_short_name ^ "`")
                      ())
                impl.associated_types;
              let base_replacements =
                [ ("Self", target_type) ]
                @ List.combine trait.trait_type_params checked_trait_type_args
              in
              let checked_associated_types =
                List.map
                  (fun (name, type_expr) ->
                    let checked =
                      checked_associated_type module_name aliases registry
                        ("Self" :: trait.trait_type_params)
                        type_expr
                    in
                    (name, Check.substitute_type base_replacements checked))
                  impl.associated_types
              in
              let impl_replacements =
                base_replacements
                @ List.map
                    (fun (name, type_) -> ("Self::" ^ name, type_))
                    checked_associated_types
              in
              List.iter
                (fun (func : Ast.function_decl) ->
                  match find_trait_method trait func.name with
                  | None ->
                      Check.fail ~code:"E_TRAIT_METHOD"
                        ~message:
                          ("unknown method `" ^ func.name ^ "` for trait `"
                         ^ trait.trait_short_name ^ "`")
                        ()
                  | Some _ -> ())
                impl.methods;
              let generated_functions = ref [] in
              let registered_entries = ref [] in
              List.iter
                (fun (trait_method : Check.trait_method_info) ->
                  let implemented =
                    match
                      List.find_opt
                        (fun (func : Ast.function_decl) ->
                          func.name = trait_method.trait_method_name)
                        impl.methods
                    with
                    | Some func -> func
                    | None ->
                        Check.fail ~code:"E_TRAIT_METHOD_MISSING"
                          ~message:
                            ("missing implementation for method `"
                           ^ trait_method.trait_method_name ^ "` of trait `"
                           ^ trait.trait_short_name ^ "`")
                          ()
                  in
                  if
                    implemented.type_params <> []
                    || implemented.type_param_constraints <> []
                  then
                    Check.fail ~code:"E_TRAIT_METHOD"
                      ~message:
                        "implementation methods cannot declare type parameters"
                      ();
                  if implemented.type_param_constraint_args <> [] then
                    Check.fail ~code:"E_TRAIT_METHOD"
                      ~message:
                        "implementation methods cannot declare type constraints"
                      ();
                  if
                    List.exists
                      (fun (param : Ast.parameter) -> param.default <> None)
                      implemented.params
                  then
                    Check.fail ~code:"E_TRAIT_METHOD"
                      ~message:
                        "implementation method parameters cannot have defaults"
                      ();
                  if
                    List.length implemented.params
                    <> List.length trait_method.trait_method_params
                  then
                    Check.fail ~code:"E_TYPE_ARITY"
                      ~message:
                        ("implementation method `" ^ implemented.name
                       ^ "` has wrong arity")
                      ();
                  let expected_params =
                    List.map
                      (fun (_, type_) ->
                        Check.substitute_type impl_replacements type_)
                      trait_method.trait_method_params
                  in
                  let actual_params =
                    List.map
                      (fun (param : Ast.parameter) ->
                        Check.substitute_type impl_replacements
                          (check_method_type param.type_expr))
                      implemented.params
                  in
                  let rendered = Check.trait_type_key in
                  List.iter2
                    (fun expected actual ->
                      if rendered expected <> rendered actual then
                        Check.fail ~code:"E_TRAIT_IMPL_MISMATCH"
                          ~message:
                            ("implementation method `" ^ implemented.name
                           ^ "` parameter type mismatch")
                          ())
                    expected_params actual_params;
                  let expected_return =
                    Check.substitute_type impl_replacements
                      trait_method.trait_method_return
                  in
                  let actual_return =
                    match implemented.return_type with
                    | None -> Check.TUnit
                    | Some type_expr ->
                        Check.substitute_type impl_replacements
                          (check_method_type type_expr)
                  in
                  if rendered expected_return <> rendered actual_return then
                    Check.fail ~code:"E_TRAIT_IMPL_MISMATCH"
                      ~message:
                        ("implementation method `" ^ implemented.name
                       ^ "` return type mismatch")
                      ();
                  let trait_short_name = Check.constructor_short trait_key in
                  let generated_short_name =
                    "__trait_"
                    ^ safe_component trait_short_name
                    ^ safe_component rendered_trait_type_args
                    ^ "_" ^ safe_component type_key
                    ^ safe_component rendered_trait_type_args
                    ^ "_"
                    ^ safe_component implemented.name
                  in
                  let generated_qualified =
                    Check.qualified module_name generated_short_name
                  in
                  let generated_params =
                    List.map2
                      (fun (param : Ast.parameter) checked_type ->
                        {
                          param with
                          type_expr = checked_type_to_ast checked_type;
                        })
                      implemented.params actual_params
                  in
                  let generated_return_type =
                    checked_type_to_ast actual_return
                  in
                  let generated_function =
                    {
                      implemented with
                      name = generated_short_name;
                      type_params = [];
                      type_param_constraints = [];
                      type_param_constraint_args = [];
                      params = generated_params;
                      return_type = Some generated_return_type;
                      attributes = [];
                    }
                  in
                  generated_functions :=
                    Ast.Function generated_function :: !generated_functions;
                  registered_entries :=
                    {
                      Check.impl_trait_name = trait_key;
                      impl_type_key = type_key;
                      impl_trait_type_args = checked_trait_type_args;
                      impl_associated_types = checked_associated_types;
                      impl_method_name = trait_method.trait_method_name;
                      impl_func_name = generated_qualified;
                      impl_runtime_tag = impl_runtime_tag registry target_type;
                      impl_runtime_name = impl_runtime_name target_type;
                    }
                    :: !registered_entries)
                trait.trait_methods;
              let current_impls =
                match Hashtbl.find_opt registry.Check.trait_impls trait_key with
                | Some impls -> impls
                | None -> []
              in
              Hashtbl.replace registry.Check.trait_impls trait_key
                (current_impls @ List.rev !registered_entries);
              Some (List.rev !generated_functions)
          | _ -> None)
        module_.items
    in
    let generated = List.concat generated_items in
    ( module_name,
      module_path,
      module_source,
      { module_ with items = module_.items @ generated } )
  in
  List.map expand_module modules

let projection_type_params = Check_registration.projection_type_params
let register_functions = Check_registration.register_functions
let register_values = Check_values.register_values
let check_value = Check_values.check_value
let check_values = Check_values.check_values
let dummy_function = Check_values.dummy_function
let has_return = Check_function.has_return
let check_function = Check_function.check_function
let verify_exposed = Check_exposure.verify_exposed
let check_exposed_signature = Check_exposure.check_exposed_signature
let verify_exposed_signature = Check_exposure.verify_exposed_signature
let verify_exposed_types = Check_exposure.verify_exposed_types
let verify_release = Check_exposure.verify_release
let register_import = Check_imports.register_import
let expand_nested_modules = Check_modules.expand_nested_modules

let check_modules ~registry ~modules ~unseal ~release ~no_expose_all
    ~legacy_visibility =
  let modules = expand_nested_modules modules in
  let checked_modules = ref [] in
  List.iter
    (fun (module_name, module_path, module_source, (module_ : Ast.module_)) ->
      let exposed_all, explicit_exposed_names =
        expose_spec module_.attributes
      in
      let exposed_names =
        if exposed_all then collect_defined_names module_
        else explicit_exposed_names
      in
      verify_release registry ~release ~no_expose_all ~unseal ~legacy_visibility
        ~module_name module_.attributes exposed_all;
      let module_info =
        match Hashtbl.find_opt registry.Check.modules module_name with
        | Some module_info -> module_info
        | None ->
            Check.fail ~code:"E_IMPORT_UNKNOWN_MODULE"
              ~message:"module was not registered" ()
      in
      Hashtbl.replace registry.Check.modules module_name
        {
          module_info with
          defined_names = collect_defined_names module_;
          exposed_names;
          exposed_all;
        };
      verify_exposed registry module_name module_.span module_ exposed_all
        exposed_names;
      let aliases = Check.aliases () in
      List.iter
        (fun item ->
          match item with
          | Ast.Import import_ ->
              register_import registry module_name ~unseal ~release
                ~legacy_visibility import_ aliases
          | _ -> ())
        module_.items;
      let checked_functions =
        List.filter_map
          (fun item ->
            match item with
            | Ast.Function func ->
                Some (check_function registry module_name func aliases)
            | _ -> None)
          module_.items
      in
      let checked_values = check_values registry module_name module_ aliases in
      List.iter
        (fun item ->
          match item with
          | Ast.Record record ->
              List.iter
                (fun (field : Ast.field) ->
                  match field.default with
                  | None -> ()
                  | Some expression ->
                      let field_type =
                        match
                          Hashtbl.find registry.Check.types
                            (Check.qualified module_name record.name)
                        with
                        | { kind = Check.RecordType fields; _ } -> (
                            match
                              List.find_opt
                                (fun checked_field ->
                                  checked_field.Check.field_name = field.name)
                                fields
                            with
                            | Some checked_field -> checked_field.field_type
                            | None -> Check.TError)
                        | _ -> Check.TError
                      in
                      let actual_type, _ =
                        Check.check_expression module_name
                          (dummy_function module_name Check.TUnit)
                          aliases registry [] expression
                      in
                      if Check.type_contains_vars field_type then
                        Check.fail ~code:"E_TYPE_MISMATCH"
                          ~message:
                            ("default for field `" ^ field.name
                           ^ "` cannot depend on type parameters; provide a \
                              concrete field type or require explicit \
                              construction")
                          ();
                      Check.unify field_type actual_type)
                record.fields
          | _ -> ())
        module_.items;
      verify_exposed_types registry module_name exposed_names exposed_all;
      checked_modules :=
        {
          checked_module_name = module_name;
          checked_module_path = module_path;
          checked_module_source = module_source;
          checked_module_attributes = module_.attributes;
          checked_functions;
          checked_values;
          checked_exposed_names = exposed_names;
          checked_exposed_all = exposed_all;
          checked_module_caps = module_info.module_caps;
          checked_module_effects = module_info.module_effects;
          checked_module_trust = module_info.module_trust;
          checked_module_policy = module_info.module_policy;
          checked_module_confirmations = module_info.module_confirmations;
        }
        :: !checked_modules)
    modules;
  { registry; modules = List.rev !checked_modules }
