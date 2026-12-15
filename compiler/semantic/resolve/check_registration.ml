let attr name attributes = Check.attribute name attributes
let payload name attributes = Check.attribute_payload name attributes

let expose_spec module_attributes =
  match attr "expose" module_attributes with
  | None -> (false, [])
  | Some attribute -> (
      let items = attribute.payload in
      match items with
      | [ "all" ] | [ "*" ] -> (true, [])
      | _ ->
          if List.mem "all" items || List.mem "*" items then
            Check.fail ~code:"E_PARSE_BAD_EXPOSE_LIST"
              ~message:"`all` / `*` cannot be combined with explicit names"
              ?span:attribute.span ();
          (false, items))

let check_duplicate_names ~code ~kind names =
  let rec scan seen = function
    | [] -> ()
    | name :: rest ->
        if List.mem name seen then
          Check.fail ~code ~message:("duplicate " ^ kind ^ " `" ^ name ^ "`") ();
        scan (name :: seen) rest
  in
  scan [] names

let register_module_shell registry module_name module_path
    (module_ : Ast.module_) =
  let exposed_all, exposed_names = expose_spec module_.attributes in
  Check.check_module_attribute module_.attributes;
  let module_info =
    {
      Check.module_name;
      module_path;
      exposed_names;
      exposed_all;
      defined_names = [];
      module_caps = Check.caps_of module_.attributes "cap";
      module_effects = Check.effects_of module_.attributes "effect";
      module_trust = Check.trust_of module_.attributes "trust";
      module_policy = Check.attribute_payload "policy" module_.attributes;
      module_confirmations = Check.validate_confirm module_.attributes;
    }
  in
  Hashtbl.replace registry.Check.modules module_name module_info;
  module_info

let register_type_shells registry module_name (module_ : Ast.module_) =
  List.iter
    (fun item ->
      match item with
      | Ast.Record record ->
          let qualified_name = Check.qualified module_name record.name in
          Check.check_duplicate_attributes record.attributes;
          Check.validate_derive record.attributes;
          Hashtbl.replace registry.Check.types qualified_name
            {
              Check.type_qualified_name = qualified_name;
              type_module = module_name;
              type_short_name = record.name;
              type_attributes = record.attributes;
              type_params = record.type_params;
              kind = Check.RecordType [];
            };
          Hashtbl.replace registry.Check.constructors qualified_name
            {
              Check.ctor_qualified_name = qualified_name;
              ctor_short_name = record.name;
              ctor_module = module_name;
              ctor_kind = Check.RecordConstructor;
              ctor_type = qualified_name;
            }
      | Ast.Opaque opaque ->
          let qualified_name = Check.qualified module_name opaque.name in
          Check.check_duplicate_attributes opaque.attributes;
          check_duplicate_names ~code:"E_TYPE_PARAM" ~kind:"type parameter"
            opaque.type_params;
          Hashtbl.replace registry.Check.types qualified_name
            {
              Check.type_qualified_name = qualified_name;
              type_module = module_name;
              type_short_name = opaque.name;
              type_attributes =
                opaque.attributes
                @ [ { Ast.name = "opaque"; payload = []; span = None } ];
              type_params = opaque.type_params;
              kind = Check.RecordType [];
            };
          Hashtbl.replace registry.Check.constructors qualified_name
            {
              Check.ctor_qualified_name = qualified_name;
              ctor_short_name = opaque.name;
              ctor_module = module_name;
              ctor_kind = Check.RecordConstructor;
              ctor_type = qualified_name;
            }
      | Ast.Enum enum ->
          let qualified_name = Check.qualified module_name enum.name in
          Check.check_duplicate_attributes enum.attributes;
          Check.validate_derive enum.attributes;
          Hashtbl.replace registry.Check.types qualified_name
            {
              Check.type_qualified_name = qualified_name;
              type_module = module_name;
              type_short_name = enum.name;
              type_attributes = enum.attributes;
              type_params = enum.type_params;
              kind = Check.EnumType [];
            };
          List.iter
            (fun (case : Ast.enum_case) ->
              let constructor_name = Check.qualified module_name case.name in
              Hashtbl.replace registry.Check.constructors constructor_name
                {
                  Check.ctor_qualified_name = constructor_name;
                  ctor_short_name = case.name;
                  ctor_module = module_name;
                  ctor_kind = Check.EnumConstructor;
                  ctor_type = qualified_name;
                })
            enum.cases
      | Ast.TypeAlias type_alias ->
          let qualified_name = Check.qualified module_name type_alias.name in
          Check.check_duplicate_attributes type_alias.attributes;
          check_duplicate_names ~code:"E_TYPE_PARAM" ~kind:"type parameter"
            type_alias.type_params;
          List.iter
            (fun (attribute : Ast.attribute) ->
              if attribute.name <> "expose" then
                Check.fail ~code:"E_PARSE_UNKNOWN_ATTRIBUTE"
                  ~message:("unknown attribute `" ^ attribute.name ^ "`")
                  ())
            type_alias.attributes;
          if
            Hashtbl.mem registry.Check.types qualified_name
            || Hashtbl.mem registry.Check.type_aliases qualified_name
          then
            Check.fail ~code:"E_TYPE_ALIAS_DUPLICATE"
              ~message:("duplicate type name `" ^ type_alias.name ^ "`")
              ();
          Hashtbl.replace registry.Check.type_aliases qualified_name
            (module_name, type_alias.type_params, type_alias.target)
      | Ast.Exception exception_ ->
          let constructor_name = Check.qualified module_name exception_.name in
          Check.check_duplicate_attributes exception_.attributes;
          Hashtbl.replace registry.Check.constructors constructor_name
            {
              Check.ctor_qualified_name = constructor_name;
              ctor_short_name = exception_.name;
              ctor_module = module_name;
              ctor_kind = Check.ExceptionConstructor;
              ctor_type = "exn";
            }
      | _ -> ())
    module_.items

let scheme_vars type_params =
  List.map
    (fun name ->
      match Check.fresh_named_var name with
      | Check.TVar var -> var
      | _ -> assert false)
    type_params

let scheme_env type_params vars =
  List.map2 (fun name var -> (name, Check.TVar var)) type_params vars

let check_item_attributes attributes =
  Check.check_unknown_attributes ~item_attributes:true attributes;
  Check.validate_derive attributes;
  let _ = Check.caps_of attributes "cap" in
  let _ = Check.effects_of attributes "effect" in
  let _ = Check.trust_of attributes "trust" in
  let _ = Check.secret_of attributes "data" in
  let _ = Check.validate_confirm attributes in
  ()

let known_type_constraints = Check.known_type_constraints

let canonical_type_constraint registry module_name constraint_name =
  if
    List.mem constraint_name known_type_constraints
    || Hashtbl.mem registry.Check.traits constraint_name
  then constraint_name
  else
    let relative_name = Check.qualified module_name constraint_name in
    if Hashtbl.mem registry.Check.traits relative_name then relative_name
    else constraint_name

let projection_type_params registry module_name (func : Ast.function_decl) =
  List.concat_map
    (fun type_param ->
      let constraints =
        match List.assoc_opt type_param func.type_param_constraints with
        | Some constraints ->
            List.map
              (canonical_type_constraint registry module_name)
              constraints
        | None -> []
      in
      List.concat_map
        (fun constraint_name ->
          match Hashtbl.find_opt registry.Check.traits constraint_name with
          | Some trait ->
              List.map
                (fun associated_type -> type_param ^ "::" ^ associated_type)
                trait.Check.trait_associated_types
          | None -> [])
        constraints)
    func.type_params

let register_functions registry module_name (module_ : Ast.module_) aliases
    exposed_names exposed_all =
  List.iter
    (fun item ->
      match item with
      | Ast.Function func ->
          check_item_attributes func.attributes;
          check_duplicate_names ~code:"E_TYPE_PARAM" ~kind:"parameter"
            (List.map (fun (param : Ast.parameter) -> param.name) func.params);
          check_duplicate_names ~code:"E_TYPE_PARAM" ~kind:"type parameter"
            func.type_params;
          let type_param_constraints =
            List.map
              (fun (type_param, constraints) ->
                let constraints =
                  List.map
                    (canonical_type_constraint registry module_name)
                    constraints
                in
                (type_param, constraints))
              func.type_param_constraints
          in
          List.iter
            (fun (type_param, constraints) ->
              if not (List.mem type_param func.type_params) then
                Check.fail ~code:"E_TYPE_CONSTRAINT"
                  ~message:
                    ("constraint on unknown type parameter `" ^ type_param ^ "`")
                  ();
              check_duplicate_names ~code:"E_TYPE_CONSTRAINT"
                ~kind:"type constraint" constraints;
              List.iter
                (fun constraint_name ->
                  if
                    not
                      (List.mem constraint_name known_type_constraints
                      || Hashtbl.mem registry.Check.traits constraint_name)
                  then
                    Check.fail ~code:"E_TYPE_CONSTRAINT"
                      ~message:
                        ("unknown type constraint `" ^ constraint_name
                       ^ "`; known: "
                        ^ String.concat ", "
                            (known_type_constraints
                            @ List.map
                                (fun (_, trait) -> trait.Check.trait_short_name)
                                (Hashtbl.fold
                                   (fun key trait accumulated ->
                                     (key, trait) :: accumulated)
                                   registry.Check.traits [])))
                      ())
                constraints)
            type_param_constraints;
          let func_scheme_vars = scheme_vars func.type_params in
          let projection_params =
            projection_type_params registry module_name func
          in
          let projection_vars = scheme_vars projection_params in
          let func_type_env =
            scheme_env func.type_params func_scheme_vars
            @ scheme_env projection_params projection_vars
          in
          let check_type type_expr =
            Check.check_type_known_with_params module_name aliases registry
              (func.type_params @ projection_params)
              type_expr
          in
          let type_of type_expr =
            Check.type_of_with_params module_name aliases registry func_type_env
              type_expr
          in
          let checked_type_constraint_args =
            List.map
              (fun (type_param, constraint_name, type_args) ->
                let constraint_name =
                  canonical_type_constraint registry module_name constraint_name
                in
                let checked_args =
                  List.map
                    (fun type_expr ->
                      check_type type_expr;
                      type_of type_expr)
                    type_args
                in
                let expected_type_args =
                  if List.mem constraint_name known_type_constraints then 0
                  else
                    match
                      Hashtbl.find_opt registry.Check.traits constraint_name
                    with
                    | Some trait -> List.length trait.trait_type_params
                    | None -> 0
                in
                let actual_type_args = List.length checked_args in
                if expected_type_args <> actual_type_args then
                  Check.fail ~code:"E_TYPE_ARITY"
                    ~message:
                      ("constraint `" ^ constraint_name ^ "` expects "
                      ^ string_of_int expected_type_args
                      ^ " type argument(s), got "
                      ^ string_of_int actual_type_args)
                    ();
                (type_param, constraint_name, checked_args))
              func.type_param_constraint_args
          in
          let params =
            List.map
              (fun (param : Ast.parameter) ->
                check_type param.type_expr;
                {
                  Check.param_name = param.name;
                  param_type = type_of param.type_expr;
                  param_default = None;
                })
              func.params
          in
          let return_type =
            match func.return_type with
            | None -> Check.fresh_var ()
            | Some type_expr ->
                check_type type_expr;
                type_of type_expr
          in
          let qualified_name = Check.qualified module_name func.name in
          Hashtbl.replace registry.Check.functions qualified_name
            {
              Check.func_qualified_name = qualified_name;
              func_short_name = func.name;
              func_module = module_name;
              func_type_params = func.type_params;
              func_type_constraints = type_param_constraints;
              func_type_constraint_args = checked_type_constraint_args;
              func_scheme_vars = func_scheme_vars @ projection_vars;
              func_params = params;
              func_return = return_type;
              func_attributes = func.attributes;
              func_caps = Check.caps_of func.attributes "cap";
              func_effects = Check.effects_of func.attributes "effect";
              func_trust = Check.trust_of func.attributes "trust";
              func_secret_return = Check.secret_of func.attributes "data";
              func_exposed =
                (not (String.starts_with ~prefix:"__trait_" func.name))
                && (exposed_all || List.mem func.name exposed_names);
            }
      | _ -> ())
    module_.items

let register_values registry module_name (module_ : Ast.module_) aliases =
  List.iter
    (fun item ->
      match item with
      | Ast.Value value ->
          check_item_attributes value.attributes;
          let value_type =
            match value.type_expr with
            | None -> Check.fresh_var ()
            | Some type_expr ->
                Check.check_type_known module_name aliases registry type_expr;
                Check.type_of module_name aliases registry type_expr
          in
          let qualified_name = Check.qualified module_name value.name in
          Hashtbl.replace registry.Check.values qualified_name
            {
              Check.value_qualified_name = qualified_name;
              value_short_name = value.name;
              value_module = module_name;
              value_type;
              value_attributes = value.attributes;
              value_secret = Check.secret_of value.attributes "data";
            }
      | _ -> ())
    module_.items
