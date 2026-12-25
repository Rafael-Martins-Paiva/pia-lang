type checked_function = Check_function.checked_function = {
  checked_function_info : Check_registry.function_info;
  checked_function_body : Ast.statement list;
  checked_function_body_hir : Hir.statement list;
}

type checked_value = Check_values.checked_value = {
  checked_value_info : Check_registry.value_info;
  checked_value_expression : Ast.expression;
  checked_value_hir : Hir.expression;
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
  checked_module_privileges : Check_attributes.privilege list option;
  checked_module_trust : Check_attributes.trust_clause list;
  checked_module_policy : string list;
  checked_module_confirmations : string list;
}

type result = {
  registry : Check_registry.registry;
  modules : checked_module list;
  warnings : Diagnostic.t list;
}

let attr = Check_registration.attr
let payload = Check_registration.payload
let expose_spec = Check_registration.expose_spec
let collect_defined_names = Check_resolve.collect_defined_names

let type_of registry current_module aliases type_expr =
  Check_resolve.type_of current_module aliases registry type_expr

let check_known registry current_module aliases type_expr =
  Check_resolve.check_type_known current_module aliases registry type_expr

let register_module_shell = Check_registration.register_module_shell
let check_duplicate_names = Check_registration.check_duplicate_names
let register_type_shells = Check_registration.register_type_shells
let scheme_vars = Check_registration.scheme_vars
let scheme_env = Check_registration.scheme_env

let check_known_with_params registry current_module aliases type_params
    type_expr =
  Check_resolve.check_type_known_with_params current_module aliases registry
    type_params type_expr

let type_of_with_params registry current_module aliases type_env type_expr =
  Check_resolve.type_of_with_params current_module aliases registry type_env
    type_expr

(* Derive semantics beyond payload validation: derive(show) must not
   leak secret-typed data, and derive(eq) requires Eq-able field types
   (no functions, no exn). Checked where field types are resolved. *)
let validate_type_derive registry type_name attributes field_tys =
  let derive_payload =
    match Check_attributes.attribute "derive" attributes with
    | Some attribute -> attribute.payload
    | None -> []
  in
  let rec contains_rejecting_for_eq ty =
    match Check_types.prune ty with
    | Check_types.TFun _ | Check_types.TFunNamed _ | Check_types.TFunGeneric _
      ->
        true
    | Check_types.TNamed ("exn", _) -> true
    | Check_types.TNamed (_, args) -> List.exists contains_rejecting_for_eq args
    | Check_types.TList item | Check_types.TOption item ->
        contains_rejecting_for_eq item
    | Check_types.TTuple items -> List.exists contains_rejecting_for_eq items
    | Check_types.TResult (ok, error) ->
        contains_rejecting_for_eq ok || contains_rejecting_for_eq error
    | _ -> false
  in
  let rec contains_secret_type ty =
    match Check_types.prune ty with
    | Check_types.TNamed (name, args) ->
        let secret =
          name = "Secret" || name = "TenantScoped"
          ||
          match Hashtbl.find_opt registry.Check_registry.types name with
          | Some info -> (
              match Check_attributes.attribute "data" info.type_attributes with
              | Some attribute -> List.mem "secret" attribute.payload
              | None -> false)
          | None -> false
        in
        secret || List.exists contains_secret_type args
    | Check_types.TList item | Check_types.TOption item ->
        contains_secret_type item
    | Check_types.TTuple items -> List.exists contains_secret_type items
    | Check_types.TResult (ok, error) ->
        contains_secret_type ok || contains_secret_type error
    | Check_types.TFun (params, return_type) ->
        List.exists contains_secret_type params
        || contains_secret_type return_type
    | Check_types.TFunNamed (params, return_type) ->
        List.exists (fun (_, type_, _) -> contains_secret_type type_) params
        || contains_secret_type return_type
    | Check_types.TFunGeneric generic ->
        List.exists
          (fun (_, type_, _) -> contains_secret_type type_)
          generic.generic_named_params
        || contains_secret_type generic.generic_return
    | _ -> false
  in
  if List.mem "show" derive_payload then (
    let secret =
      match Check_attributes.attribute "data" attributes with
      | Some attribute -> List.mem "secret" attribute.payload
      | None -> false
    in
    if secret then
      Check_error.fail ~code:"E_DERIVE_SECRET"
        ~message:
          ("derive(show) on secret type `" ^ type_name
         ^ "` would leak secret data")
        ();
    List.iter
      (fun field_ty ->
        if contains_secret_type field_ty then
          Check_error.fail ~code:"E_DERIVE_SECRET"
            ~message:
              ("derive(show) on type `" ^ type_name
             ^ "` would leak a secret field type")
            ())
      field_tys);
  if List.mem "eq" derive_payload then
    List.iter
      (fun field_ty ->
        if contains_rejecting_for_eq field_ty then
          Check_error.fail ~code:"E_DERIVE"
            ~message:
              ("derive(eq) on type `" ^ type_name
             ^ "` requires Eq field types (no functions or exn)")
            ())
      field_tys

let complete_type_defs registry module_name (module_ : Ast.module_) aliases =
  List.iter
    (fun item ->
      match item with
      | Ast.Record record ->
          let qualified_name =
            Check_registry.qualified module_name record.name
          in
          check_duplicate_names ~code:"E_TYPE_PARAM" ~kind:"type parameter"
            record.type_params;
          let type_params =
            record.type_params
            @ Check_registry.inferred_decl_lifetime_params record.type_params
                (List.map
                   (fun (field : Ast.field) -> field.type_expr)
                   record.fields)
          in
          let vars = scheme_vars type_params in
          let type_env = scheme_env type_params vars in
          let fields =
            List.map
              (fun (field : Ast.field) ->
                check_known_with_params registry module_name aliases type_params
                  field.type_expr;
                {
                  Check_patterns.field_name = field.name;
                  field_type =
                    type_of_with_params registry module_name aliases type_env
                      field.type_expr;
                  field_default = field.default;
                })
              record.fields
          in
          check_duplicate_names ~code:"E_TYPE_CONSTRUCTOR_FIELD_DUPLICATE"
            ~kind:"field"
            (List.map (fun field -> field.Check_patterns.field_name) fields);
          validate_type_derive registry record.name record.attributes
            (List.map (fun field -> field.Check_patterns.field_type) fields);
          let type_info =
            Hashtbl.find registry.Check_registry.types qualified_name
          in
          Hashtbl.replace registry.Check_registry.types qualified_name
            { type_info with kind = Check_patterns.RecordType fields }
      | Ast.Enum enum -> (
          let qualified_name = Check_registry.qualified module_name enum.name in
          check_duplicate_names ~code:"E_TYPE_PARAM" ~kind:"type parameter"
            enum.type_params;
          let type_info =
            Hashtbl.find registry.Check_registry.types qualified_name
          in
          let type_params =
            enum.type_params
            @ Check_registry.inferred_decl_lifetime_params enum.type_params
                (List.concat_map
                   (fun (case : Ast.enum_case) -> case.payload)
                   enum.cases)
          in
          let vars = scheme_vars type_params in
          let type_env = scheme_env type_params vars in
          let cases =
            List.map
              (fun (case : Ast.enum_case) ->
                List.iter
                  (check_known_with_params registry module_name aliases
                     type_params)
                  case.payload;
                if
                  case.payload_names <> []
                  && List.length case.payload_names <> List.length case.payload
                then
                  Check_error.fail ~code:"E_MATCH_PATTERN_FIELD"
                    ~message:
                      "named enum payload fields must name every payload value"
                    ();
                check_duplicate_names ~code:"E_TYPE_CONSTRUCTOR_FIELD_DUPLICATE"
                  ~kind:"payload" case.payload_names;
                {
                  Check_patterns.enum_case_name = case.name;
                  enum_payload =
                    List.map
                      (type_of_with_params registry module_name aliases type_env)
                      case.payload;
                  enum_payload_names = case.payload_names;
                })
              enum.cases
          in
          check_duplicate_names ~code:"E_EXPOSE_DUPLICATE" ~kind:"constructor"
            (List.map (fun case -> case.Check_patterns.enum_case_name) cases);
          validate_type_derive registry enum.name enum.attributes
            (List.concat_map
               (fun case -> case.Check_patterns.enum_payload)
               cases);
          match type_info.kind with
          | _ ->
              Hashtbl.replace registry.Check_registry.types qualified_name
                { type_info with kind = Check_patterns.EnumType cases })
      | Ast.TypeAlias type_alias ->
          let type_params =
            type_alias.type_params
            @ Check_registry.inferred_decl_lifetime_params
                type_alias.type_params [ type_alias.target ]
          in
          check_known_with_params registry module_name aliases type_params
            type_alias.target;
          let vars = scheme_vars type_params in
          let type_env = scheme_env type_params vars in
          let _expanded =
            type_of_with_params registry module_name aliases type_env
              type_alias.target
          in
          ()
      | Ast.Exception exception_ ->
          check_duplicate_names ~code:"E_TYPE_PARAM" ~kind:"type parameter"
            exception_.type_params;
          let type_params =
            exception_.type_params
            @ Check_registry.inferred_decl_lifetime_params
                exception_.type_params exception_.payload
          in
          let vars = scheme_vars type_params in
          let type_env = scheme_env type_params vars in
          List.iter
            (check_known_with_params registry module_name aliases type_params)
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
            Check_error.fail ~code:"E_MATCH_PATTERN_FIELD"
              ~message:
                "named exception payload fields must name every payload value"
              ();
          let constructor_name =
            Check_registry.qualified module_name exception_.name
          in
          Hashtbl.replace registry.Check_registry.exception_payloads
            constructor_name payload;
          Hashtbl.replace registry.Check_registry.exception_payload_names
            constructor_name payload_names;
          Hashtbl.replace registry.Check_registry.exception_type_params
            constructor_name exception_.type_params
      | _ -> ())
    module_.items

let check_item_attributes = Check_registration.check_item_attributes
let known_type_constraints = Check_registration.known_type_constraints
let canonical_type_constraint = Check_registration.canonical_type_constraint

(* Resolve and validate `where`/bracket constraints declared on record
   and enum type parameters. Runs after trait registration (so user
   traits and import aliases are known): canonicalizes constraint
   names, checks parameters/duplicates/kinds and argument arity,
   resolves constraint arguments, and stores the result on the type
   info for constructor/signature enforcement. A second phase then
   propagates: field/payload types instantiating a constrained type
   must themselves satisfy its constraints (concretely, or through
   the enclosing type's own constraints for type parameters). *)
let validate_type_param_constraints registry modules =
  let resolve module_name aliases type_params raw_constraints raw_args =
    let merged =
      List.fold_left
        (fun accumulated (param, names) ->
          let names =
            List.map
              (canonical_type_constraint registry module_name aliases)
              names
          in
          match List.assoc_opt param accumulated with
          | Some existing ->
              List.remove_assoc param accumulated
              @ [ (param, existing @ names) ]
          | None -> accumulated @ [ (param, names) ])
        [] raw_constraints
    in
    List.iter
      (fun (type_param, constraints) ->
        if not (List.mem type_param type_params) then
          Check_error.fail ~code:"E_TYPE_CONSTRAINT"
            ~message:
              ("constraint on unknown type parameter `" ^ type_param ^ "`")
            ();
        check_duplicate_names ~code:"E_TYPE_CONSTRAINT" ~kind:"type constraint"
          constraints;
        List.iter
          (fun constraint_name ->
            if
              not
                (List.mem constraint_name known_type_constraints
                || Hashtbl.mem registry.Check_registry.traits constraint_name)
            then
              Check_error.fail ~code:"E_TYPE_CONSTRAINT"
                ~message:
                  ("unknown type constraint `" ^ constraint_name ^ "`; known: "
                  ^ String.concat ", "
                      (known_type_constraints
                      @ List.map
                          (fun (_, trait) ->
                            trait.Check_registry.trait_short_name)
                          (Hashtbl.fold
                             (fun key trait accumulated ->
                               (key, trait) :: accumulated)
                             registry.Check_registry.traits [])))
                ())
          constraints)
      merged;
    let vars = scheme_vars type_params in
    let type_env = scheme_env type_params vars in
    let resolved_args =
      List.map
        (fun (type_param, constraint_name, type_args) ->
          if not (List.mem type_param type_params) then
            Check_error.fail ~code:"E_TYPE_CONSTRAINT"
              ~message:
                ("constraint on unknown type parameter `" ^ type_param ^ "`")
              ();
          let constraint_name =
            canonical_type_constraint registry module_name aliases
              constraint_name
          in
          let checked_args =
            List.map
              (fun type_expr ->
                check_known_with_params registry module_name aliases type_params
                  type_expr;
                type_of_with_params registry module_name aliases type_env
                  type_expr)
              type_args
          in
          let expected_type_args =
            if List.mem constraint_name known_type_constraints then 0
            else
              match
                Hashtbl.find_opt registry.Check_registry.traits constraint_name
              with
              | Some trait -> List.length trait.trait_type_params
              | None -> 0
          in
          let actual_type_args = List.length checked_args in
          if expected_type_args <> actual_type_args then
            Check_error.fail ~code:"E_TYPE_ARITY"
              ~message:
                ("constraint `" ^ constraint_name ^ "` expects "
                ^ string_of_int expected_type_args
                ^ " type argument(s), got "
                ^ string_of_int actual_type_args)
              ();
          (type_param, constraint_name, checked_args))
        raw_args
    in
    (merged, resolved_args)
  in
  let visit (module_name, (module_ : Ast.module_), aliases) action =
    List.iter
      (fun item ->
        match item with
        | Ast.Record record ->
            action module_name aliases record.type_params
              record.type_param_constraints record.type_param_constraint_args
              (Check_registry.qualified module_name record.name)
        | Ast.Enum enum ->
            action module_name aliases enum.type_params
              enum.type_param_constraints enum.type_param_constraint_args
              (Check_registry.qualified module_name enum.name)
        | _ -> ())
      module_.items
  in
  List.iter
    (fun entry ->
      visit entry
        (fun
          module_name
          aliases
          type_params
          raw_constraints
          raw_args
          qualified_name
        ->
          let merged, resolved_args =
            resolve module_name aliases type_params raw_constraints raw_args
          in
          match
            Hashtbl.find_opt registry.Check_registry.types qualified_name
          with
          | Some info ->
              Hashtbl.replace registry.Check_registry.types qualified_name
                {
                  info with
                  Check_patterns.type_param_constraints = merged;
                  type_param_constraint_args = resolved_args;
                }
          | None -> ()))
    modules;
  List.iter
    (fun (module_name, module_, aliases) ->
      visit (module_name, module_, aliases) (fun _ _ _ _ _ qualified_name ->
          match
            Hashtbl.find_opt registry.Check_registry.types qualified_name
          with
          | None -> ()
          | Some info ->
              let current =
                {
                  Check_registry.func_qualified_name = "";
                  func_short_name = "";
                  func_module = module_name;
                  func_type_params = info.type_params;
                  func_type_constraints = info.type_param_constraints;
                  func_type_constraint_args = info.type_param_constraint_args;
                  func_scheme_vars = [];
                  func_params = [];
                  func_return = Check_types.TError;
                  func_attributes = [];
                  func_caps = None;
                  func_effects = None;
                  func_privileges = None;
                  func_trust = [];
                  func_secret_return = false;
                  func_exposed = false;
                  func_extern = None;
                  func_lifetime_params = [];
                  func_lifetime_bounds = [];
                }
              in
              let field_tys =
                match info.kind with
                | Check_patterns.RecordType fields ->
                    List.map
                      (fun field -> field.Check_patterns.field_type)
                      fields
                | Check_patterns.EnumType cases ->
                    List.concat_map
                      (fun case -> case.Check_patterns.enum_payload)
                      cases
              in
              List.iter
                (Check_traits.check_named_type_constraints registry current)
                field_tys))
    modules

let register_traits registry modules aliases =
  let register_module_traits (module_name, _, _, (module_ : Ast.module_)) =
    List.iter
      (fun item ->
        match item with
        | Ast.Trait trait ->
            Check_attributes.check_duplicate_attributes trait.attributes;
            check_item_attributes trait.attributes;
            check_duplicate_names ~code:"E_TYPE_PARAM" ~kind:"trait method"
              (List.map
                 (fun (trait_method : Ast.trait_method_decl) ->
                   trait_method.name)
                 trait.methods);
            let associated_type_names =
              List.map
                (fun (decl : Ast.associated_type_decl) -> decl.name)
                trait.associated_types
            in
            check_duplicate_names ~code:"E_TYPE_PARAM" ~kind:"associated type"
              associated_type_names;
            if List.mem "Self" associated_type_names then
              Check_error.fail ~code:"E_TYPE_PARAM"
                ~message:
                  "associated type `Self` conflicts with checked receiver type \
                   `Self`"
                ();
            if
              List.exists
                (fun name -> List.mem name trait.type_params)
                associated_type_names
            then
              Check_error.fail ~code:"E_TYPE_PARAM"
                ~message:
                  "associated type name conflicts with trait type parameter" ();
            let trait_key = Check_registry.qualified module_name trait.name in
            if List.mem trait.name Check_traits.known_type_constraints then
              Check_error.fail ~code:"E_TRAIT_DUPLICATE"
                ~message:
                  ("trait name `" ^ trait.name
                 ^ "` conflicts with checked type constraint `" ^ trait.name
                 ^ "`")
                ();
            if Hashtbl.mem registry.Check_registry.traits trait_key then
              Check_error.fail ~code:"E_TRAIT_DUPLICATE"
                ~message:("duplicate trait `" ^ trait.name ^ "`")
                ();
            check_duplicate_names ~code:"E_TYPE_PARAM"
              ~kind:"trait type parameter" trait.type_params;
            if List.mem "Self" trait.type_params then
              Check_error.fail ~code:"E_TYPE_PARAM"
                ~message:
                  "trait type parameter `Self` conflicts with checked receiver \
                   type `Self`"
                ();
            let trait_type_params = trait.type_params in
            let self_var =
              match Check_types.fresh_named_var "Self" with
              | Check_types.TVar var -> var
              | _ -> failwith "fresh var"
            in
            let trait_vars = scheme_vars trait_type_params in
            let associated_names =
              List.map (fun name -> "Self::" ^ name) associated_type_names
            in
            let associated_vars = scheme_vars associated_names in
            let type_env =
              ("Self", Check_types.TVar self_var)
              :: scheme_env trait_type_params trait_vars
              @ scheme_env associated_names associated_vars
            in
            let methods =
              List.map
                (fun (trait_method : Ast.trait_method_decl) ->
                  let ( trait_method_lifetime_params,
                        trait_method_only_type_params ) =
                    List.partition
                      (fun name -> String.starts_with ~prefix:"'" name)
                      trait_method.type_params
                  in
                  check_duplicate_names ~code:"E_BORROW"
                    ~kind:"trait method lifetime parameter"
                    trait_method_lifetime_params;
                  check_duplicate_names ~code:"E_TYPE_PARAM"
                    ~kind:"type parameter" trait_method_only_type_params;
                  let signature_lifetimes =
                    Check_registry.inferred_lifetime_params
                      trait_method_lifetime_params
                      (List.map
                         (fun (param : Ast.parameter) -> param.type_expr)
                         trait_method.params
                      @
                      match trait_method.return_type with
                      | Some return_type -> [ return_type ]
                      | None -> [])
                      trait_method.type_param_constraints
                      trait_method.type_param_constraint_args
                  in
                  let trait_method_lifetime_params =
                    trait_method_lifetime_params @ signature_lifetimes
                    @ List.filter
                        (fun name ->
                          not
                            (List.mem name
                               (trait_method_lifetime_params
                              @ signature_lifetimes)))
                        (match trait_method.default_body with
                        | Some body ->
                            Check_registry.lifetime_names_of_statements body
                        | None -> [])
                  in
                  let effective_method_type_params =
                    trait_method_only_type_params @ trait_method_lifetime_params
                  in
                  let ( trait_method_lifetime_bounds,
                        method_type_param_constraints,
                        method_type_param_constraint_args ) =
                    Check_registry.extract_lifetime_bounds
                      trait_method_lifetime_params
                      trait_method.type_param_constraints
                      trait_method.type_param_constraint_args
                  in
                  if
                    List.exists
                      (fun type_param ->
                        type_param = "Self"
                        || List.mem type_param trait_type_params
                        || List.mem ("Self::" ^ type_param) associated_names)
                      trait_method.type_params
                  then
                    Check_error.fail ~code:"E_TYPE_PARAM"
                      ~message:
                        "trait method type parameter conflicts with \
                         trait                          type parameters, \
                         `Self` or associated types"
                      ();
                  let method_env =
                    scheme_env effective_method_type_params
                      (scheme_vars effective_method_type_params)
                    @ type_env
                  in
                  let check_method_type type_expr =
                    Check_resolve.check_type_known_with_params module_name
                      aliases registry
                      (("Self" :: trait_type_params)
                      @ associated_names @ effective_method_type_params)
                      type_expr;
                    Check_resolve.type_of_with_params module_name aliases
                      registry method_env type_expr
                  in
                  check_duplicate_names ~code:"E_TYPE_PARAM" ~kind:"parameter"
                    (List.map
                       (fun (param : Ast.parameter) -> param.name)
                       trait_method.params);
                  (match trait_method.params with
                  | [] ->
                      Check_error.fail ~code:"E_TRAIT_METHOD"
                        ~message:
                          ("trait method `" ^ trait_method.name
                         ^ "` requires first parameter type `Self`")
                        ()
                  | first_param :: _ -> (
                      match first_param.type_expr with
                      | Ast.Named "Self" -> ()
                      | _ ->
                          Check_error.fail ~code:"E_TRAIT_METHOD"
                            ~message:
                              ("trait method `" ^ trait_method.name
                             ^ "` first parameter must have type `Self`")
                            ()));
                  let trait_method_type_constraints =
                    List.map
                      (fun (type_param, constraints) ->
                        if not (List.mem type_param trait_method.type_params)
                        then
                          Check_error.fail ~code:"E_TYPE_CONSTRAINT"
                            ~message:
                              ("constraint on unknown type parameter `"
                             ^ type_param ^ "`")
                            ();
                        check_duplicate_names ~code:"E_TYPE_CONSTRAINT"
                          ~kind:"type constraint" constraints;
                        let constraints =
                          List.map
                            (canonical_type_constraint registry module_name
                               aliases)
                            constraints
                        in
                        List.iter
                          (fun constraint_name ->
                            if
                              not
                                (List.mem constraint_name
                                   Check_traits.known_type_constraints
                                || Hashtbl.mem registry.Check_registry.traits
                                     constraint_name)
                            then
                              Check_error.fail ~code:"E_TYPE_CONSTRAINT"
                                ~message:
                                  ("unknown type constraint `" ^ constraint_name
                                 ^ "`")
                                ())
                          constraints;
                        (type_param, constraints))
                      method_type_param_constraints
                  in
                  let trait_method_type_constraint_args =
                    List.map
                      (fun (type_param, constraint_name, arg_exprs) ->
                        let constraint_name =
                          canonical_type_constraint registry module_name aliases
                            constraint_name
                        in
                        if
                          not
                            (List.mem constraint_name
                               Check_traits.known_type_constraints
                            || Hashtbl.mem registry.Check_registry.traits
                                 constraint_name)
                        then
                          Check_error.fail ~code:"E_TYPE_CONSTRAINT"
                            ~message:
                              ("unknown type constraint `" ^ constraint_name
                             ^ "`")
                            ();
                        List.iter
                          (fun arg_ty ->
                            let rec contains_forbidden_var ty =
                              match Check_types.prune ty with
                              | Check_types.TVar var ->
                                  var.name = "Self"
                                  || List.mem var.name trait_type_params
                                  || String.starts_with ~prefix:"Self::"
                                       var.name
                              | Check_types.TList item
                              | Check_types.TOption item ->
                                  contains_forbidden_var item
                              | Check_types.TTuple items
                              | Check_types.TNamed (_, items) ->
                                  List.exists contains_forbidden_var items
                              | Check_types.TResult (ok, error) ->
                                  contains_forbidden_var ok
                                  || contains_forbidden_var error
                              | Check_types.TFun (params, return_type) ->
                                  List.exists contains_forbidden_var params
                                  || contains_forbidden_var return_type
                              | Check_types.TFunNamed (params, return_type) ->
                                  List.exists contains_forbidden_var
                                    (List.map (fun (_, t, _) -> t) params)
                                  || contains_forbidden_var return_type
                              | _ -> false
                            in
                            if contains_forbidden_var arg_ty then
                              Check_error.fail ~code:"E_TYPE_CONSTRAINT"
                                ~message:
                                  "trait method constraint arguments \
                                   cannot                                    \
                                   mention `Self` or trait type parameters"
                                ())
                          (List.map check_method_type arg_exprs);
                        ( type_param,
                          constraint_name,
                          List.map check_method_type arg_exprs ))
                      method_type_param_constraint_args
                  in
                  {
                    Check_registry.trait_method_name = trait_method.name;
                    trait_method_type_params = effective_method_type_params;
                    trait_method_lifetime_params;
                    trait_method_lifetime_bounds;
                    trait_method_type_constraints;
                    trait_method_type_constraint_args;
                    trait_method_params =
                      List.map
                        (fun (param : Ast.parameter) ->
                          (param.name, check_method_type param.type_expr))
                        trait_method.params;
                    trait_method_return =
                      (match trait_method.return_type with
                      | None -> Check_types.TUnit
                      | Some type_expr -> check_method_type type_expr);
                    trait_method_default = trait_method.default_body;
                  })
                trait.methods
            in
            List.iter
              (fun type_expr ->
                List.iter
                  (fun (base, associated) ->
                    if
                      base = "Self"
                      && not (List.mem associated associated_type_names)
                    then
                      Check_error.fail ~code:"E_TYPE_UNKNOWN"
                        ~message:
                          ("unknown type projection `Self::" ^ associated ^ "`")
                        ())
                  (Check_types.type_expr_projections type_expr))
              (List.concat_map
                 (fun (trait_method : Ast.trait_method_decl) ->
                   List.map
                     (fun (param : Ast.parameter) -> param.type_expr)
                     trait_method.params
                   @
                   match trait_method.return_type with
                   | Some type_expr -> [ type_expr ]
                   | None -> [])
                 trait.methods
              @ List.filter_map
                  (fun (decl : Ast.associated_type_decl) -> decl.default)
                  trait.associated_types);
            Hashtbl.replace registry.Check_registry.traits trait_key
              {
                Check_registry.trait_qualified_name = trait_key;
                trait_short_name = trait.name;
                trait_type_params;
                trait_supertraits = [];
                trait_associated_types = associated_type_names;
                trait_associated_type_params =
                  List.map
                    (fun (decl : Ast.associated_type_decl) ->
                      (decl.name, decl.type_params))
                    trait.associated_types;
                trait_associated_defaults =
                  List.filter_map
                    (fun (decl : Ast.associated_type_decl) ->
                      check_duplicate_names ~code:"E_TYPE_PARAM"
                        ~kind:"associated type parameter" decl.type_params;
                      if
                        List.exists
                          (fun type_param ->
                            List.mem type_param trait_type_params)
                          decl.type_params
                      then
                        Check_error.fail ~code:"E_TYPE_PARAM"
                          ~message:
                            "associated type parameter conflicts with \
                             trait                              type parameter"
                          ();
                      match decl.default with
                      | None -> None
                      | Some type_expr ->
                          let assoc_env =
                            scheme_env decl.type_params
                              (scheme_vars decl.type_params)
                            @ type_env
                          in
                          Check_resolve.check_type_known_with_params module_name
                            aliases registry
                            (("Self" :: trait_type_params)
                            @ associated_names @ decl.type_params)
                            type_expr;
                          Some
                            ( decl.name,
                              Check_resolve.type_of_with_params module_name
                                aliases registry assoc_env type_expr ))
                    trait.associated_types;
                trait_methods = methods;
              }
        | _ -> ())
      module_.items
  in
  List.iter register_module_traits modules

(* Second trait pass: resolve supertrait declarations (`trait Sub
   extends Super[T]`) now that every trait shell is registered, and
   reject supertrait cycles. Supertrait type arguments resolve in the
   subtrait's own parameter environment (its type params, Self and its
   associated projections); substitution later is name-based, matching
   how trait method types were resolved in the first pass. *)
let resolve_supertraits registry modules aliases =
  List.iter
    (fun (module_name, _, _, (module_ : Ast.module_)) ->
      List.iter
        (fun item ->
          match item with
          | Ast.Trait trait -> (
              let trait_key = Check_registry.qualified module_name trait.name in
              match
                Hashtbl.find_opt registry.Check_registry.traits trait_key
              with
              | None -> ()
              | Some info ->
                  let associated_names =
                    List.map
                      (fun (decl : Ast.associated_type_decl) ->
                        "Self::" ^ decl.name)
                      trait.associated_types
                  in
                  let type_env =
                    ( "Self",
                      Check_types.TVar
                        (match Check_types.fresh_named_var "Self" with
                        | Check_types.TVar var -> var
                        | _ -> failwith "fresh var") )
                    :: scheme_env trait.type_params
                         (scheme_vars trait.type_params)
                    @ scheme_env associated_names (scheme_vars associated_names)
                  in
                  let resolve_one supertrait_expr =
                    let super_name, arg_exprs =
                      match supertrait_expr with
                      | Ast.Named name -> (name, [])
                      | Ast.Apply (name, args) -> (name, args)
                      | _ ->
                          Check_error.fail ~code:"E_TRAIT_SUPERTRAIT"
                            ~message:
                              "supertrait must be a trait name with optional \
                               type arguments"
                            ()
                    in
                    let super_key =
                      if Hashtbl.mem registry.Check_registry.traits super_name
                      then super_name
                      else
                        let from_alias table =
                          match Hashtbl.find_opt table super_name with
                          | Some target
                            when Hashtbl.mem registry.Check_registry.traits
                                   target ->
                              Some target
                          | _ -> None
                        in
                        match from_alias aliases.Check_types.names with
                        | Some target -> target
                        | None -> (
                            match from_alias aliases.Check_types.type_names with
                            | Some target -> target
                            | None ->
                                let relative_name =
                                  Check_registry.qualified module_name
                                    super_name
                                in
                                if
                                  Hashtbl.mem registry.Check_registry.traits
                                    relative_name
                                then relative_name
                                else
                                  Check_error.fail ~code:"E_TRAIT_UNKNOWN"
                                    ~message:
                                      ("unknown supertrait `" ^ super_name ^ "`")
                                    ())
                    in
                    let super_trait =
                      Hashtbl.find registry.Check_registry.traits super_key
                    in
                    if
                      List.length arg_exprs
                      <> List.length super_trait.trait_type_params
                    then
                      Check_error.fail ~code:"E_TYPE_ARITY"
                        ~message:
                          ("supertrait `" ^ super_trait.trait_short_name
                         ^ "` expects "
                          ^ string_of_int
                              (List.length super_trait.trait_type_params)
                          ^ " type argument(s), got "
                          ^ string_of_int (List.length arg_exprs))
                        ();
                    List.iter
                      (Check_resolve.check_type_known_with_params module_name
                         aliases registry
                         (("Self" :: trait.type_params) @ associated_names))
                      arg_exprs;
                    let arg_types =
                      List.map
                        (Check_resolve.type_of_with_params module_name aliases
                           registry type_env)
                        arg_exprs
                    in
                    (super_key, arg_types)
                  in
                  let supertraits = List.map resolve_one trait.supertraits in
                  Hashtbl.replace registry.Check_registry.traits trait_key
                    { info with trait_supertraits = supertraits })
          | _ -> ())
        module_.items)
    modules;
  (* Cycle detection over the trait graph (keys only). *)
  let state : (string, int) Hashtbl.t = Hashtbl.create 16 in
  (* 0 = unvisited (absent), 1 = visiting, 2 = done *)
  let rec visit key =
    match Hashtbl.find_opt state key with
    | Some 2 -> ()
    | Some 1 ->
        Check_error.fail ~code:"E_TRAIT_SUPERTRAIT_CYCLE"
          ~message:
            ("cyclic supertrait hierarchy involving `"
            ^ Check_pattern_util.constructor_short key
            ^ "`")
          ()
    | _ ->
        Hashtbl.replace state key 1;
        (match Hashtbl.find_opt registry.Check_registry.traits key with
        | Some trait ->
            List.iter
              (fun (super_key, _) -> visit super_key)
              trait.trait_supertraits
        | None -> ());
        Hashtbl.replace state key 2
  in
  Hashtbl.iter (fun key _ -> visit key) registry.Check_registry.traits

(* Every implementation of a subtrait must have a matching
   implementation of each transitive supertrait for the same target:
   supertrait arguments are substituted with the impl's trait type
   arguments, Self with the target type key, and Self::Assoc with the
   impl's associated types (rendered comparisons, as elsewhere). *)
let validate_supertrait_impls registry =
  let fake_ty name =
    Check_types.TVar { Check_types.id = -1; name; link = None }
  in
  Hashtbl.iter
    (fun trait_key impls ->
      match Hashtbl.find_opt registry.Check_registry.traits trait_key with
      | None -> ()
      | Some trait ->
          let groups =
            List.fold_left
              (fun accumulated impl ->
                let key =
                  ( impl.Check_registry.impl_type_key,
                    Check_traits.rendered_type_args
                      impl.Check_registry.impl_trait_type_args )
                in
                if List.mem_assoc key accumulated then accumulated
                else (key, impl) :: accumulated)
              [] impls
          in
          List.iter
            (fun ((type_key, _rendered), impl) ->
              let rec require visited super_key super_args =
                if List.mem (super_key, super_args) visited then ()
                else
                  let super_trait =
                    Hashtbl.find registry.Check_registry.traits super_key
                  in
                  let rendered_required =
                    Check_traits.rendered_type_args super_args
                  in
                  let present =
                    match
                      Hashtbl.find_opt registry.Check_registry.trait_impls
                        super_key
                    with
                    | None -> false
                    | Some super_impls ->
                        List.exists
                          (fun candidate ->
                            Check_traits.impl_covers candidate
                              impl.Check_registry.impl_target_type
                              rendered_required)
                          super_impls
                  in
                  if not present then
                    Check_error.fail ~code:"E_TRAIT_IMPL_MISSING_SUPERTRAIT"
                      ~message:
                        ("implementation of `" ^ trait.trait_short_name
                       ^ "` for type `" ^ type_key
                       ^ "` requires an implementation of supertrait `"
                       ^ super_trait.trait_short_name ^ rendered_required
                       ^ "` for the same type")
                      ();
                  List.iter
                    (fun (next_super_key, next_super_tys) ->
                      let replacements =
                        List.combine trait.trait_type_params
                          impl.Check_registry.impl_trait_type_args
                        @ [ ("Self", fake_ty type_key) ]
                        @ List.map
                            (fun (name, _, assoc_type) ->
                              ( "Self::" ^ name,
                                fake_ty (Check_traits.trait_type_key assoc_type)
                              ))
                            impl.Check_registry.impl_associated_types
                      in
                      let next_args =
                        List.map
                          (Check_types.substitute_type replacements)
                          next_super_tys
                      in
                      require
                        ((super_key, super_args) :: visited)
                        next_super_key next_args)
                    super_trait.trait_supertraits
              in
              List.iter
                (fun (super_key, super_tys) ->
                  let replacements =
                    List.combine trait.trait_type_params
                      impl.Check_registry.impl_trait_type_args
                    @ [ ("Self", fake_ty type_key) ]
                    @ List.map
                        (fun (name, _, assoc_type) ->
                          ( "Self::" ^ name,
                            fake_ty (Check_traits.trait_type_key assoc_type) ))
                        impl.Check_registry.impl_associated_types
                  in
                  let super_args =
                    List.map
                      (Check_types.substitute_type replacements)
                      super_tys
                  in
                  require [] super_key super_args)
                trait.trait_supertraits)
            groups)
    registry.Check_registry.trait_impls

let checked_impl_type module_name aliases registry type_expr =
  Check_resolve.check_type_known module_name aliases registry type_expr;
  Check_resolve.type_of module_name aliases registry type_expr

let checked_associated_type module_name aliases registry type_param_names
    type_expr =
  let vars = scheme_vars type_param_names in
  let type_env = scheme_env type_param_names vars in
  Check_resolve.check_type_known_with_params module_name aliases registry
    type_param_names type_expr;
  Check_resolve.type_of_with_params module_name aliases registry type_env
    type_expr

let impl_runtime_tag registry type_ =
  match Check_types.prune type_ with
  | Check_types.TUnit -> "P_UNIT"
  | Check_types.TBool -> "P_BOOL"
  | Check_types.TInt -> "P_INT"
  | Check_types.TFloat -> "P_FLOAT"
  | Check_types.TStr -> "P_STR"
  | Check_types.TBytes -> "P_BYTES"
  | Check_types.TList _ -> "P_LIST"
  | Check_types.TTuple _ -> "P_TUPLE"
  | Check_types.TNamed (name, _) -> (
      match Hashtbl.find_opt registry.Check_registry.types name with
      | Some type_info -> (
          match type_info.Check_patterns.kind with
          | Check_patterns.EnumType _ -> "P_ENUM"
          | _ -> "P_RECORD")
      | None -> "P_RECORD")
  | _ -> "P_UNIT"

let impl_runtime_name type_ =
  match Check_types.prune type_ with
  | Check_types.TNamed (name, _) -> Check_pattern_util.constructor_short name
  | Check_types.TStr -> ""
  | Check_types.TBytes -> ""
  | _ -> ""

let safe_component value =
  String.map
    (fun char ->
      match char with
      | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '_' -> char
      | _ -> '_')
    value

let find_trait_method (trait : Check_registry.trait_info) name =
  List.find_opt
    (fun (trait_method : Check_registry.trait_method_info) ->
      trait_method.trait_method_name = name)
    trait.trait_methods

let checked_type_to_ast = Check_types.checked_type_to_ast

(* Substitute trait-scope type names (Self, trait type parameters,
   Self::Assoc projections) in type expressions, expressions and
   statements: used to specialize a trait method default body for the
   concrete impl that omits the method. *)
let substitute_trait_type replacements type_expr =
  let lookup replacements key =
    List.find_opt (fun (name, _, _) -> name = key) replacements
  in
  let rec go replacements = function
    | Ast.Named name -> (
        match lookup replacements name with
        | Some (_, _, replacement) -> replacement
        | None -> Ast.Named name)
    | Ast.TypeProjection (base, associated, arguments) -> (
        let key = base ^ "::" ^ associated in
        match lookup replacements key with
        | Some (_, params, replacement) when params = [] && arguments = [] ->
            replacement
        | Some (_, params, replacement)
          when List.length params = List.length arguments && arguments <> [] ->
            let arg_replacements =
              List.map2 (fun param arg -> (param, [], arg)) params arguments
            in
            go (arg_replacements @ replacements) replacement
        | _ ->
            Ast.TypeProjection
              (base, associated, List.map (go replacements) arguments))
    | Ast.Apply (name, args) -> Ast.Apply (name, List.map (go replacements) args)
    | Ast.ListOf item -> Ast.ListOf (go replacements item)
    | Ast.OptionOf item -> Ast.OptionOf (go replacements item)
    | Ast.ResultOf (ok, error) ->
        Ast.ResultOf (go replacements ok, go replacements error)
    | Ast.TupleOf items -> Ast.TupleOf (List.map (go replacements) items)
    | Ast.FunctionOf (params, return_type) ->
        Ast.FunctionOf
          (List.map (go replacements) params, go replacements return_type)
    | other -> other
  in
  go replacements type_expr

let substitute_trait_exprs replacements =
  let rec go_expr = function
    | Ast.Closure closure ->
        Ast.Closure
          {
            closure with
            Ast.closure_params =
              List.map
                (fun (name, type_expr, default) ->
                  ( name,
                    substitute_trait_type replacements type_expr,
                    Option.map go_expr default ))
                closure.closure_params;
            Ast.closure_return =
              Option.map
                (substitute_trait_type replacements)
                closure.closure_return;
            Ast.closure_body = List.map go_stmt closure.closure_body;
          }
    | Ast.Call (callee, arguments) ->
        Ast.Call (go_expr callee, List.map go_argument arguments)
    | Ast.CallIndirect (callee, arguments) ->
        Ast.CallIndirect (go_expr callee, List.map go_argument arguments)
    | Ast.List items -> Ast.List (List.map go_expr items)
    | Ast.MapLiteral entries ->
        Ast.MapLiteral (List.map (fun (k, v) -> (go_expr k, go_expr v)) entries)
    | Ast.SetLiteral items -> Ast.SetLiteral (List.map go_expr items)
    | Ast.ArrayLiteral items -> Ast.ArrayLiteral (List.map go_expr items)
    | Ast.Tuple items -> Ast.Tuple (List.map go_expr items)
    | Ast.Binary (operator, left, right) ->
        Ast.Binary (operator, go_expr left, go_expr right)
    | Ast.Unary (operator, operand) -> Ast.Unary (operator, go_expr operand)
    | Ast.Conditional (condition, then_value, else_value) ->
        Ast.Conditional
          (go_expr condition, go_expr then_value, go_expr else_value)
    | Ast.Field (record, field) -> Ast.Field (go_expr record, field)
    | Ast.Index (collection, index) ->
        Ast.Index (go_expr collection, go_expr index)
    | Ast.Match (scrutinee, cases) ->
        Ast.Match (go_expr scrutinee, List.map go_case cases)
    | Ast.Try (body, cases) ->
        Ast.Try (List.map go_stmt body, List.map go_case cases)
    | Ast.TryFinally (body, cases, finalizer) ->
        Ast.TryFinally
          ( List.map go_stmt body,
            List.map go_case cases,
            List.map go_stmt finalizer )
    | Ast.Raise value -> Ast.Raise (go_expr value)
    | Ast.Propagate expr -> Ast.Propagate (go_expr expr)
    | Ast.FString parts ->
        Ast.FString
          (List.map
             (function
               | Ast.FLiteral _ as part -> part
               | Ast.FExpression expression ->
                   Ast.FExpression (go_expr expression))
             parts)
    | ( Ast.Literal _ | Ast.Variable _ | Ast.Constructor _
      | Ast.ConstructorValue _ ) as expression ->
        expression
  and go_argument (argument : Ast.argument) =
    { argument with Ast.value = go_expr argument.value }
  and go_case (case : Ast.case) =
    {
      case with
      Ast.guard = Option.map go_expr case.guard;
      Ast.body = List.map go_stmt case.body;
    }
  and go_stmt = function
    | Ast.Expr expression -> Ast.Expr (go_expr expression)
    | Ast.Let let_decl ->
        Ast.Let
          {
            let_decl with
            Ast.let_type =
              Option.map (substitute_trait_type replacements) let_decl.let_type;
            Ast.let_value = go_expr let_decl.let_value;
          }
    | Ast.Assign (name, value, span) -> Ast.Assign (name, go_expr value, span)
    | Ast.FieldAssign (name, field, value, span) ->
        Ast.FieldAssign (name, field, go_expr value, span)
    | Ast.NestedFieldAssign (name, path, value, span) ->
        Ast.NestedFieldAssign (name, path, go_expr value, span)
    | Ast.IndexAssign (name, index, value, span) ->
        Ast.IndexAssign (name, go_expr index, go_expr value, span)
    | Ast.Return (value, span) -> Ast.Return (Option.map go_expr value, span)
    | Ast.If if_stmt ->
        Ast.If
          {
            if_stmt with
            Ast.condition = go_expr if_stmt.condition;
            Ast.then_body = List.map go_stmt if_stmt.then_body;
            Ast.elifs =
              List.map
                (fun (condition, body) ->
                  (go_expr condition, List.map go_stmt body))
                if_stmt.elifs;
            Ast.else_body = Option.map (List.map go_stmt) if_stmt.else_body;
          }
    | Ast.While (condition, body, span) ->
        Ast.While (go_expr condition, List.map go_stmt body, span)
    | Ast.For (name, collection, body, span) ->
        Ast.For (name, go_expr collection, List.map go_stmt body, span)
    | Ast.With (capabilities, body, span) ->
        Ast.With
          ( List.map
              (fun (name, type_expr) ->
                (name, substitute_trait_type replacements type_expr))
              capabilities,
            List.map go_stmt body,
            span )
    | Ast.Borrow (name, mutable_, region, body, span) ->
        Ast.Borrow (name, mutable_, region, List.map go_stmt body, span)
    | Ast.SpawnScope (body, span) -> Ast.SpawnScope (List.map go_stmt body, span)
    | Ast.Select (cases, span) ->
        Ast.Select
          ( List.map
              (fun (case : Ast.select_case) ->
                {
                  case with
                  Ast.select_expr = Option.map go_expr case.Ast.select_expr;
                  Ast.select_body = List.map go_stmt case.Ast.select_body;
                })
              cases,
            span )
    | Ast.Errdefer body -> Ast.Errdefer (List.map go_stmt body)
    | Ast.Break -> Ast.Break
    | Ast.Continue -> Ast.Continue
  in
  (go_expr, go_stmt)

(* `async def name(params) -> ret:` desugars to a private body
   function `name__async_body` plus a wrapper `name` returning
   `future[ret]` that spawns a thunk calling the body. The
   wrapper carries the declaration's attributes (minus the async
   marker); the body function is attribute-free and invoked by
   the generated thunk. *)
let expand_async_defs modules =
  let has_async_marker attributes =
    List.exists
      (fun (attribute : Ast.attribute) -> attribute.Ast.name = "async")
      attributes
  in
  List.map
    (fun (module_name, module_path, module_source, (module_ : Ast.module_)) ->
      let items =
        List.concat_map
          (fun item ->
            match item with
            | Ast.Function func when has_async_marker func.attributes ->
                let impl_name = func.name ^ "__async_body" in
                let impl_func =
                  {
                    func with
                    Ast.name = impl_name;
                    Ast.attributes = [];
                    Ast.params =
                      List.map
                        (fun (param : Ast.parameter) ->
                          { param with Ast.default = None })
                        func.params;
                  }
                in
                let thunk =
                  {
                    Ast.closure_type_params = [];
                    closure_type_param_constraints = [];
                    closure_type_param_constraint_args = [];
                    closure_params = [];
                    closure_mutable_params = [];
                    closure_return = func.return_type;
                    closure_body =
                      [
                        Ast.Return
                          ( Some
                              (Ast.Call
                                 ( Ast.Variable impl_name,
                                   List.map
                                     (fun (param : Ast.parameter) ->
                                       {
                                         Ast.name = Some param.Ast.name;
                                         Ast.value = Ast.Variable param.Ast.name;
                                       })
                                     func.params )),
                            None );
                      ];
                    closure_captures = [];
                  }
                in
                let wrapper =
                  {
                    func with
                    Ast.attributes =
                      List.filter
                        (fun (attribute : Ast.attribute) ->
                          attribute.Ast.name <> "async")
                        func.attributes;
                    Ast.return_type =
                      (match func.return_type with
                      | Some return_type ->
                          Some (Ast.Apply ("future", [ return_type ]))
                      | None -> None);
                    Ast.body =
                      [
                        Ast.Return
                          ( Some
                              (Ast.Call
                                 ( Ast.Variable "spawn_value",
                                   [
                                     {
                                       Ast.name = None;
                                       Ast.value = Ast.Closure thunk;
                                     };
                                   ] )),
                            None );
                      ];
                  }
                in
                [ Ast.Function impl_func; Ast.Function wrapper ]
            | _ -> [ item ])
          module_.items
      in
      (module_name, module_path, module_source, { module_ with items }))
    modules

let expand_trait_impls registry ?strict modules =
  let strict = Option.value ~default:false strict in
  (* ADR 0006: in strict mode an impl whose trait and target type are
     both foreign to the implementing module is an orphan and is
     rejected; coherence alone does not make its provenance visible
     enough for a supply-chain profile. *)
  let module_key_of_qualified qname =
    let components =
      List.filter (fun c -> c <> "") (String.split_on_char ':' qname)
    in
    let rec init = function
      | [] -> []
      | [ _ ] -> []
      | head :: tail -> head :: init tail
    in
    String.concat "::" (init components)
  in
  let check_orphan ~strict ~impl_module_key ~trait_key ~target_type
      ~trait_short_name () =
    if strict then
      let trait_module_key = module_key_of_qualified trait_key in
      let target_module_key =
        match Check_types.prune target_type with
        | Check_types.TNamed (type_name, _) -> (
            match Hashtbl.find_opt registry.Check_registry.types type_name with
            | Some info ->
                Some (Check_registry.module_key info.Check_patterns.type_module)
            | None -> None)
        | _ -> None
      in
      if
        trait_module_key <> impl_module_key
        && target_module_key <> Some impl_module_key
      then
        Check_error.fail ~code:"E_TRAIT_ORPHAN"
          ~message:
            ("strict mode: orphan implementation of `" ^ trait_short_name
           ^ "` in module `" ^ impl_module_key
           ^ "` (neither the trait nor the target type is defined there); move \
              the impl to the trait's or the type's module")
          ()
  in
  let expand_module
      (module_name, module_path, module_source, (module_ : Ast.module_)) =
    let aliases = Check_types.aliases () in
    List.iter
      (fun item ->
        match item with
        | Ast.Import import_ ->
            let target_module = Check_registry.module_key import_.module_name in
            let alias =
              match import_.alias with
              | Some name -> name
              | None -> import_.name
            in
            let target_name = target_module ^ "::" ^ import_.name in
            Hashtbl.replace aliases.Check_types.names alias target_name;
            Hashtbl.replace aliases.Check_types.type_names alias target_name
        | _ -> ())
      module_.items;
    let generated_items =
      List.filter_map
        (fun item ->
          match item with
          | Ast.TraitImpl impl ->
              Check_attributes.check_duplicate_attributes impl.attributes;
              check_item_attributes impl.attributes;
              let trait_key =
                if Hashtbl.mem registry.Check_registry.traits impl.trait_name
                then impl.trait_name
                else
                  let from_alias table =
                    match Hashtbl.find_opt table impl.trait_name with
                    | Some target
                      when Hashtbl.mem registry.Check_registry.traits target ->
                        Some target
                    | _ -> None
                  in
                  match from_alias aliases.Check_types.names with
                  | Some target -> target
                  | None -> (
                      match from_alias aliases.Check_types.type_names with
                      | Some target -> target
                      | None ->
                          let relative_name =
                            Check_registry.qualified module_name impl.trait_name
                          in
                          if
                            Hashtbl.mem registry.Check_registry.traits
                              relative_name
                          then relative_name
                          else impl.trait_name)
              in
              if not (Hashtbl.mem registry.Check_registry.traits trait_key) then
                Check_error.fail ~code:"E_TRAIT_UNKNOWN"
                  ~message:("unknown trait `" ^ impl.trait_name ^ "`")
                  ();
              let trait =
                Hashtbl.find registry.Check_registry.traits trait_key
              in
              (* Generic impls declare their type parameters with an
                 explicit binder (`impl[T] Render[T] for Box[T]:`);
                 unbound names in the target/trait arguments are
                 unknown-type errors. *)
              let impl_type_params = impl.type_params in
              (* Lifetime parameters in the impl binder follow the
                 same rules as in `def`/`fn` binders: duplicates are
                 E_BORROW, type constraints on a lifetime are
                 E_BORROW, and `'a: 'b` bounds are partitioned out
                 into impl_lifetime_bounds. The unified name list is
                 kept for target resolution, matching and contracts
                 (records render lifetimes in type_params too). *)
              let is_lifetime_name name = String.starts_with ~prefix:"'" name in
              let impl_lifetime_params =
                List.filter is_lifetime_name impl_type_params
              in
              check_duplicate_names ~code:"E_BORROW"
                ~kind:"impl lifetime parameter" impl_lifetime_params;
              check_duplicate_names ~code:"E_TYPE_PARAM"
                ~kind:"impl type parameter"
                (List.filter
                   (fun name -> not (is_lifetime_name name))
                   impl_type_params);
              let impl_inferred_lifetimes =
                Check_registry.inferred_lifetime_params ~include_atoms:true
                  impl_lifetime_params
                  (impl.target :: impl.trait_type_args)
                  impl.type_param_constraints impl.type_param_constraint_args
              in
              let impl_lifetime_params =
                impl_lifetime_params @ impl_inferred_lifetimes
              in
              let impl_type_params =
                impl_type_params @ impl_inferred_lifetimes
              in
              let ( impl_lifetime_bounds,
                    impl_simple_constraints,
                    impl_constraint_args ) =
                Check_registry.extract_lifetime_bounds impl_lifetime_params
                  impl.type_param_constraints impl.type_param_constraint_args
              in
              let impl_vars = scheme_vars impl_type_params in
              let impl_env = scheme_env impl_type_params impl_vars in
              let method_type_params =
                impl_type_params @ [ "Self" ] @ trait.trait_type_params
                @ List.map
                    (fun name -> "Self::" ^ name)
                    trait.trait_associated_types
              in
              Check_resolve.check_type_known_with_params module_name aliases
                registry impl_type_params impl.target;
              let target_type =
                Check_resolve.type_of_with_params module_name aliases registry
                  impl_env impl.target
              in
              let checked_trait_type_args =
                List.map
                  (fun type_expr ->
                    Check_resolve.check_type_known_with_params module_name
                      aliases registry impl_type_params type_expr;
                    Check_resolve.type_of_with_params module_name aliases
                      registry impl_env type_expr)
                  impl.trait_type_args
              in
              let expected_type_args = List.length trait.trait_type_params in
              let actual_type_args = List.length checked_trait_type_args in
              if expected_type_args <> actual_type_args then
                Check_error.fail ~code:"E_TYPE_ARITY"
                  ~message:
                    ("trait `" ^ trait.trait_short_name ^ "` expects "
                    ^ string_of_int expected_type_args
                    ^ " type argument(s), got "
                    ^ string_of_int actual_type_args)
                  ();
              (* Impl parameter constraints are applicability
                 conditions checked at selection time: resolved here
                 in the impl parameter environment (plus Self and
                 trait arguments) and stored on the impl entry. *)
              let constraint_env =
                impl_env
                @ [ ("Self", target_type) ]
                @ List.combine trait.trait_type_params checked_trait_type_args
              in
              let impl_constraints =
                List.map
                  (fun (type_param, constraint_name, type_args) ->
                    if not (List.mem type_param impl_type_params) then
                      Check_error.fail ~code:"E_TYPE_CONSTRAINT"
                        ~message:
                          ("constraint on unknown type parameter `" ^ type_param
                         ^ "`")
                        ();
                    let constraint_name =
                      canonical_type_constraint registry module_name aliases
                        constraint_name
                    in
                    if
                      not
                        (List.mem constraint_name
                           Check_traits.known_type_constraints
                        || Hashtbl.mem registry.Check_registry.traits
                             constraint_name)
                    then
                      Check_error.fail ~code:"E_TYPE_CONSTRAINT"
                        ~message:
                          ("unknown type constraint `" ^ constraint_name
                         ^ "` in impl header")
                        ();
                    let checked_args =
                      List.map
                        (fun type_expr ->
                          Check_resolve.check_type_known_with_params module_name
                            aliases registry
                            (impl_type_params @ [ "Self" ]
                           @ trait.trait_type_params)
                            type_expr;
                          Check_resolve.type_of_with_params module_name aliases
                            registry constraint_env type_expr)
                        type_args
                    in
                    let expected_constraint_args =
                      if
                        List.mem constraint_name
                          Check_traits.known_type_constraints
                      then 0
                      else
                        match
                          Hashtbl.find_opt registry.Check_registry.traits
                            constraint_name
                        with
                        | Some constraint_trait ->
                            List.length constraint_trait.trait_type_params
                        | None -> 0
                    in
                    if List.length checked_args <> expected_constraint_args then
                      Check_error.fail ~code:"E_TYPE_ARITY"
                        ~message:
                          ("constraint `" ^ constraint_name ^ "` expects "
                          ^ string_of_int expected_constraint_args
                          ^ " type argument(s), got "
                          ^ string_of_int (List.length checked_args))
                        ();
                    (type_param, constraint_name, checked_args))
                  impl_constraint_args
              in
              List.iter
                (fun (type_param, constraints) ->
                  if not (List.mem type_param impl_type_params) then
                    Check_error.fail ~code:"E_TYPE_CONSTRAINT"
                      ~message:
                        ("constraint on unknown type parameter `" ^ type_param
                       ^ "`")
                      ();
                  check_duplicate_names ~code:"E_TYPE_CONSTRAINT"
                    ~kind:"impl constraint" constraints)
                impl_simple_constraints;
              (match Check_types.prune target_type with
              | Check_types.TFun _ | Check_types.TFunNamed _
              | Check_types.TOption _ | Check_types.TResult _
              | Check_types.TNamed ("exn", _)
              | Check_types.TError ->
                  Check_error.fail ~code:"E_TRAIT_IMPL_TARGET"
                    ~message:
                      "trait implementations require checked concrete target \
                       types"
                    ()
              | _ -> ());
              (match Check_types.prune target_type with
              | Check_types.TVar _ ->
                  Check_error.fail ~code:"E_TRAIT_IMPL_TARGET"
                    ~message:
                      "trait implementation target cannot be a bare type \
                       parameter"
                    ()
              | _ -> ());
              let type_key = Check_traits.trait_type_key target_type in
              let rendered_trait_type_args =
                Check_traits.rendered_type_args checked_trait_type_args
              in
              (* Duplicate detection canonicalizes bound parameter
                 names (alpha-equivalence): `Box[T]` and `Box[U]`
                 generic impls of the same trait are duplicates,
                 while a concrete `Box[int]` impl coexists with
                 them as a specialization. *)
              let canonical_rendered params tys =
                let replacements =
                  List.mapi
                    (fun index name ->
                      ( name,
                        Check_types.TVar
                          {
                            Check_types.id = -1;
                            name = "#" ^ string_of_int index;
                            link = None;
                          } ))
                    params
                in
                Check_traits.rendered_type_args
                  (List.map (Check_types.substitute_type replacements) tys)
              in
              let canonical_target =
                canonical_rendered impl_type_params [ target_type ]
              in
              let canonical_args =
                canonical_rendered impl_type_params checked_trait_type_args
              in
              let current_impls =
                match
                  Hashtbl.find_opt registry.Check_registry.trait_impls trait_key
                with
                | Some impls -> impls
                | None -> []
              in
              if
                List.exists
                  (fun existing ->
                    canonical_rendered existing.Check_registry.impl_type_params
                      [ existing.Check_registry.impl_target_type ]
                    = canonical_target
                    && canonical_rendered
                         existing.Check_registry.impl_type_params
                         existing.Check_registry.impl_trait_type_args
                       = canonical_args)
                  current_impls
              then
                Check_error.fail ~code:"E_TRAIT_IMPL_DUPLICATE"
                  ~message:
                    ("duplicate implementation of `" ^ trait.trait_short_name
                   ^ rendered_trait_type_args ^ "` for `" ^ type_key ^ "`")
                  ();
              check_orphan ~strict
                ~impl_module_key:(Check_registry.module_key module_name)
                ~trait_key ~target_type ~trait_short_name:trait.trait_short_name
                ();
              check_duplicate_names ~code:"E_TRAIT_METHOD"
                ~kind:"implementation method"
                (List.map
                   (fun (func : Ast.function_decl) -> func.name)
                   impl.methods);
              if
                List.exists
                  (fun (func : Ast.function_decl) ->
                    List.exists
                      (fun (attribute : Ast.attribute) ->
                        attribute.Ast.name = "async")
                      func.attributes)
                  impl.methods
              then
                Check_error.fail ~code:"E_ASYNC"
                  ~message:
                    "async def is not supported for trait implementation \
                     methods"
                  ();
              check_duplicate_names ~code:"E_TRAIT_ASSOC_DUPLICATE"
                ~kind:"associated type"
                (List.map (fun (name, _, _) -> name) impl.associated_types);
              List.iter
                (fun required ->
                  match
                    List.find_opt
                      (fun (name, _, _) -> name = required)
                      impl.associated_types
                  with
                  | Some _ -> ()
                  | None -> (
                      match
                        List.assoc_opt required trait.trait_associated_defaults
                      with
                      | Some _ -> ()
                      | None ->
                          Check_error.fail ~code:"E_TRAIT_ASSOC_MISSING"
                            ~message:
                              ("missing associated type `" ^ required
                             ^ "` for trait `" ^ trait.trait_short_name ^ "`")
                            ()))
                trait.trait_associated_types;
              List.iter
                (fun (name, _, _) ->
                  if not (List.mem name trait.trait_associated_types) then
                    Check_error.fail ~code:"E_TRAIT_ASSOC_UNKNOWN"
                      ~message:
                        ("unknown associated type `" ^ name ^ "` for trait `"
                       ^ trait.trait_short_name ^ "`")
                      ())
                impl.associated_types;
              let base_replacements =
                [ ("Self", target_type) ]
                @ List.combine trait.trait_type_params checked_trait_type_args
              in
              let impl_checked_associated_types =
                List.map
                  (fun (name, assoc_params, type_expr) ->
                    let expected_params =
                      match
                        List.assoc_opt name trait.trait_associated_type_params
                      with
                      | Some params -> params
                      | None -> []
                    in
                    if assoc_params <> expected_params then
                      Check_error.fail ~code:"E_TRAIT_ASSOC_PARAMS"
                        ~message:
                          ("associated type `" ^ name
                         ^ "` expects type parameters ["
                          ^ String.concat ", " expected_params
                          ^ "], got ["
                          ^ String.concat ", " assoc_params
                          ^ "]")
                        ();
                    let checked =
                      checked_associated_type module_name aliases registry
                        (impl_type_params
                        @ ("Self" :: trait.trait_type_params)
                        @ assoc_params)
                        type_expr
                    in
                    ( name,
                      assoc_params,
                      Check_types.substitute_type base_replacements checked ))
                  impl.associated_types
              in
              (* Associated types the impl omits fall back to the
                 trait's defaults, substituted with the impl's target,
                 trait arguments and provided associated types. *)
              let checked_associated_types =
                impl_checked_associated_types
                @ List.filter_map
                    (fun required ->
                      if
                        List.exists
                          (fun (name, _, _) -> name = required)
                          impl.associated_types
                      then None
                      else
                        match
                          List.assoc_opt required
                            trait.trait_associated_defaults
                        with
                        | None -> None
                        | Some default_type ->
                            let replacements =
                              base_replacements
                              @ List.filter_map
                                  (fun (name, assoc_params, type_) ->
                                    if assoc_params = [] then
                                      Some ("Self::" ^ name, type_)
                                    else None)
                                  impl_checked_associated_types
                            in
                            let assoc_params =
                              match
                                List.assoc_opt required
                                  trait.trait_associated_type_params
                              with
                              | Some params -> params
                              | None -> []
                            in
                            Some
                              ( required,
                                assoc_params,
                                Check_types.substitute_type replacements
                                  default_type ))
                    trait.trait_associated_types
              in
              let impl_replacements =
                base_replacements
                @ List.filter_map
                    (fun (name, assoc_params, type_) ->
                      if assoc_params = [] then Some ("Self::" ^ name, type_)
                      else None)
                    checked_associated_types
              in
              List.iter
                (fun (func : Ast.function_decl) ->
                  match find_trait_method trait func.name with
                  | None ->
                      Check_error.fail ~code:"E_TRAIT_METHOD"
                        ~message:
                          ("unknown method `" ^ func.name ^ "` for trait `"
                         ^ trait.trait_short_name ^ "`")
                        ()
                  | Some _ -> ())
                impl.methods;
              let generated_functions = ref [] in
              let registered_entries = ref [] in
              List.iter
                (fun (trait_method : Check_registry.trait_method_info) ->
                  let implemented =
                    match
                      List.find_opt
                        (fun (func : Ast.function_decl) ->
                          func.name = trait_method.trait_method_name)
                        impl.methods
                    with
                    | Some func -> func
                    | None -> (
                        match trait_method.trait_method_default with
                        | None ->
                            Check_error.fail ~code:"E_TRAIT_METHOD_MISSING"
                              ~message:
                                ("missing implementation for method `"
                               ^ trait_method.trait_method_name ^ "` of trait `"
                               ^ trait.trait_short_name ^ "`")
                              ()
                        | Some default_body ->
                            let replacements =
                              ("Self", [], impl.target)
                              :: List.map2
                                   (fun param arg -> (param, [], arg))
                                   trait.trait_type_params impl.trait_type_args
                              @ List.map
                                  (fun (assoc_name, assoc_params, assoc_type) ->
                                    ( "Self::" ^ assoc_name,
                                      assoc_params,
                                      assoc_type ))
                                  impl.associated_types
                            in
                            let _, substitute_stmt =
                              substitute_trait_exprs replacements
                            in
                            {
                              Ast.name = trait_method.trait_method_name;
                              type_params =
                                trait_method.trait_method_type_params;
                              type_param_constraints =
                                List.map
                                  (fun (source, target) -> (source, [ target ]))
                                  trait_method.trait_method_lifetime_bounds
                                @ trait_method.trait_method_type_constraints;
                              type_param_constraint_args =
                                List.map
                                  (fun (param, cname, tys) ->
                                    ( param,
                                      cname,
                                      List.map checked_type_to_ast tys ))
                                  trait_method.trait_method_type_constraint_args;
                              params =
                                List.map
                                  (fun (param_name, param_type) ->
                                    {
                                      Ast.name = param_name;
                                      type_expr = checked_type_to_ast param_type;
                                      default = None;
                                      span = None;
                                    })
                                  trait_method.trait_method_params;
                              return_type =
                                Some
                                  (checked_type_to_ast
                                     trait_method.trait_method_return);
                              attributes = [];
                              body = List.map substitute_stmt default_body;
                              span = None;
                            })
                  in
                  let implemented_effective_params =
                    let binder_lifetimes =
                      List.filter
                        (fun name -> String.starts_with ~prefix:"'" name)
                        implemented.type_params
                    in
                    let signature_lifetimes =
                      (* Bare atoms belonging to the impl header
                         binder (e.g. from the substituted target
                         type) are not method inference. *)
                      List.filter
                        (fun name -> not (List.mem name impl_lifetime_params))
                        (Check_registry.inferred_lifetime_params
                           binder_lifetimes
                           (List.map
                              (fun (param : Ast.parameter) -> param.type_expr)
                              implemented.params
                           @
                           match implemented.return_type with
                           | Some return_type -> [ return_type ]
                           | None -> [])
                           implemented.type_param_constraints
                           implemented.type_param_constraint_args)
                    in
                    let body_lifetimes =
                      List.filter
                        (fun name ->
                          not
                            (List.mem name
                               (binder_lifetimes @ signature_lifetimes)))
                        (Check_registry.lifetime_names_of_statements
                           implemented.body)
                    in
                    List.filter
                      (fun name -> not (String.starts_with ~prefix:"'" name))
                      implemented.type_params
                    @ binder_lifetimes @ signature_lifetimes @ body_lifetimes
                  in
                  if
                    implemented_effective_params
                    <> trait_method.trait_method_type_params
                  then
                    Check_error.fail ~code:"E_TRAIT_METHOD"
                      ~message:
                        ("implementation method `" ^ implemented.name
                       ^ "` type parameters must match the trait method type \
                          parameters")
                      ();
                  let implemented_lifetime_bounds, _, _ =
                    Check_registry.extract_lifetime_bounds
                      trait_method.trait_method_lifetime_params
                      implemented.type_param_constraints
                      implemented.type_param_constraint_args
                  in
                  List.iter
                    (fun (source, target) ->
                      if
                        not
                          (List.mem (source, target) implemented_lifetime_bounds)
                      then
                        Check_error.fail ~code:"E_TRAIT_METHOD"
                          ~message:
                            ("implementation method `" ^ implemented.name
                           ^ "` must declare lifetime bound `" ^ source ^ ": "
                           ^ target ^ "` from the trait method")
                          ())
                    trait_method.trait_method_lifetime_bounds;
                  if
                    List.exists
                      (fun (param : Ast.parameter) -> param.default <> None)
                      implemented.params
                  then
                    Check_error.fail ~code:"E_TRAIT_METHOD"
                      ~message:
                        "implementation method parameters cannot have defaults"
                      ();
                  if
                    List.length implemented.params
                    <> List.length trait_method.trait_method_params
                  then
                    Check_error.fail ~code:"E_TYPE_ARITY"
                      ~message:
                        ("implementation method `" ^ implemented.name
                       ^ "` has wrong arity")
                      ();
                  let check_method_type type_expr =
                    checked_associated_type module_name aliases registry
                      (method_type_params
                     @ trait_method.trait_method_type_params)
                      type_expr
                  in
                  let assoc_map =
                    List.map
                      (fun (name, assoc_params, assoc_ty) ->
                        (name, (assoc_params, assoc_ty)))
                      checked_associated_types
                  in
                  let expand ty =
                    Check_traits.expand_named_projections None assoc_map ty
                  in
                  let expected_params =
                    List.map
                      (fun (_, type_) ->
                        expand
                          (Check_types.substitute_type impl_replacements type_))
                      trait_method.trait_method_params
                  in
                  let actual_params =
                    List.map
                      (fun (param : Ast.parameter) ->
                        expand
                          (Check_types.substitute_type impl_replacements
                             (check_method_type param.type_expr)))
                      implemented.params
                  in
                  let rendered = Check_traits.trait_type_key in
                  List.iter2
                    (fun expected actual ->
                      if rendered expected <> rendered actual then
                        Check_error.fail ~code:"E_TRAIT_IMPL_MISMATCH"
                          ~message:
                            ("implementation method `" ^ implemented.name
                           ^ "` parameter type mismatch")
                          ())
                    expected_params actual_params;
                  let expected_return =
                    expand
                      (Check_types.substitute_type impl_replacements
                         trait_method.trait_method_return)
                  in
                  let actual_return =
                    match implemented.return_type with
                    | None -> Check_types.TUnit
                    | Some type_expr ->
                        expand
                          (Check_types.substitute_type impl_replacements
                             (check_method_type type_expr))
                  in
                  if rendered expected_return <> rendered actual_return then
                    Check_error.fail ~code:"E_TRAIT_IMPL_MISMATCH"
                      ~message:
                        ("implementation method `" ^ implemented.name
                       ^ "` return type mismatch")
                      ();
                  (* Method type-parameter constraints must match the
                     trait method's exactly (after substitution). *)
                  let rendered_constraints constraints_list arg_entries =
                    List.sort String.compare
                      (List.concat_map
                         (fun (param, constraints) ->
                           List.map
                             (fun cname ->
                               let arg_tys =
                                 match
                                   List.find_opt
                                     (fun (p, n, _) -> p = param && n = cname)
                                     arg_entries
                                 with
                                 | Some (_, _, tys) -> tys
                                 | None -> []
                               in
                               param ^ ":" ^ cname
                               ^ Check_traits.rendered_type_args arg_tys)
                             constraints)
                         constraints_list)
                  in
                  let expected_constraints_rendered =
                    rendered_constraints
                      trait_method.trait_method_type_constraints
                      (List.map
                         (fun (param, cname, tys) ->
                           ( param,
                             cname,
                             List.map
                               (Check_types.substitute_type impl_replacements)
                               tys ))
                         trait_method.trait_method_type_constraint_args)
                  in
                  let actual_constraint_entries =
                    List.filter_map
                      (fun (param, cname, arg_exprs) ->
                        if String.starts_with ~prefix:"'" param then None
                        else
                          Some
                            ( param,
                              canonical_type_constraint registry module_name
                                aliases cname,
                              List.map
                                (fun arg_expr ->
                                  Check_types.substitute_type impl_replacements
                                    (check_method_type arg_expr))
                                arg_exprs ))
                      implemented.type_param_constraint_args
                  in
                  let actual_constraints_rendered =
                    rendered_constraints
                      (List.map
                         (fun (param, constraints) ->
                           ( param,
                             List.map
                               (canonical_type_constraint registry module_name
                                  aliases)
                               constraints ))
                         (List.filter
                            (fun (param, _) ->
                              not (String.starts_with ~prefix:"'" param))
                            implemented.type_param_constraints))
                      actual_constraint_entries
                  in
                  if
                    expected_constraints_rendered <> actual_constraints_rendered
                  then
                    Check_error.fail ~code:"E_TRAIT_METHOD"
                      ~message:
                        ("implementation method `" ^ implemented.name
                       ^ "` constraints must match the trait method constraints"
                        )
                      ();
                  let trait_short_name =
                    Check_pattern_util.constructor_short trait_key
                  in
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
                    Check_registry.qualified module_name generated_short_name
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
                      type_params =
                        impl_type_params @ trait_method.trait_method_type_params;
                      type_param_constraints =
                        List.map
                          (fun (source, target) -> (source, [ target ]))
                          impl_lifetime_bounds
                        @ List.map
                            (fun (source, target) -> (source, [ target ]))
                            trait_method.trait_method_lifetime_bounds
                        @ trait_method.trait_method_type_constraints;
                      type_param_constraint_args =
                        List.map
                          (fun (param, cname, tys) ->
                            ( param,
                              cname,
                              List.map
                                (fun ty ->
                                  checked_type_to_ast
                                    (Check_types.substitute_type
                                       impl_replacements ty))
                                tys ))
                          trait_method.trait_method_type_constraint_args;
                      params = generated_params;
                      return_type = Some generated_return_type;
                      attributes = [];
                    }
                  in
                  generated_functions :=
                    Ast.Function generated_function :: !generated_functions;
                  registered_entries :=
                    {
                      Check_registry.impl_trait_name = trait_key;
                      impl_type_key = type_key;
                      impl_type_params;
                      impl_constraints;
                      impl_lifetime_bounds;
                      impl_target_type = target_type;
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
                match
                  Hashtbl.find_opt registry.Check_registry.trait_impls trait_key
                with
                | Some impls -> impls
                | None -> []
              in
              Hashtbl.replace registry.Check_registry.trait_impls trait_key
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
let register_import = Check_registration.register_import
let register_reexports = Check_registration.register_reexports

type expanded_module = string * string * string * Ast.module_

let rec expand_nested_modules (modules : expanded_module list) =
  List.concat_map
    (fun (module_name, module_path, module_source, (module_ : Ast.module_)) ->
      let own_items =
        List.filter
          (fun item -> match item with Ast.Submodule _ -> false | _ -> true)
          module_.items
      in
      let own_module =
        ( module_name,
          module_path,
          module_source,
          { module_ with Ast.items = own_items } )
      in
      let nested =
        List.filter_map
          (fun item ->
            match item with
            | Ast.Submodule nested -> (
                match nested.name with
                | None ->
                    Check_error.fail ~code:"E_PARSE_UNEXPECTED_TOKEN"
                      ~message:"nested module requires a name" ?span:nested.span
                      ()
                | Some name ->
                    let nested_name =
                      module_name ^ "::" ^ Check_registry.module_key name
                    in
                    let nested_module = { nested with Ast.name = Some name } in
                    Some (nested_name, module_path, module_source, nested_module)
                )
            | _ -> None)
          module_.items
      in
      let recursive_nested = expand_nested_modules nested in
      own_module :: recursive_nested)
    modules

let check_modules ~registry ~modules ~unseal ~release ~no_expose_all =
  let modules = expand_nested_modules modules in
  List.iter
    (fun (module_name, _, _, module_) ->
      register_reexports registry module_name module_)
    modules;
  let checked_modules = ref [] in
  (* Multi-error recovery: failures inside one function or module are
     recorded and checking continues with the remaining items so a single
     run reports every independent error found. *)
  let collected_errors : Diagnostic.t list ref = ref [] in
  let record_diagnostic diagnostic =
    collected_errors := diagnostic :: !collected_errors
  in
  let diagnostic_of_error_with_fallback error fallback_span =
    let diagnostic = Check.diagnostic_of_error error in
    match diagnostic.span with
    | Some _ -> diagnostic
    | None -> { diagnostic with span = fallback_span }
  in
  List.iter
    (fun (module_name, module_path, module_source, (module_ : Ast.module_)) ->
      try
        let exposed_all, explicit_exposed_names =
          expose_spec module_.attributes
        in
        let exposed_names =
          if exposed_all then collect_defined_names module_
          else explicit_exposed_names
        in
        verify_release registry ~release ~no_expose_all ~unseal ~module_name
          module_.attributes exposed_all;
        let module_info =
          match
            Hashtbl.find_opt registry.Check_registry.modules module_name
          with
          | Some module_info -> module_info
          | None ->
              Check_error.fail ~code:"E_IMPORT_UNKNOWN_MODULE"
                ~message:"module was not registered" ()
        in
        Hashtbl.replace registry.Check_registry.modules module_name
          {
            module_info with
            defined_names = collect_defined_names module_;
            exposed_names;
            exposed_all;
          };
        verify_exposed registry module_name module_.span module_ exposed_all
          exposed_names;
        let aliases = Check_types.aliases () in
        List.iter
          (fun item ->
            match item with
            | Ast.Import import_ ->
                register_import registry module_name ~unseal ~release import_
                  aliases
            | _ -> ())
          module_.items;
        let checked_functions =
          List.filter_map
            (fun item ->
              match item with
              | Ast.Function func
                when Check_attributes.attribute "extern" func.attributes <> None
                ->
                  None
              | Ast.Function func -> (
                  try Some (check_function registry module_name func aliases)
                  with Check_error.Check_error error ->
                    record_diagnostic
                      (diagnostic_of_error_with_fallback error func.span);
                    None)
              | _ -> None)
            module_.items
        in
        let checked_values =
          check_values registry module_name module_ aliases
        in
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
                            Hashtbl.find registry.Check_registry.types
                              (Check_registry.qualified module_name record.name)
                          with
                          | { kind = Check_patterns.RecordType fields; _ } -> (
                              match
                                List.find_opt
                                  (fun checked_field ->
                                    checked_field.Check_patterns.field_name
                                    = field.name)
                                  fields
                              with
                              | Some checked_field -> checked_field.field_type
                              | None -> Check_types.TError)
                          | _ -> Check_types.TError
                        in
                        let actual_type, _ =
                          Check.check_expression
                            (Check_context.create module_name
                               (dummy_function module_name Check_types.TUnit)
                               aliases registry)
                            [] expression
                        in
                        if Check_resolve.type_contains_vars field_type then
                          Check_error.fail ~code:"E_TYPE_MISMATCH"
                            ~message:
                              ("default for field `" ^ field.name
                             ^ "` cannot depend on type parameters; provide a \
                                concrete field type or require explicit \
                                construction")
                            ();
                        Check_types.unify field_type actual_type)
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
            checked_module_privileges = module_info.module_privileges;
            checked_module_trust = module_info.module_trust;
            checked_module_policy = module_info.module_policy;
            checked_module_confirmations = module_info.module_confirmations;
          }
          :: !checked_modules
      with Check_error.Check_error error ->
        record_diagnostic (diagnostic_of_error_with_fallback error module_.span))
    modules;
  (match !collected_errors with
  | [] -> ()
  | errors -> raise (Check_error.Errors (List.rev errors)));
  {
    registry;
    modules = List.rev !checked_modules;
    warnings = List.rev !Check_session.warnings;
  }
