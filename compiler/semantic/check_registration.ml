let attr name attributes = Check_attributes.attribute name attributes
let payload name attributes = Check_attributes.attribute_payload name attributes

let expose_spec module_attributes =
  match attr "expose" module_attributes with
  | None -> (false, [])
  | Some attribute -> (
      let items = attribute.payload in
      match items with
      | [ "all" ] | [ "*" ] -> (true, [])
      | _ ->
          if List.mem "all" items || List.mem "*" items then
            Check_error.fail ~code:"E_PARSE_BAD_EXPOSE_LIST"
              ~message:"`all` / `*` cannot be combined with explicit names"
              ?span:attribute.span ();
          (false, items))

let check_duplicate_names ~code ~kind names =
  let rec scan seen = function
    | [] -> ()
    | name :: rest ->
        if List.mem name seen then
          Check_error.fail ~code
            ~message:("duplicate " ^ kind ^ " `" ^ name ^ "`")
            ();
        scan (name :: seen) rest
  in
  scan [] names

let register_module_shell registry module_name module_path
    (module_ : Ast.module_) =
  let exposed_all, exposed_names = expose_spec module_.attributes in
  Check.check_module_attribute module_.attributes;
  let module_caps = Check_attributes.caps_of module_.attributes "cap" in
  let module_effects =
    Check_attributes.effects_of module_.attributes "effect"
  in
  let module_privileges = Check_attributes.privileges_of module_.attributes in
  (match module_privileges with
  | None -> ()
  | Some privileges ->
      Check_attributes.check_privilege_consistency ~caps:module_caps
        ~effects:module_effects privileges);
  (match Hashtbl.find_opt registry.Check_registry.modules module_name with
  | Some existing when existing.Check_registry.module_path <> module_path ->
      Check_error.fail ~code:"E_IMPORT_DUPLICATE_MODULE"
        ~message:
          ("module `" ^ module_name ^ "` is defined by both `"
         ^ existing.Check_registry.module_path ^ "` and `" ^ module_path ^ "`")
        ~hints:
          [
            "a logical module name must come from exactly one source file \
             (folder file vs nested `module` in another file)";
          ]
        ()
  | _ -> ());
  let module_info =
    {
      Check_registry.module_name;
      module_path;
      exposed_names;
      exposed_all;
      defined_names = [];
      module_caps;
      module_effects;
      module_privileges;
      module_trust = Check_attributes.trust_of module_.attributes "trust";
      module_policy =
        Check_attributes.attribute_payload "policy" module_.attributes;
      module_confirmations =
        Check_attributes.validate_confirm module_.attributes;
    }
  in
  Hashtbl.replace registry.Check_registry.modules module_name module_info;
  module_info

let register_type_shells registry module_name (module_ : Ast.module_) =
  List.iter
    (fun item ->
      match item with
      | Ast.Record record ->
          let qualified_name =
            Check_registry.qualified module_name record.name
          in
          Check_attributes.check_duplicate_attributes record.attributes;
          Check_attributes.validate_derive record.attributes;
          Hashtbl.replace registry.Check_registry.types qualified_name
            {
              Check_patterns.type_qualified_name = qualified_name;
              type_module = module_name;
              type_short_name = record.name;
              type_attributes = record.attributes;
              type_params = record.type_params;
              type_param_constraints = record.type_param_constraints;
              type_param_constraint_args = [];
              kind = Check_patterns.RecordType [];
            };
          Hashtbl.replace registry.Check_registry.constructors qualified_name
            {
              Check_patterns.ctor_qualified_name = qualified_name;
              ctor_short_name = record.name;
              ctor_module = module_name;
              ctor_kind = Check_patterns.RecordConstructor;
              ctor_type = qualified_name;
            }
      | Ast.Opaque opaque ->
          let qualified_name =
            Check_registry.qualified module_name opaque.name
          in
          Check_attributes.check_duplicate_attributes opaque.attributes;
          (match Check_attributes.attribute "derive" opaque.attributes with
          | Some attribute when List.mem "show" attribute.payload ->
              Check_error.fail ~code:"E_DERIVE"
                ~message:
                  ("opaque type `" ^ opaque.name
                 ^ "` cannot derive show (it would expose its representation)")
                ()
          | _ -> ());
          check_duplicate_names ~code:"E_TYPE_PARAM" ~kind:"type parameter"
            opaque.type_params;
          Hashtbl.replace registry.Check_registry.types qualified_name
            {
              Check_patterns.type_qualified_name = qualified_name;
              type_module = module_name;
              type_short_name = opaque.name;
              type_attributes =
                opaque.attributes
                @ [ { Ast.name = "opaque"; payload = []; span = None } ];
              type_params = opaque.type_params;
              type_param_constraints = opaque.type_param_constraints;
              type_param_constraint_args = [];
              kind = Check_patterns.RecordType [];
            };
          Hashtbl.replace registry.Check_registry.constructors qualified_name
            {
              Check_patterns.ctor_qualified_name = qualified_name;
              ctor_short_name = opaque.name;
              ctor_module = module_name;
              ctor_kind = Check_patterns.RecordConstructor;
              ctor_type = qualified_name;
            }
      | Ast.Enum enum ->
          let qualified_name = Check_registry.qualified module_name enum.name in
          Check_attributes.check_duplicate_attributes enum.attributes;
          Check_attributes.validate_derive enum.attributes;
          Hashtbl.replace registry.Check_registry.types qualified_name
            {
              Check_patterns.type_qualified_name = qualified_name;
              type_module = module_name;
              type_short_name = enum.name;
              type_attributes = enum.attributes;
              type_params = enum.type_params;
              type_param_constraints = enum.type_param_constraints;
              type_param_constraint_args = [];
              kind = Check_patterns.EnumType [];
            };
          List.iter
            (fun (case : Ast.enum_case) ->
              let constructor_name =
                Check_registry.qualified module_name case.name
              in
              Hashtbl.replace registry.Check_registry.constructors
                constructor_name
                {
                  Check_patterns.ctor_qualified_name = constructor_name;
                  ctor_short_name = case.name;
                  ctor_module = module_name;
                  ctor_kind = Check_patterns.EnumConstructor;
                  ctor_type = qualified_name;
                })
            enum.cases
      | Ast.TypeAlias type_alias ->
          let qualified_name =
            Check_registry.qualified module_name type_alias.name
          in
          Check_attributes.check_duplicate_attributes type_alias.attributes;
          check_duplicate_names ~code:"E_TYPE_PARAM" ~kind:"type parameter"
            type_alias.type_params;
          List.iter
            (fun (attribute : Ast.attribute) ->
              if attribute.name <> "expose" then
                Check_error.fail ~code:"E_PARSE_UNKNOWN_ATTRIBUTE"
                  ~message:("unknown attribute `" ^ attribute.name ^ "`")
                  ())
            type_alias.attributes;
          if
            Hashtbl.mem registry.Check_registry.types qualified_name
            || Hashtbl.mem registry.Check_registry.type_aliases qualified_name
          then
            Check_error.fail ~code:"E_TYPE_ALIAS_DUPLICATE"
              ~message:("duplicate type name `" ^ type_alias.name ^ "`")
              ();
          Hashtbl.replace registry.Check_registry.type_aliases qualified_name
            (module_name, type_alias.type_params, type_alias.target)
      | Ast.Exception exception_ ->
          let constructor_name =
            Check_registry.qualified module_name exception_.name
          in
          Check_attributes.check_duplicate_attributes exception_.attributes;
          Hashtbl.replace registry.Check_registry.constructors constructor_name
            {
              Check_patterns.ctor_qualified_name = constructor_name;
              ctor_short_name = exception_.name;
              ctor_module = module_name;
              ctor_kind = Check_patterns.ExceptionConstructor;
              ctor_type = "exn";
            }
      | _ -> ())
    module_.items

let scheme_vars type_params =
  List.map
    (fun name ->
      match Check_types.fresh_named_var name with
      | Check_types.TVar var -> var
      | _ -> assert false)
    type_params

let scheme_env type_params vars =
  List.map2 (fun name var -> (name, Check_types.TVar var)) type_params vars

let check_item_attributes attributes =
  Check_attributes.check_unknown_attributes ~item_attributes:true attributes;
  Check_attributes.validate_derive attributes;
  let _ = Check_attributes.caps_of attributes "cap" in
  let _ = Check_attributes.effects_of attributes "effect" in
  let _ = Check_attributes.privileges_of attributes in
  let _ = Check_attributes.trust_of attributes "trust" in
  let _ = Check_attributes.secret_of attributes "data" in
  let _ = Check_attributes.validate_confirm attributes in
  ()

let known_type_constraints = Check_traits.known_type_constraints

let canonical_type_constraint registry module_name aliases constraint_name =
  if
    List.mem constraint_name known_type_constraints
    || Hashtbl.mem registry.Check_registry.traits constraint_name
  then constraint_name
  else
    let from_alias table =
      match Hashtbl.find_opt table constraint_name with
      | Some target when Hashtbl.mem registry.Check_registry.traits target ->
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
              Check_registry.qualified module_name constraint_name
            in
            if Hashtbl.mem registry.Check_registry.traits relative_name then
              relative_name
            else constraint_name)

let projection_type_params registry module_name aliases
    (func : Ast.function_decl) =
  List.concat_map
    (fun type_param ->
      let constraints =
        match List.assoc_opt type_param func.type_param_constraints with
        | Some constraints ->
            List.map
              (canonical_type_constraint registry module_name aliases)
              constraints
        | None -> []
      in
      List.concat_map
        (fun constraint_name ->
          match
            Hashtbl.find_opt registry.Check_registry.traits constraint_name
          with
          | Some trait ->
              List.map
                (fun associated_type -> type_param ^ "::" ^ associated_type)
                trait.Check_registry.trait_associated_types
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
          (* Lifetime parameters ('a-style entries in the bracket
             list) are not type parameters: partition them out
             before scheme/registration machinery sees the decl. *)
          let lifetime_params, type_params =
            List.partition
              (fun name -> String.starts_with ~prefix:"'" name)
              func.type_params
          in
          check_duplicate_names ~code:"E_BORROW" ~kind:"lifetime parameter"
            lifetime_params;
          let inferred_lifetimes =
            Check_registry.inferred_lifetime_params lifetime_params
              (List.map
                 (fun (param : Ast.parameter) -> param.type_expr)
                 func.params
              @
              match func.return_type with
              | Some return_type -> [ return_type ]
              | None -> [])
              func.type_param_constraints func.type_param_constraint_args
          in
          let lifetime_params =
            lifetime_params @ inferred_lifetimes
            @ List.filter
                (fun name ->
                  not (List.mem name (lifetime_params @ inferred_lifetimes)))
                (Check_registry.lifetime_names_of_statements func.body)
          in
          let ( lifetime_bounds,
                type_param_constraints,
                type_param_constraint_args ) =
            Check_registry.extract_lifetime_bounds lifetime_params
              func.type_param_constraints func.type_param_constraint_args
          in
          let func =
            {
              func with
              Ast.type_params;
              Ast.type_param_constraints;
              Ast.type_param_constraint_args;
            }
          in
          if Check_attributes.attribute "linear" func.attributes <> None then
            Check_error.fail ~code:"E_LINEAR"
              ~message:
                "#[linear] is only valid on record, enum, and opaque types" ();
          check_duplicate_names ~code:"E_TYPE_PARAM" ~kind:"parameter"
            (List.map (fun (param : Ast.parameter) -> param.name) func.params);
          check_duplicate_names ~code:"E_TYPE_PARAM" ~kind:"type parameter"
            func.type_params;
          let type_param_constraints =
            List.map
              (fun (type_param, constraints) ->
                let constraints =
                  List.map
                    (canonical_type_constraint registry module_name aliases)
                    constraints
                in
                (type_param, constraints))
              func.type_param_constraints
          in
          List.iter
            (fun (type_param, constraints) ->
              if not (List.mem type_param func.type_params) then
                Check_error.fail ~code:"E_TYPE_CONSTRAINT"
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
                      || Hashtbl.mem registry.Check_registry.traits
                           constraint_name)
                  then
                    Check_error.fail ~code:"E_TYPE_CONSTRAINT"
                      ~message:
                        ("unknown type constraint `" ^ constraint_name
                       ^ "`; known: "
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
            type_param_constraints;
          let func_scheme_vars = scheme_vars func.type_params in
          let projection_params =
            projection_type_params registry module_name aliases func
          in
          let projection_vars = scheme_vars projection_params in
          let lifetime_vars = scheme_vars lifetime_params in
          let func_type_env =
            scheme_env func.type_params func_scheme_vars
            @ scheme_env projection_params projection_vars
            @ scheme_env lifetime_params lifetime_vars
          in
          let check_type type_expr =
            Check_resolve.check_type_known_with_params module_name aliases
              registry
              (func.type_params @ projection_params @ lifetime_params)
              type_expr
          in
          let type_of type_expr =
            Check_resolve.type_of_with_params module_name aliases registry
              func_type_env type_expr
          in
          let checked_type_constraint_args =
            List.map
              (fun (type_param, constraint_name, type_args) ->
                let constraint_name =
                  canonical_type_constraint registry module_name aliases
                    constraint_name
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
                      Hashtbl.find_opt registry.Check_registry.traits
                        constraint_name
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
              func.type_param_constraint_args
          in
          let assoc_names_for_trait trait_key =
            let rec visit visited key accumulated =
              if List.mem key visited then accumulated
              else
                match Hashtbl.find_opt registry.Check_registry.traits key with
                | None -> accumulated
                | Some trait_info ->
                    List.fold_left
                      (fun accumulated (super_key, _) ->
                        visit (key :: visited) super_key accumulated)
                      (accumulated @ trait_info.trait_associated_types)
                      trait_info.trait_supertraits
            in
            visit [] trait_key []
          in
          List.iter
            (fun type_expr ->
              List.iter
                (fun (base, associated) ->
                  if List.mem base func.type_params then
                    let trait_keys =
                      List.filter_map
                        (fun (param, name, _) ->
                          if param = base then Some name else None)
                        checked_type_constraint_args
                      @
                      match List.assoc_opt base type_param_constraints with
                      | Some names -> names
                      | None -> []
                    in
                    if
                      not
                        (List.exists
                           (fun trait_key ->
                             List.mem associated
                               (assoc_names_for_trait trait_key))
                           trait_keys)
                    then
                      Check_error.fail ~code:"E_TYPE_UNKNOWN"
                        ~message:
                          ("unknown type projection `" ^ base ^ "::"
                         ^ associated ^ "`")
                        ())
                (Check_types.type_expr_projections type_expr))
            (List.map
               (fun (param : Ast.parameter) -> param.type_expr)
               func.params
            @ (match func.return_type with
              | Some type_expr -> [ type_expr ]
              | None -> [])
            @ List.concat_map
                (fun (_, _, arg_exprs) -> arg_exprs)
                func.type_param_constraint_args);
          let params =
            List.map
              (fun (param : Ast.parameter) ->
                check_type param.type_expr;
                {
                  Check_registry.param_name = param.name;
                  param_type = type_of param.type_expr;
                  param_default = None;
                })
              func.params
          in
          let return_type =
            match func.return_type with
            | None -> Check_types.fresh_var ()
            | Some type_expr ->
                check_type type_expr;
                type_of type_expr
          in
          let qualified_name = Check_registry.qualified module_name func.name in
          let func_extern =
            match Check_attributes.attribute "extern" func.attributes with
            | None -> None
            | Some attribute -> (
                match attribute.payload with
                | [ symbol ] ->
                    if func.type_params <> [] then
                      Check_error.fail ~code:"E_FFI"
                        ~message:"extern functions cannot have type parameters"
                        ();
                    (* SECURITY: the symbol is emitted verbatim into the
                       generated C (`extern PValue <symbol>(...)`).
                       Anything but a plain C identifier would be code
                       injection through the attribute — from source or
                       from an untrusted .piai contract alike. *)
                    let valid_symbol =
                      let len = String.length symbol in
                      len > 0
                      && (match symbol.[0] with
                          | 'a' .. 'z' | 'A' .. 'Z' | '_' -> true
                          | _ -> false)
                      && (let rec loop index =
                            index >= len
                            || (match symbol.[index] with
                                | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '_'
                                  ->
                                    loop (index + 1)
                                | _ -> false)
                          in
                          loop 1)
                    in
                    if not valid_symbol then
                      Check_error.fail ~code:"E_FFI"
                        ~message:
                          ("extern symbol `" ^ symbol
                         ^ "` is not a plain C identifier")
                        ();
                    Some symbol
                | _ ->
                    Check_error.fail ~code:"E_FFI"
                      ~message:"#[extern(symbol)] expects exactly one C symbol"
                      ())
          in
          (* FFI isolation: native declarations live only in a module
             declaring `ffi.native` — an isolated layer whose safe
             wrappers are the exposed API. The language has no raw
             pointer type; external memory is reached only through
             opaque handles owned by that module. *)
          (match func_extern with
          | None -> ()
          | Some _ ->
              let module_declares_ffi =
                match
                  Hashtbl.find_opt registry.Check_registry.modules module_name
                with
                | Some info -> (
                    match info.Check_registry.module_privileges with
                    | Some privileges ->
                        List.exists
                          (fun p -> p.Check_attributes.priv_name = "ffi.native")
                          privileges
                    | None -> false)
                | None -> false
              in
              if not module_declares_ffi then
                Check_error.fail ~code:"E_FFI"
                  ~message:
                    ("extern declaration `" ^ func.name
                   ^ "` must live in a module declaring \
                      #[privileges(ffi.native)] (isolated FFI layer); wrap \
                      native calls behind safe exposed functions")
                  ~hints:
                    [
                      "module UnsafeFFI:\n    #[privileges(ffi.native)]\n    …";
                      "expose only safe wrappers and opaque handles, never raw \
                       pointers";
                    ]
                  ());
          let info =
            {
              Check_registry.func_qualified_name = qualified_name;
              func_short_name = func.name;
              func_module = module_name;
              func_type_params = func.type_params;
              func_type_constraints = type_param_constraints;
              func_type_constraint_args = checked_type_constraint_args;
              func_scheme_vars = func_scheme_vars @ projection_vars;
              func_params = params;
              func_return = return_type;
              func_attributes = func.attributes;
              func_caps =
                (match
                   (func_extern, Check_attributes.caps_of func.attributes "cap")
                 with
                | Some _, None -> Some [ "unsafe" ]
                | _, caps -> caps);
              func_effects =
                (match
                   ( func_extern,
                     Check_attributes.effects_of func.attributes "effect" )
                 with
                | Some _, None -> Some [ "unsafe" ]
                | _, effects -> effects);
              func_privileges =
                (match
                   (func_extern, Check_attributes.privileges_of func.attributes)
                 with
                | Some _, None ->
                    Some
                      [
                        {
                          Check_attributes.priv_name = "ffi.native";
                          priv_params = [];
                        };
                      ]
                | _, privileges -> privileges);
              func_trust = Check_attributes.trust_of func.attributes "trust";
              func_secret_return =
                Check_attributes.secret_of func.attributes "data";
              func_exposed =
                (not (String.starts_with ~prefix:"__trait_" func.name))
                && (exposed_all || List.mem func.name exposed_names);
              func_extern;
              func_lifetime_params = lifetime_params;
              func_lifetime_bounds = lifetime_bounds;
            }
          in
          (match info.Check_registry.func_privileges with
          | None -> ()
          | Some privileges ->
              Check_attributes.check_privilege_consistency
                ~caps:info.Check_registry.func_caps
                ~effects:info.Check_registry.func_effects privileges);
          Hashtbl.replace registry.Check_registry.functions qualified_name info;
          (* Signature propagation: instantiations of constrained
             record/enum types in parameters, return and constraint
             arguments must satisfy those types' constraints, through
             this function's own constraints for type parameters. *)
          List.iter
            (fun (param : Check_registry.param_info) ->
              Check_traits.check_named_type_constraints registry info
                param.param_type)
            params;
          Check_traits.check_named_type_constraints registry info return_type;
          List.iter
            (fun (_, _, tys) ->
              List.iter
                (Check_traits.check_named_type_constraints registry info)
                tys)
            checked_type_constraint_args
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
            | None -> Check_types.fresh_var ()
            | Some type_expr ->
                Check_resolve.check_type_known module_name aliases registry
                  type_expr;
                Check_resolve.type_of module_name aliases registry type_expr
          in
          let qualified_name =
            Check_registry.qualified module_name value.name
          in
          Hashtbl.replace registry.Check_registry.values qualified_name
            {
              Check_registry.value_qualified_name = qualified_name;
              value_short_name = value.name;
              value_module = module_name;
              value_type;
              value_attributes = value.attributes;
              value_secret = Check_attributes.secret_of value.attributes "data";
              value_privileges = Check_attributes.privileges_of value.attributes;
            }
      | _ -> ())
    module_.items

let register_import registry module_name ~unseal ~release
    (import_ : Ast.import_decl) aliases =
  let target_module = Check_registry.module_key import_.module_name in
  let short_name = import_.name in
  let alias = Option.value ~default:short_name import_.alias in
  let direct_target_name = target_module ^ "::" ^ short_name in
  (* Through a facade the identity is the origin item: a type
     re-exported by a facade is the very same nominal type. *)
  let target_name = Check_registry.canonical registry direct_target_name in
  let module_info =
    match Hashtbl.find_opt registry.Check_registry.modules target_module with
    | Some module_info -> module_info
    | None ->
        Check_error.fail ~code:"E_IMPORT_UNKNOWN_MODULE"
          ~message:("unknown module `" ^ import_.module_name ^ "`")
          ?span:import_.span ()
  in
  let name_exists =
    Hashtbl.mem registry.Check_registry.functions target_name
    || Hashtbl.mem registry.Check_registry.types target_name
    || Hashtbl.mem registry.Check_registry.constructors target_name
    || Hashtbl.mem registry.Check_registry.values target_name
    || Hashtbl.mem registry.Check_registry.traits target_name
    || Hashtbl.mem registry.Check_registry.exception_payloads target_name
    || List.mem short_name module_info.defined_names
  in
  let name_exposed =
    module_info.exposed_all || List.mem short_name module_info.exposed_names
  in
  let unseal_allowed =
    List.mem "*" unseal
    || List.mem target_module unseal
    || List.mem import_.module_name unseal
  in
  if not name_exists then
    Check_error.fail ~code:"E_IMPORT_UNKNOWN_NAME"
      ~message:
        ("unknown name `" ^ short_name ^ "` in module `" ^ import_.module_name
       ^ "`")
      ?span:import_.span ();
  if (not name_exposed) && not unseal_allowed then
    Check_error.fail ~code:"E_IMPORT_UNEXPOSED"
      ~message:
        ("`" ^ short_name ^ "` is not exposed by module `" ^ import_.module_name
       ^ "`")
      ?span:import_.span
      ~notes:
        [
          ("exposed names in `" ^ import_.module_name ^ "`: "
          ^
          if module_info.exposed_all then "all"
          else String.concat ", " module_info.exposed_names);
          "leading `_` does not confer exposure";
        ]
      ~hints:
        [
          "add `" ^ short_name
          ^ "` to #[expose], import an exposed wrapper, or use explicitly \
             permitted `unseal` in dev";
        ]
      ();
  Hashtbl.replace aliases.Check_types.names alias target_name;
  Hashtbl.replace aliases.Check_types.type_names alias target_name;
  let _ = module_name in
  let _ = release in
  ()

(* A facade module re-exports the imported bindings it lists in
   #[expose]: record facade-qualified -> origin-qualified so every
   later lookup (aliases, calls, constructors, contracts) resolves
   to the origin item and its identity. Purely syntactic — whether
   the origin actually exposes the name is enforced when the
   facade's own imports are checked by register_import. *)
let register_reexports registry module_name (module_ : Ast.module_) =
  let exposed_all, exposed_names = expose_spec module_.attributes in
  List.iter
    (fun item ->
      match item with
      | Ast.Import import_ ->
          let alias = Option.value ~default:import_.name import_.alias in
          if exposed_all || List.mem alias exposed_names then
            Hashtbl.replace registry.Check_registry.reexports
              (Check_registry.qualified module_name alias)
              (Check_registry.qualified import_.module_name import_.name)
      | _ -> ())
    module_.items
