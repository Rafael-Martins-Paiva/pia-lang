let verify_exposed registry module_name module_span (module_ : Ast.module_)
    exposed_all exposed_names =
  let defined = Check_resolve.collect_defined_names module_ in
  if not exposed_all then (
    Check_registration.check_duplicate_names ~code:"E_EXPOSE_DUPLICATE"
      ~kind:"name in #[expose]" exposed_names;
    List.iter
      (fun name ->
        if
          (not (List.mem name defined))
          && not
               (Hashtbl.mem registry.Check_registry.modules
                  (module_name ^ "::" ^ Check_registry.module_key name))
        then
          Check_error.fail ~code:"E_EXPOSE_UNKNOWN"
            ~message:
              ("name in #[expose] does not exist in this module: `" ^ name ^ "`")
            ?span:module_span
            ~hints:
              [
                "rename `_" ^ name ^ "` if intended; or remove `" ^ name
                ^ "`; or add an exposed wrapper";
              ]
            ())
      exposed_names)

let check_exposed_signature registry module_name exposed_names exposed_all type_
    =
  let rec check type_ =
    match Check_types.prune type_ with
    | Check_types.TNamed (name, args) ->
        List.iter check args;
        if Hashtbl.mem registry.Check_registry.types name then
          let type_info = Hashtbl.find registry.Check_registry.types name in
          if
            type_info.Check_patterns.type_module = module_name
            && (not exposed_all)
            && not
                 (List.mem type_info.type_short_name exposed_names
                 || List.mem name exposed_names
                 || List.mem type_info.type_qualified_name exposed_names)
          then
            Check_error.fail ~code:"E_TYPE_SIGNATURE_PRIVATE"
              ~message:
                ("exposed signature uses private type `"
               ^ type_info.type_short_name ^ "`")
              ~hints:
                [
                  "add it to #[expose], expose an abstract type, or hide it \
                   from the public signature";
                ]
              ()
    | Check_types.TList item | Check_types.TOption item -> check item
    | Check_types.TResult (ok, error) ->
        check ok;
        check error
    | Check_types.TTuple items -> List.iter check items
    | Check_types.TFun (params, return) ->
        List.iter check params;
        check return
    | Check_types.TFunNamed (params, return) ->
        List.iter (fun (_, type_, _) -> check type_) params;
        check return
    | _ -> ()
  in
  check type_

let verify_exposed_types registry module_name exposed_names exposed_all =
  Hashtbl.iter
    (fun _ type_info ->
      if
        type_info.Check_patterns.type_module = module_name
        && (exposed_all || List.mem type_info.type_short_name exposed_names)
      then
        match type_info.kind with
        | Check_patterns.RecordType fields ->
            List.iter
              (fun field ->
                check_exposed_signature registry module_name exposed_names
                  exposed_all field.Check_patterns.field_type)
              fields
        | Check_patterns.EnumType cases ->
            List.iter
              (fun case ->
                List.iter
                  (check_exposed_signature registry module_name exposed_names
                     exposed_all)
                  case.Check_patterns.enum_payload)
              cases)
    registry.Check_registry.types;
  Hashtbl.iter
    (fun _ func ->
      if func.Check_registry.func_module = module_name && func.func_exposed then (
        List.iter
          (fun param ->
            check_exposed_signature registry module_name exposed_names
              exposed_all param.Check_registry.param_type)
          func.func_params;
        check_exposed_signature registry module_name exposed_names exposed_all
          func.func_return))
    registry.Check_registry.functions

let verify_release registry ~release ~no_expose_all ~unseal ~legacy_visibility
    ~module_name module_attributes exposed_all =
  let _ = registry in
  let _ = module_name in
  let confirmations = Check_attributes.validate_confirm module_attributes in
  let policies = Check_attributes.attribute_payload "policy" module_attributes in
  let no_expose_all = no_expose_all || List.mem "no_expose_all" policies in
  let no_expose_all_in_release = List.mem "no_expose_all_in_release" policies in
  if exposed_all then (
    if no_expose_all || (release && no_expose_all_in_release) then
      Check_error.fail ~code:"E_EXPOSE_ALL_POLICY_BLOCKED"
        ~message:"`#[expose(all)]` is blocked by policy" ();
    if
      not
        (List.mem "dev_only" confirmations
        || List.mem "legacy" confirmations
        || List.mem "migration" confirmations)
    then
      Check_error.fail ~code:"E_EXPOSE_ALL_REQUIRES_CONFIRM"
        ~message:"`#[expose(all)]` requires explicit confirmation" ();
    if release then
      Check_error.fail ~code:"E_EXPOSE_ALL_RELEASE"
        ~message:"`#[expose(all)]` is rejected in release builds" ());
  if release && List.mem "dev_only" confirmations then
    Check_error.fail ~code:"E_CONFIRM_DEV_ONLY_RELEASE"
      ~message:"`#[confirm(dev_only)]` is rejected in release builds" ();
  if release && unseal <> [] then
    Check_error.fail ~code:"E_UNSEAL_RELEASE"
      ~message:"`--unseal` is rejected in release builds" ();
  if release && legacy_visibility then
    Check_error.fail ~code:"E_LEGACY_RELEASE"
      ~message:"`--legacy-visibility` is rejected in release builds" ();
  ()

let verify_exposed_signature = check_exposed_signature
