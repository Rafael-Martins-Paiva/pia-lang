let register_import registry module_name ~unseal ~release ~legacy_visibility
    (import_ : Ast.import_decl) aliases =
  let target_module = Check.module_key import_.module_name in
  let short_name = import_.name in
  let alias = Option.value ~default:short_name import_.alias in
  let target_name = target_module ^ "::" ^ short_name in
  let module_info =
    match Hashtbl.find_opt registry.Check.modules target_module with
    | Some module_info -> module_info
    | None ->
        Check.fail ~code:"E_IMPORT_UNKNOWN_MODULE"
          ~message:("unknown module `" ^ import_.module_name ^ "`")
          ?span:import_.span ()
  in
  let name_exists =
    Hashtbl.mem registry.Check.functions target_name
    || Hashtbl.mem registry.Check.types target_name
    || Hashtbl.mem registry.Check.constructors target_name
    || Hashtbl.mem registry.Check.values target_name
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
  let legacy_allowed = legacy_visibility in
  if not name_exists then
    Check.fail ~code:"E_IMPORT_UNKNOWN_NAME"
      ~message:
        ("unknown name `" ^ short_name ^ "` in module `" ^ import_.module_name
       ^ "`")
      ?span:import_.span ();
  if (not name_exposed) && (not unseal_allowed) && not legacy_allowed then
    Check.fail ~code:"E_IMPORT_UNEXPOSED"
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
  Hashtbl.replace aliases.Check.names alias target_name;
  Hashtbl.replace aliases.Check.type_names alias target_name;
  let _ = module_name in
  let _ = release in
  ()
