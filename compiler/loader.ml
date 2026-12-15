type options = Check_session.options

type source_module = {
  module_name : string;
  module_path : string;
  module_source : string;
  syntax : Ast.module_;
}

let read_file path =
  try
    let channel = open_in_bin path in
    let contents =
      Fun.protect
        ~finally:(fun () -> close_in_noerr channel)
        (fun () -> really_input_string channel (in_channel_length channel))
    in
    Ok contents
  with Sys_error message -> Error message

let module_name_from_path path =
  let base = Filename.basename path in
  match Filename.chop_suffix_opt ~suffix:".pia" base with
  | Some name -> name
  | None -> base

let canonical_path path =
  if Filename.is_relative path then Filename.concat (Sys.getcwd ()) path
  else path

let parse_file path =
  match read_file path with
  | Error message ->
      Check_error.fail ~code:"E_IO" ~message ~span:(Span.empty ~file:path) ()
  | Ok contents ->
      let syntax = Parser.parse_source ~file:path contents in
      {
        module_name = module_name_from_path path;
        module_path = path;
        module_source = contents;
        syntax;
      }

let imported_module_names (module_ : Ast.module_) =
  List.filter_map
    (fun item ->
      match item with
      | Ast.Import import_ -> Some import_.module_name
      | _ -> None)
    module_.items

let stdlib_roots =
  let executable_dir = Filename.dirname (canonical_path Sys.executable_name) in
  let repo_root =
    Filename.dirname (Filename.dirname (Filename.dirname executable_dir))
  in
  let environment =
    match Sys.getenv_opt "PIA_STDLIB" with
    | Some path when path <> "" -> [ path ]
    | _ -> []
  in
  let local = [ Filename.concat (Sys.getcwd ()) "stdlib" ] in
  let installed =
    [
      Filename.concat repo_root "stdlib";
      Filename.concat executable_dir "stdlib";
      Filename.concat (Filename.dirname executable_dir) "stdlib";
      Filename.concat (Filename.dirname executable_dir) "share/pia";
      Filename.concat (Filename.dirname executable_dir) "share/pia/stdlib";
      "/usr/local/share/pia";
      "/usr/local/share/pia/stdlib";
      "/usr/share/pia";
      "/usr/share/pia/stdlib";
    ]
  in
  environment @ local @ installed

let find_stdlib_module relative =
  let filename = relative ^ ".pia" in
  let rec scan roots =
    match roots with
    | [] -> None
    | root :: rest ->
        let path = Filename.concat root filename in
        if Sys.file_exists path then Some path else scan rest
  in
  scan stdlib_roots

let rec nested_module_components components items =
  match components with
  | [] -> true
  | name :: rest ->
      List.exists
        (fun item ->
          match item with
          | Ast.Submodule nested when nested.name = Some name ->
              nested_module_components rest nested.items
          | _ -> false)
        items

let find_dependency current_path module_name =
  let directory = Filename.dirname current_path in
  let components = String.split_on_char '.' module_name in
  match components with
  | [] -> None
  | first :: nested_components ->
      let nested_file_path =
        Filename.concat directory
          (String.concat Filename.dir_sep components ^ ".pia")
      in
      if Sys.file_exists nested_file_path then Some nested_file_path
      else
        let flat_file_path = Filename.concat directory (first ^ ".pia") in
        if Sys.file_exists flat_file_path then
          let source =
            match read_file flat_file_path with
            | Ok source -> source
            | Error _ -> ""
          in
          let syntax_opt =
            try Some (Parser.parse_source ~file:flat_file_path source)
            with Parser.Parse_error _ | Lexer.Lexer_error _ -> None
          in
          if nested_components = [] then Some flat_file_path
          else if
            (match syntax_opt with
            | Some syntax -> nested_module_components nested_components syntax.items
            | None -> true)
          then
            Some flat_file_path
          else None
        else None

let rec collect_dependencies current_path (module_ : Ast.module_) accumulated
    seen stack parse_errors =
  if List.mem current_path !stack then
    Check_error.fail ~code:"E_IMPORT_UNKNOWN_MODULE" ~message:"cyclic module import"
      ();
  stack := current_path :: !stack;
  List.iter
    (fun module_name ->
      let relative =
        String.concat Filename.dir_sep (String.split_on_char '.' module_name)
      in
      let local_path =
        Filename.concat (Filename.dirname current_path) (relative ^ ".pia")
      in
      let dependency_path =
        match find_dependency current_path module_name with
        | Some path -> path
        | None -> (
            match find_stdlib_module relative with
            | Some path -> path
            | None -> local_path)
      in
      let contract_candidate =
        let local_contract =
          match Filename.chop_suffix_opt ~suffix:".pia" dependency_path with
          | Some base -> base ^ ".piai"
          | None -> dependency_path ^ ".piai"
        in
        if Sys.file_exists local_contract then Some local_contract
        else
          let rec scan_stdlib roots =
            match roots with
            | [] -> None
            | root :: rest ->
                let path = Filename.concat root (relative ^ ".piai") in
                if Sys.file_exists path then Some path else scan_stdlib rest
          in
          scan_stdlib stdlib_roots
      in
      let resolved =
        if Sys.file_exists dependency_path then Some (dependency_path, false)
        else
          (match contract_candidate with
          | Some path -> Some (path, true)
          | None -> None)
      in
      (match resolved with
      | None ->
          Check_error.fail ~code:"E_IMPORT_UNKNOWN_MODULE"
            ~message:
              ("unknown module `" ^ module_name ^ "`; expected `" ^ local_path
              ^ "` or shipped `" ^ relative ^ ".pia`")
            ()
      | Some (resolved_path, from_contract) ->
          let canonical = canonical_path resolved_path in
          if not (List.mem canonical !seen) then (
            seen := canonical :: !seen;
            let dependency_opt =
              if from_contract then
                (try
                   let contract_module_name, contents, syntax =
                     Contract_load.load_file resolved_path
                   in
                   Some
                     {
                       module_name = contract_module_name;
                       module_path = resolved_path;
                       module_source = contents;
                       syntax;
                     }
                 with Contract_load.Load_error message ->
                   parse_errors :=
                     Diagnostic.error ~code:"E_CONTRACT" ~message
                       ~span:(Span.empty ~file:resolved_path) ()
                     :: !parse_errors;
                   None)
              else
                try Some (parse_file resolved_path)
                with
                | Parser.Parse_error error ->
                    parse_errors :=
                      Diagnostic.error ~code:error.code ~message:error.message
                        ~span:error.span ()
                      :: !parse_errors;
                    None
                | Lexer.Lexer_error error ->
                    parse_errors :=
                      Diagnostic.error ~code:error.code ~message:error.message
                        ~span:error.span ()
                      :: !parse_errors;
                    None
            in
            match dependency_opt with
            | Some dependency ->
                collect_dependencies resolved_path dependency.syntax accumulated
                  seen stack parse_errors;
                accumulated := !accumulated @ [ dependency ]
            | None -> ())))
    (imported_module_names module_);
  match !stack with _ :: rest -> stack := rest | [] -> ()

let aliases_for (module_ : Ast.module_) =
  let aliases = Check_types.aliases () in
  List.iter
    (fun item ->
      match item with
      | Ast.Import import_ ->
          let target_module = Check_registry.module_key import_.module_name in
          let alias = Option.value ~default:import_.name import_.alias in
          let target_name = target_module ^ "::" ^ import_.name in
          Hashtbl.replace aliases.Check_types.names alias target_name;
          Hashtbl.replace aliases.Check_types.type_names alias target_name
      | _ -> ())
    module_.items;
  aliases

let rec check_source ~source_name ~contents ~options =
  let root_path =
    if source_name = "" then Filename.concat (Sys.getcwd ()) "_.pia"
    else canonical_path source_name
  in
  let root_source_name = if source_name = "" then root_path else source_name in
  let root_syntax = Parser.parse_source ~file:root_source_name contents in
  let root =
    {
      module_name = module_name_from_path root_path;
      module_path = root_path;
      module_source = contents;
      syntax = root_syntax;
    }
  in
  let accumulated = ref [] in
  let seen = ref [ canonical_path root_path ] in
  let stack = ref [] in
  let parse_errors = ref [] in
  collect_dependencies root_path root_syntax accumulated seen stack parse_errors;
  (match !parse_errors with
  | [] -> ()
  | errors -> raise (Check_error.Errors (List.rev errors)));
  let modules = !accumulated @ [ root ] in
  check_modules modules ~options

and check_modules modules ~options =
  Check_session.begin_compilation ~unseal:options.Check_session.unseal;
  let registry = Check_registry.registry () in
  let sources =
    Checker.expand_nested_modules
      (List.map
         (fun source ->
           ( Check_registry.module_key source.module_name,
             source.module_path,
             source.module_source,
             source.syntax ))
         modules)
  in
  let expanded_modules =
    List.map
      (fun (name, path, source, syntax) ->
        {
          module_name = name;
          module_path = path;
          module_source = source;
          syntax;
        })
      sources
  in
  List.iter
    (fun source ->
      let module_name = Check_registry.module_key source.module_name in
      Checker.register_module_shell registry module_name source.module_path
        source.syntax
      |> ignore)
    expanded_modules;
  List.iter
    (fun source ->
      Checker.register_type_shells registry
        (Check_registry.module_key source.module_name)
        source.syntax)
    expanded_modules;
  let aliases source = aliases_for source.syntax in
  List.iter
    (fun source ->
      Checker.complete_type_defs registry
        (Check_registry.module_key source.module_name)
        source.syntax (aliases source))
    expanded_modules;
  List.iter
    (fun (module_name, module_path, module_source, syntax) ->
      let source = { module_name; module_path; module_source; syntax } in
      Checker.register_traits registry
        [ (module_name, module_path, module_source, syntax) ]
        (aliases source))
    sources;
  List.iter
    (fun (module_name, module_path, module_source, syntax) ->
      let source = { module_name; module_path; module_source; syntax } in
      Checker.resolve_supertraits registry
        [ (module_name, module_path, module_source, syntax) ]
        (aliases source))
    sources;
  let sources_with_traits = Checker.expand_trait_impls registry sources in
  Checker.validate_supertrait_impls registry;
  let expanded_modules =
    List.map
      (fun (name, path, source, syntax) ->
        {
          module_name = name;
          module_path = path;
          module_source = source;
          syntax;
        })
      sources_with_traits
  in
  List.iter
    (fun source ->
      let exposed_all, exposed_names =
        Checker.expose_spec source.syntax.attributes
      in
      Checker.register_functions registry
        (Check_registry.module_key source.module_name)
        source.syntax (aliases source) exposed_names exposed_all)
    expanded_modules;
  List.iter
    (fun source ->
      Checker.register_values registry
        (Check_registry.module_key source.module_name)
        source.syntax (aliases source))
    expanded_modules;
  let checked =
    Checker.check_modules ~registry ~modules:sources_with_traits
      ~unseal:options.Check_session.unseal ~release:options.Check_session.release
      ~no_expose_all:options.Check_session.no_expose_all
      ~legacy_visibility:options.Check_session.legacy_visibility
  in
  let _inferred_requirements =
    Security_checks.check ~registry checked.modules
  in
  Trust_checks.check ~registry checked.modules;
  checked

let check_source_entries source_name contents options =
  check_source ~source_name ~contents ~options
