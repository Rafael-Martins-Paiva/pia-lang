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

(* Typed loader stages: lex/parse, read/parse, dependency collection
   and checking return stage results instead of raising through
   stages. Hard failures (cyclic/unknown imports) short-circuit as
   typed errors; per-dependency parse/contract errors accumulate and
   surface together at the end of collection, as before. The legacy
   raising entry points remain as thin wrappers for API compatibility;
   the driver consumes the staged entry point directly. *)

type 'a stage_result = ('a, Diagnostic.t list) result

let bind_stage result continue =
  match result with Ok value -> continue value | Error _ as failure -> failure

let lex_parse_stage file contents : Ast.module_ stage_result =
  try Ok (Parser.parse_source ~file contents)
  with
  | Parser.Parse_error error ->
      Error
        [
          Diagnostic.error ~code:error.code ~message:error.message
            ~span:error.span ();
        ]
  | Lexer.Lexer_error error ->
      Error
        [
          Diagnostic.error ~code:error.code ~message:error.message
            ~span:error.span ();
        ]
  | exception_ ->
      Error
        [
          Diagnostic.error ~code:"E_INTERNAL"
            ~message:(Printexc.to_string exception_) ();
        ]

let read_parse_stage path : source_module stage_result =
  match read_file path with
  | Error message ->
      Error
        [
          Diagnostic.error ~code:"E_IO" ~message
            ~span:(Span.empty ~file:path) ();
        ]
  | Ok contents ->
      (match lex_parse_stage path contents with
      | Ok syntax ->
          Ok
            {
              module_name = module_name_from_path path;
              module_path = path;
              module_source = contents;
              syntax;
            }
      | Error _ as failure -> failure)

let contract_stage trust_config path : source_module stage_result =
  match read_file path with
  | Error message ->
      Error
        [
          Diagnostic.error ~code:"E_IO" ~message
            ~span:(Span.empty ~file:path) ();
        ]
  | Ok contents -> (
      match Contract_trust.verify_contents trust_config ~path ~contents with
      | Error error ->
          Error
            [
              Diagnostic.error ~code:error.Contract_trust.code
                ~message:error.message ~span:(Span.empty ~file:path) ();
            ]
      | Ok () ->
          try
            let contract_module_name, contents, syntax =
              Contract_load.load_file path
            in
            Ok
              {
                module_name = contract_module_name;
                module_path = path;
                module_source = contents;
                syntax;
              }
          with Contract_load.Load_error message ->
            Error
              [
                Diagnostic.error ~code:"E_CONTRACT" ~message
                  ~span:(Span.empty ~file:path) ();
              ])

let rec imported_module_names (module_ : Ast.module_) =
  List.concat_map
    (fun item ->
      match item with
      | Ast.Import import_ -> [ import_.module_name ]
      | Ast.Submodule nested -> imported_module_names nested
      | _ -> [])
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

(* Transitive dependency roots (name -> absolute root), memoised per
   project manifest content: collect_resolved walks and hashes trees,
   so it must not run per import. The manifest hash keys the cache so
   an edited pia.toml in the same process never serves stale roots. *)
let transitive_deps_cache : (string, (string * string) list) Hashtbl.t =
  Hashtbl.create 4

let transitive_deps (project : Project.project) =
  let key =
    project.Project.project_root
    ^ ":"
    ^ (match read_file project.Project.toml_path with
       | Ok contents -> Sha256.hex contents
       | Error _ -> "")
  in
  match Hashtbl.find_opt transitive_deps_cache key with
  | Some deps -> deps
  | None ->
      let deps =
        match Project.collect_resolved project with
        | Ok resolved ->
            List.map
              (fun (entry, root) -> (entry.Project.entry_name, root))
              resolved
        | Error _ -> []
      in
      Hashtbl.replace transitive_deps_cache key deps;
      deps

let find_dependency project_opt current_path module_name =
  let from_project =
    match project_opt with
    | None -> None
    | Some (project : Project.project) -> (
        let components = String.split_on_char '.' module_name in
        match components with
        | [] -> None
        | first :: _nested_components -> (
            (* Solved (collect_resolved) roots win over per-manifest
               roots: the solver may re-resolve a registry dep to a
               combined-constraint version different from the direct
               manifest's single-requirement pick. *)
            let roots =
              transitive_deps project
              @ List.map
                  (fun dep -> (dep.Project.dep_name, dep.Project.dep_root))
                  project.Project.dependencies
            in
            match List.find_opt (fun (name, _) -> name = first) roots with
            | None -> None
            | Some (_, dep_root) ->
                let relative =
                  String.concat Filename.dir_sep components ^ ".pia"
                in
                let candidate = Filename.concat dep_root relative in
                if Sys.file_exists candidate then Some candidate else None))
  in
  match from_project with
  | Some _ as found -> found
  | None -> (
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
                match lex_parse_stage flat_file_path source with
                | Ok syntax -> Some syntax
                | Error _ -> None
              in
              if nested_components = [] then Some flat_file_path
              else if
                (match syntax_opt with
                | Some syntax ->
                    nested_module_components nested_components syntax.items
                | None -> true)
              then Some flat_file_path
              else None
            else None)

let rec collect_stage project_opt trust_config current_path (module_ : Ast.module_) accumulated seen
    stack parse_errors : unit stage_result =
  if List.mem current_path !stack then
    Error
      [
        Diagnostic.error ~code:"E_IMPORT_UNKNOWN_MODULE"
          ~message:"cyclic module import" ();
      ]
  else begin
    stack := current_path :: !stack;
    let outcome : unit stage_result ref = ref (Ok ()) in
    List.iter
      (fun module_name ->
        if !outcome = Ok () then begin
          let relative =
            String.concat Filename.dir_sep (String.split_on_char '.' module_name)
          in
          let local_path =
            Filename.concat (Filename.dirname current_path) (relative ^ ".pia")
          in
          let dependency_path =
            match find_dependency project_opt current_path module_name with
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
              outcome :=
                Error
                  [
                    Diagnostic.error ~code:"E_IMPORT_UNKNOWN_MODULE"
                      ~message:
                        ("unknown module `" ^ module_name ^ "`; expected `"
                        ^ local_path ^ "` or shipped `" ^ relative
                        ^ ".pia`")
                      ();
                  ]
          | Some (resolved_path, from_contract) ->
              let canonical = canonical_path resolved_path in
              if not (List.mem canonical !seen) then begin
                seen := canonical :: !seen;
                let dep_stage =
                  if from_contract then
                    contract_stage trust_config resolved_path
                  else read_parse_stage resolved_path
                in
                (match dep_stage with
                | Error diags -> parse_errors := diags @ !parse_errors
                | Ok dependency -> (
                    match
                      collect_stage project_opt trust_config resolved_path dependency.syntax
                        accumulated seen stack parse_errors
                    with
                    | Ok () ->
                        accumulated := !accumulated @ [ dependency ]
                    | Error _ as failure -> outcome := failure))
              end)
        end)
      (imported_module_names module_);
    (match !stack with _ :: rest -> stack := rest | [] -> ());
    !outcome
  end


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

let validate_dep_caps project_opt checked =
  match project_opt with
  | None -> Ok checked
  | Some (project : Project.project) ->
      let inferred =
        Security_checks.check ~registry:checked.Checker.registry
          checked.modules
      in
      let known_caps =
        [
          "fs"; "net"; "rng"; "db"; "env"; "stdio"; "time"; "plugin";
          "crypto"; "process"; "unsafe"; "root_capability";
        ]
      in
      let normalize_grant_verb verb =
        let verb = String.trim verb in
        let length = String.length verb in
        if length >= 2 && verb.[0] = '"' && verb.[length - 1] = '"' then
          String.sub verb 1 (length - 2)
        else verb
      in
      let granted_caps dep_name =
        match List.assoc_opt dep_name project.Project.grants with
        | None -> []
        | Some grants ->
            List.filter_map
              (fun grant ->
                match
                  String.split_on_char '.'
                    (normalize_grant_verb grant.Project.grant_verb)
                with
                | "filesystem" :: _ -> Some "fs"
                | cap :: _ when List.mem cap known_caps -> Some cap
                | _ -> None)
              grants
      in
      (* Library-level privilege grants: a `[permissions.<dep>]` verb
         names a privilege (`filesystem.write`), a legacy cap-dotted
         verb (`fs.read`), a whole domain (`filesystem`), or a full
         bounded entry (`"filesystem.write(max_bytes=4096)"`). Scope
         strings fill string-list parameters (`names`, `hosts`,
         `commands`) the required privilege declares. *)
      let privilege_domain name =
        match String.split_on_char '.' name with domain :: _ -> domain | [] -> ""
      in
      let grant_covers (verb, scopes) required =
        let verb = normalize_grant_verb verb in
        let head =
          match String.split_on_char '(' verb with h :: _ -> h | [] -> verb
        in
        let canonical =
          match String.split_on_char '.' (String.trim head) with
          | [ domain; operation ] ->
              let domain = if domain = "fs" then "filesystem" else domain in
              domain ^ "." ^ operation
          | [ domain ] -> if domain = "fs" then "filesystem" else domain
          | _ -> String.trim head
        in
        if
          canonical <> required.Check_attributes.priv_name
          && canonical <> privilege_domain required.Check_attributes.priv_name
        then false
        else
          let parsed_params =
            match Check_attributes.privileges_of_string_opt verb with
            | Some [ grant ]
              when grant.Check_attributes.priv_name
                   = required.Check_attributes.priv_name ->
                grant.Check_attributes.priv_params
            | _ -> []
          in
          let scope_params =
            if scopes = [] then []
            else
              List.filter_map
                (fun (param_name, value) ->
                  if List.mem_assoc param_name parsed_params then None
                  else
                    match value with
                    | Check_attributes.PStrList _ ->
                        Some
                          ( param_name,
                            Check_attributes.PStrList scopes )
                    | _ -> None)
                required.Check_attributes.priv_params
          in
          Check_attributes.call_missing
            [ required ]
            [
              {
                Check_attributes.priv_name = required.Check_attributes.priv_name;
                priv_params = parsed_params @ scope_params;
              };
            ]
          = []
      in
      let granted_privileges dep_name =
        match List.assoc_opt dep_name project.Project.grants with
        | None -> []
        | Some grants ->
            List.map
              (fun grant -> (grant.Project.grant_verb, grant.Project.grant_scopes))
              grants
      in
      let violations = ref [] in
      List.iter
        (fun (checked_module : Checker.checked_module) ->
          (* Direct and transitive dependency roots both participate
             in grant validation; [permissions.<name>] is keyed by the
             resolved package name either way. *)
          let dep_roots =
            List.map
              (fun dep -> (dep.Project.dep_name, dep.Project.dep_root))
              project.Project.dependencies
            @ transitive_deps project
          in
          let dep_name =
            let dep_roots =
              List.sort
                (fun (_, left) (_, right) ->
                  compare (String.length right) (String.length left))
                dep_roots
            in
            match
              List.find_opt
                (fun (_, root) ->
                  String.starts_with ~prefix:(root ^ "/")
                    checked_module.Checker.checked_module_path)
                dep_roots
            with
            | Some (name, _) -> Some name
            | None -> None
          in
          match dep_name with
          | None -> ()
          | Some dep_name ->
              let allowed = granted_caps dep_name in
              let allowed_privileges = granted_privileges dep_name in
              List.iter
                (fun checked_function ->
                  let qualified =
                    checked_function.Checker.checked_function_info
                      .func_qualified_name
                  in
                  let caps =
                    match Hashtbl.find_opt inferred qualified with
                    | Some requirements -> requirements.Security_checks.caps
                    | None -> []
                  in
                  let required_privileges =
                    match
                      checked_function.Checker.checked_function_info
                        .func_privileges
                    with
                    | Some declared -> declared
                    | None -> (
                        match Hashtbl.find_opt inferred qualified with
                        | Some requirements -> requirements.Security_checks.privs
                        | None -> [])
                  in
                  List.iter
                    (fun required ->
                      if
                        not
                          (List.exists
                             (fun grant -> grant_covers grant required)
                             allowed_privileges)
                      then
                        violations :=
                          Diagnostic.error ~code:"E_PRIVILEGE_NOT_GRANTED"
                            ~message:
                              ("dependency `" ^ dep_name
                              ^ "` requires privilege `"
                              ^ Check_attributes.privilege_string required
                              ^ "` not granted in pia.toml [permissions."
                              ^ dep_name
                              ^ "] (grant `"
                              ^ required.Check_attributes.priv_name ^ "`)"
                              ^ "")
                            ~span:
                              (Span.point
                                 ~file:checked_module.Checker.checked_module_path
                                 ~line:1 ~column:1 ~offset:0)
                            ()
                          :: !violations)
                    required_privileges;
                  List.iter
                    (fun cap ->
                      if not (List.mem cap allowed) then
                        violations :=
                          Diagnostic.error ~code:"E_LOCK_CAP_NOT_GRANTED"
                            ~message:
                              ("dependency `" ^ dep_name
                              ^ "` requires capability `" ^ cap
                               ^ "` not granted in pia.toml [permissions." ^ dep_name ^ "]")
                            ~span:
                              (Span.point
                                 ~file:checked_module.Checker.checked_module_path
                                 ~line:1 ~column:1 ~offset:0)
                            ()
                          :: !violations)
                    caps)
                checked_module.Checker.checked_functions)
        checked.modules;
      (match !violations with [] -> Ok checked | _ -> Error (List.rev !violations))

let rec check_source_stage ~source_name ~contents ~options =
  let root_path =
    if source_name = "" then Filename.concat (Sys.getcwd ()) "_.pia"
    else canonical_path source_name
  in
  let root_source_name = if source_name = "" then root_path else source_name in
  bind_stage (lex_parse_stage root_source_name contents) (fun root_syntax ->
      match Project.discover_project (Filename.dirname root_path) with
      | Error _ as failure -> failure
      | Ok project_opt ->
          bind_stage
            (match project_opt with
            | None -> Ok ()
            | Some project -> Project.verify_project project)
            (fun () ->
              match
                Contract_trust.load_config
                  ~trust_roots:options.Check_session.trust_roots
                  ~trust_revocations:options.Check_session.trust_revocations
                  ~require_signed:
                    (options.Check_session.strict
                    || options.Check_session.release
                    || (match project_opt with
                        | Some project ->
                            Option.value ~default:false project.Project.strict
                        | None -> false))
              with
              | Error error ->
                  Error
                    [
                      Diagnostic.error ~code:error.Contract_trust.code
                        ~message:error.message
                        ~span:(Span.empty ~file:root_path) ();
                    ]
              | Ok trust_config ->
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
              bind_stage
                (collect_stage project_opt trust_config root_path root_syntax accumulated
                   seen stack parse_errors)
                (fun () ->
                  match !parse_errors with
                  | [] ->
                      check_modules_stage_with_project project_opt
                        (!accumulated @ [ root ]) ~options
                  | _ -> Error (List.rev !parse_errors))))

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
  let sources = Checker.expand_async_defs sources in
  let sources_with_traits =
    Checker.expand_trait_impls registry
      ~strict:(options.Check_session.strict || options.Check_session.release)
      sources
  in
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
  Checker.validate_type_param_constraints registry
    (List.map
       (fun source ->
         ( Check_registry.module_key source.module_name,
           source.syntax,
           aliases source ))
       expanded_modules);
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
    Security_checks.check ~registry
      ~strict:
        (options.Check_session.strict || options.Check_session.release)
      checked.modules
  in
  Trust_checks.check ~registry checked.modules;
  checked

and check_modules_stage modules ~options =
  try Ok (check_modules modules ~options)
  with
  | Check_error.Errors diagnostics -> Error diagnostics
  | Check_error.Check_error error ->
      Error [ Check.diagnostic_of_error error ]
  | exception_ ->
      Error
        [
          Diagnostic.error ~code:"E_INTERNAL"
            ~message:(Printexc.to_string exception_) ();
        ]

(* Legacy raising entry point, retained for API compatibility with
   direct Loader.check_source callers (tests); new code should use
   check_source_stage. *)
and check_modules_stage_with_project project_opt modules ~options =
  let options =
    {
      options with
      Check_session.strict =
        options.Check_session.release
        || (match project_opt with
            | Some project -> (
                match project.Project.strict with
                | Some explicit -> explicit
                | None -> options.Check_session.strict)
            | None -> options.Check_session.strict);
    }
  in
  match check_modules_stage modules ~options with
  | Error _ as failure -> failure
  | Ok checked -> validate_dep_caps project_opt checked

let check_source ~source_name ~contents ~options =
  match check_source_stage ~source_name ~contents ~options with
  | Ok checked -> checked
  | Error [ diagnostic ] ->
      raise
        (Check_error.Check_error
           {
             Check_error.code = diagnostic.Diagnostic.code;
             message = diagnostic.Diagnostic.message;
             span = diagnostic.Diagnostic.span;
             notes = diagnostic.Diagnostic.notes;
             hints = diagnostic.Diagnostic.hints;
           })
  | Error diagnostics -> raise (Check_error.Errors diagnostics)

let check_source_entries source_name contents options =
  check_source ~source_name ~contents ~options
