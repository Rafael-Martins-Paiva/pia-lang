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
  let absolute =
    if Filename.is_relative path then Filename.concat (Sys.getcwd ()) path
    else path
  in
  (* Lexical normalisation ("."/".." resolved without touching the
     filesystem) so the same file reached through different relative
     spellings keys identically in the seen/logical maps. *)
  let components =
    List.filter
      (fun c -> c <> "" && c <> ".")
      (String.split_on_char '/' absolute)
  in
  let rec fold accumulated = function
    | [] -> List.rev accumulated
    | ".." :: rest -> (
        match accumulated with
        | _ :: popped -> fold popped rest
        | [] -> fold [] rest)
    | component :: rest -> fold (component :: accumulated) rest
  in
  "/" ^ String.concat "/" (fold [] components)

let path_components path =
  List.filter (fun c -> c <> "") (String.split_on_char '/' path)

let dotted_join = String.concat "."

let parent_logical logical =
  let components = String.split_on_char '.' logical in
  match List.rev components with
  | [] | [ _ ] -> ""
  | _ :: reversed_parent -> dotted_join (List.rev reversed_parent)

let append_logical prefix suffix =
  match (prefix, suffix) with "", s -> s | p, "" -> p | p, s -> p ^ "." ^ s

let chop_module_suffix path =
  match Filename.chop_suffix_opt ~suffix:".pia" path with
  | Some base -> base
  | None -> (
      match Filename.chop_suffix_opt ~suffix:".piai" path with
      | Some base -> base
      | None -> path)

(* Typed loader stages: lex/parse, read/parse, dependency collection
   and checking return stage results instead of raising through
   stages. Hard failures (cyclic/unknown imports) short-circuit as
   typed errors; per-dependency parse/contract errors accumulate and
   surface together at the end of collection, as before. *)

type 'a stage_result = ('a, Diagnostic.t list) result

let bind_stage result continue =
  match result with Ok value -> continue value | Error _ as failure -> failure

let lex_parse_stage file contents : Ast.module_ stage_result =
  try Ok (Parser.parse_source ~file contents) with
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
            ~message:(Printexc.to_string exception_)
            ();
        ]

let read_parse_stage path logical_name : source_module stage_result =
  match read_file path with
  | Error message ->
      Error
        [
          Diagnostic.error ~code:"E_IO" ~message ~span:(Span.empty ~file:path)
            ();
        ]
  | Ok contents -> (
      match lex_parse_stage path contents with
      | Ok syntax ->
          Ok
            {
              module_name = logical_name;
              module_path = path;
              module_source = contents;
              syntax;
            }
      | Error _ as failure -> failure)

let contract_stage trust_config path logical_name : source_module stage_result =
  match read_file path with
  | Error message ->
      Error
        [
          Diagnostic.error ~code:"E_IO" ~message ~span:(Span.empty ~file:path)
            ();
        ]
  | Ok contents -> (
      match Contract_trust.verify_contents trust_config ~path ~contents with
      | Error error ->
          Error
            [
              Diagnostic.error ~code:error.Contract_trust.code
                ~message:error.message ~span:(Span.empty ~file:path) ();
            ]
      | Ok () -> (
          try
            let _contract_module_name, contents, syntax =
              Contract_load.load_file path
            in
            Ok
              {
                module_name = logical_name;
                module_path = path;
                module_source = contents;
                syntax;
              }
          with Contract_load.Load_error message ->
            Error
              [
                Diagnostic.error ~code:"E_CONTRACT" ~message
                  ~span:(Span.empty ~file:path) ();
              ]))

let rec imported_module_names (module_ : Ast.module_) =
  List.concat_map
    (fun item ->
      match item with
      | Ast.Import import_ -> [ import_.module_name ]
      | Ast.Submodule nested -> imported_module_names nested
      | _ -> [])
    module_.items

(* Imports with the logical dotted prefix of the module that owns
   them (the file module, or file::nested path while descending),
   so collection can resolve each spelling against the right
   importer and rewrite it to the canonical logical name. *)
type located_import = { imp_prefix : string; imp_decl : Ast.import_decl }

let rec imported_modules ~prefix (module_ : Ast.module_) =
  List.concat_map
    (fun item ->
      match item with
      | Ast.Import import_ -> [ { imp_prefix = prefix; imp_decl = import_ } ]
      | Ast.Submodule nested ->
          let nested_prefix =
            match nested.Ast.name with
            | Some name -> append_logical prefix name
            | None -> prefix
          in
          imported_modules ~prefix:nested_prefix nested
      | _ -> [])
    module_.items

(* Replace every import's module name by the canonical logical name
   recorded during collection, keyed by (owner prefix, spelling). *)
let rewrite_imports rewrites prefix (module_ : Ast.module_) =
  let rec items prefix item_list =
    List.map
      (fun item ->
        match item with
        | Ast.Import import_ ->
            let module_name =
              match Hashtbl.find_opt rewrites (prefix, import_.module_name) with
              | Some logical -> logical
              | None -> import_.module_name
            in
            Ast.Import { import_ with Ast.module_name }
        | Ast.Submodule nested ->
            let nested_prefix =
              match nested.Ast.name with
              | Some name -> append_logical prefix name
              | None -> prefix
            in
            Ast.Submodule
              { nested with Ast.items = items nested_prefix nested.Ast.items }
        | other -> other)
      item_list
  in
  { module_ with Ast.items = items prefix module_.items }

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
  (* SECURITY: cwd/stdlib is deliberately not a stdlib root — a project
     checked out by a victim must not shadow std_crypto/std_net/etc. for
     every program built while cd'd into it. Project-local modules can
     still shadow the stdlib through the package/import resolution
     itself (PIA_STDLIB remains the explicit embedding override). *)
  let local = [] in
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
let transitive_deps_cache : (string, (string * string * string) list) Hashtbl.t
    =
  Hashtbl.create 4

let transitive_deps (project : Project.project) =
  let key =
    project.Project.project_root ^ ":"
    ^
    match read_file project.Project.toml_path with
    | Ok contents -> Sha256.hex contents
    | Error _ -> ""
  in
  match Hashtbl.find_opt transitive_deps_cache key with
  | Some deps -> deps
  | None ->
      let deps =
        match Project.collect_resolved project with
        | Ok resolved ->
            List.map
              (fun (entry, root) ->
                ( entry.Project.entry_name,
                  root,
                  Project.source_root_of_package root ))
              resolved
        | Error _ -> []
      in
      Hashtbl.replace transitive_deps_cache key deps;
      deps

(* ---- import anchors -------------------------------------------------- *)

type anchor_kind = Dependency_anchor | Own_anchor

type anchor = {
  anchor_name : string; (* dependency name; "" for the own package *)
  anchor_root : string; (* normalised absolute import root *)
  anchor_kind : anchor_kind;
}

let dep_anchors (project : Project.project) =
  (* Solved (collect_resolved) roots win over per-manifest roots:
     the solver may re-resolve a registry dep to a
     combined-constraint version different from the direct
     manifest's single-requirement pick. Every matching root is
     tried in order, so a root missing the file falls through to
     the next. *)
  let from_roots roots =
    List.filter_map
      (fun (name, _package_root, source_root) ->
        if source_root = "" then None
        else
          Some
            {
              anchor_name = name;
              anchor_root = source_root;
              anchor_kind = Dependency_anchor;
            })
      roots
  in
  from_roots (transitive_deps project)
  @ from_roots
      (List.map
         (fun dep ->
           ( dep.Project.dep_name,
             dep.Project.dep_root,
             Project.source_root_of_package dep.Project.dep_root ))
         project.Project.dependencies)

let own_anchor_of (project : Project.project) =
  {
    anchor_name = "";
    anchor_root = Project.source_root project;
    anchor_kind = Own_anchor;
  }

let anchors_for_project project_opt =
  match project_opt with
  | None -> ([], None)
  | Some project ->
      let own = own_anchor_of project in
      (dep_anchors project @ [ own ], Some own)

(* Logical dotted name of a source file under an anchor root:
   the path relative to the root, suffix stripped. The longest
   matching root wins (a dependency vendored inside the project
   tree keeps its own identity). *)
let logical_of_path anchors path =
  let candidate = path_components (chop_module_suffix (canonical_path path)) in
  let best : (int * string) option ref = ref None in
  List.iter
    (fun anchor ->
      let root = path_components (canonical_path anchor.anchor_root) in
      let root_length = List.length root in
      if List.length candidate > root_length then
        let prefix_matches =
          List.for_all2 ( = ) root
            (List.init root_length (fun i -> List.nth candidate i))
        in
        if prefix_matches then
          let rest =
            List.init
              (List.length candidate - root_length)
              (fun i -> List.nth candidate (root_length + i))
          in
          let score = root_length in
          match !best with
          | Some (best_score, _) when best_score >= score -> ()
          | _ -> best := Some (score, dotted_join rest))
    anchors;
  match !best with Some (_, logical) -> Some logical | None -> None

let contract_sibling path =
  match Filename.chop_suffix_opt ~suffix:".pia" path with
  | Some base -> base ^ ".piai"
  | None -> path ^ ".piai"

let source_or_contract_exists path =
  Sys.file_exists path || Sys.file_exists (contract_sibling path)

let find_stdlib_candidate relative =
  let rec scan_source = function
    | [] -> None
    | root :: rest ->
        let path = Filename.concat root (relative ^ ".pia") in
        if Sys.file_exists path then Some path else scan_source rest
  in
  let rec scan_contract = function
    | [] -> None
    | root :: rest ->
        let contract = Filename.concat root (relative ^ ".piai") in
        if Sys.file_exists contract then
          Some (Filename.concat root (relative ^ ".pia"))
        else scan_contract rest
  in
  match scan_source stdlib_roots with
  | Some _ as found -> found
  | None -> scan_contract stdlib_roots

type resolution_via =
  | Via_dependency
  | Via_own_anchor
  | Via_file_fallback
  | Via_stdlib

type resolved_import = {
  r_path : string; (* desired .pia path (may only exist as .piai) *)
  r_logical : string; (* canonical logical name the import targets *)
  r_file_logical : string;
      (* logical name of the file itself: differs from [r_logical]
         only for a flat file found holding the target as a nested
         module, where the file registers under its own name and
         the checker expansion yields the nested one *)
  r_via : resolution_via;
}

let resolve_import anchors own_anchor current_path importer_logical spelling =
  let components = String.split_on_char '.' spelling in
  match components with
  | [] -> None
  | first :: nested_components -> (
      let relative_pia = String.concat Filename.dir_sep components ^ ".pia" in
      let try_anchor anchor =
        let candidate = Filename.concat anchor.anchor_root relative_pia in
        if source_or_contract_exists candidate then
          Some
            {
              r_path = candidate;
              r_logical = spelling;
              r_file_logical = spelling;
              r_via =
                (match anchor.anchor_kind with
                | Dependency_anchor -> Via_dependency
                | Own_anchor -> Via_own_anchor);
            }
        else None
      in
      let dep_attempt =
        List.find_map
          (fun anchor ->
            if
              anchor.anchor_kind = Dependency_anchor
              && anchor.anchor_name = first
            then try_anchor anchor
            else None)
          anchors
      in
      let own_attempt =
        match own_anchor with None -> None | Some anchor -> try_anchor anchor
      in
      match dep_attempt with
      | Some _ as found -> found
      | None -> (
          match own_attempt with
          | Some _ as found -> found
          | None -> (
              let directory = Filename.dirname current_path in
              let fallback_logical path =
                match logical_of_path anchors path with
                | Some logical -> logical
                | None ->
                    append_logical (parent_logical importer_logical) spelling
              in
              let nested_file_path = Filename.concat directory relative_pia in
              if source_or_contract_exists nested_file_path then
                Some
                  {
                    r_path = nested_file_path;
                    r_logical = fallback_logical nested_file_path;
                    r_file_logical = fallback_logical nested_file_path;
                    r_via = Via_file_fallback;
                  }
              else
                let flat_file_path =
                  Filename.concat directory (first ^ ".pia")
                in
                let flat_attempt =
                  if not (source_or_contract_exists flat_file_path) then None
                  else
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
                    let nested_ok =
                      match nested_components with
                      | [] -> true
                      | _ -> (
                          match syntax_opt with
                          | Some syntax ->
                              nested_module_components nested_components
                                syntax.items
                          | None -> true)
                    in
                    if not nested_ok then None
                    else
                      let base_logical =
                        match logical_of_path anchors flat_file_path with
                        | Some logical -> logical
                        | None ->
                            append_logical
                              (parent_logical importer_logical)
                              first
                      in
                      let logical =
                        append_logical base_logical
                          (dotted_join nested_components)
                      in
                      Some
                        {
                          r_path = flat_file_path;
                          r_logical = logical;
                          r_file_logical = base_logical;
                          r_via = Via_file_fallback;
                        }
                in
                match flat_attempt with
                | Some _ as found -> found
                | None -> (
                    match
                      find_stdlib_candidate
                        (String.concat Filename.dir_sep components)
                    with
                    | Some path ->
                        Some
                          {
                            r_path = path;
                            r_logical = spelling;
                            r_file_logical = spelling;
                            r_via = Via_stdlib;
                          }
                    | None -> None))))

let find_dependency project_opt current_path module_name =
  let anchors, own_anchor = anchors_for_project project_opt in
  match
    resolve_import anchors own_anchor current_path
      (module_name_from_path current_path)
      module_name
  with
  | Some resolved -> Some resolved.r_path
  | None -> None

let rec collect_stage anchors own_anchor trust_config current_path
    current_logical (module_ : Ast.module_) accumulated seen known_logical stack
    parse_errors load_warnings : Ast.module_ stage_result =
  let current_canonical = canonical_path current_path in
  if List.mem current_canonical !stack then
    Error
      [
        Diagnostic.error ~code:"E_IMPORT_UNKNOWN_MODULE"
          ~message:("cyclic module import involving `" ^ current_path ^ "`")
          ();
      ]
  else (
    stack := current_canonical :: !stack;
    let outcome : Ast.module_ stage_result ref = ref (Ok module_) in
    let rewrites : (string * string, string) Hashtbl.t = Hashtbl.create 16 in
    List.iter
      (fun located ->
        match !outcome with
        | Error _ -> ()
        | Ok _ -> (
            let import_ = located.imp_decl in
            let spelling = import_.module_name in
            let fail code message =
              outcome :=
                Error [ Diagnostic.error ~code ~message ?span:import_.span () ]
            in
            match
              resolve_import anchors own_anchor current_path located.imp_prefix
                spelling
            with
            | None ->
                let relative =
                  String.concat Filename.dir_sep
                    (String.split_on_char '.' spelling)
                in
                let local_path =
                  Filename.concat
                    (Filename.dirname current_path)
                    (relative ^ ".pia")
                in
                let expected =
                  match own_anchor with
                  | Some anchor ->
                      Filename.concat anchor.anchor_root (relative ^ ".pia")
                      :: [ local_path ]
                  | None -> [ local_path ]
                in
                fail "E_IMPORT_UNKNOWN_MODULE"
                  ("unknown module `" ^ spelling ^ "`; expected `"
                  ^ String.concat "`, `" expected
                  ^ "` or shipped `" ^ relative ^ ".pia`")
            | Some resolved -> (
                Hashtbl.replace rewrites
                  (located.imp_prefix, spelling)
                  resolved.r_logical;
                (* File-relative resolution inside the importer's own
                   package is deprecated in favour of the package-root
                   spelling; outside the package (dependencies, no
                   manifest, stdlib) it stays silent legacy behaviour. *)
                let under_own =
                  match own_anchor with
                  | Some anchor ->
                      logical_of_path [ anchor ] resolved.r_path <> None
                  | None -> false
                in
                if
                  resolved.r_via = Via_file_fallback
                  && under_own
                  && resolved.r_logical <> spelling
                then
                  load_warnings :=
                    Diagnostic.warning ~code:"W_IMPORT_FILE_RELATIVE"
                      ~message:
                        ("module `" ^ spelling
                       ^ "` resolved relative to the importing file; use the \
                          package-root name `" ^ resolved.r_logical ^ "`")
                      ?span:import_.span
                      ~hints:
                        [
                          "prefer imports from the package root (see [package] \
                           src in pia.toml)";
                        ]
                      ()
                    :: !load_warnings;
                let resolved_source =
                  if Sys.file_exists resolved.r_path then
                    Some (resolved.r_path, false)
                  else if Sys.file_exists (contract_sibling resolved.r_path)
                  then Some (contract_sibling resolved.r_path, true)
                  else None
                in
                match resolved_source with
                | None ->
                    fail "E_IMPORT_UNKNOWN_MODULE"
                      ("unknown module `" ^ spelling ^ "`")
                | Some (resolved_path, from_contract) -> (
                    let canonical = canonical_path resolved_path in
                    if List.mem canonical !stack then
                      fail "E_IMPORT_UNKNOWN_MODULE"
                        ("cyclic module import of `" ^ spelling ^ "`")
                    else
                      match
                        Hashtbl.find_opt known_logical resolved.r_file_logical
                      with
                      | Some existing when existing <> canonical ->
                          fail "E_IMPORT_DUPLICATE_MODULE"
                            ("logical module `" ^ resolved.r_file_logical
                           ^ "` is defined by both `" ^ existing ^ "` and `"
                           ^ canonical ^ "`")
                      | _ ->
                          Hashtbl.replace known_logical resolved.r_file_logical
                            canonical;
                          if not (List.mem canonical !seen) then (
                            seen := canonical :: !seen;
                            let dep_stage =
                              if from_contract then
                                contract_stage trust_config resolved_path
                                  resolved.r_file_logical
                              else
                                read_parse_stage resolved_path
                                  resolved.r_file_logical
                            in
                            match dep_stage with
                            | Error diags ->
                                parse_errors := diags @ !parse_errors
                            | Ok dependency -> (
                                match
                                  collect_stage anchors own_anchor trust_config
                                    resolved_path resolved.r_file_logical
                                    dependency.syntax accumulated seen
                                    known_logical stack parse_errors
                                    load_warnings
                                with
                                | Ok rewritten_syntax ->
                                    accumulated :=
                                      !accumulated
                                      @ [
                                          {
                                            dependency with
                                            syntax = rewritten_syntax;
                                          };
                                        ]
                                | Error _ as failure -> outcome := failure))))))
      (imported_modules ~prefix:current_logical module_);
    (match !stack with _ :: rest -> stack := rest | [] -> ());
    match !outcome with
    | Error _ as failure -> failure
    | Ok _ -> Ok (rewrite_imports rewrites current_logical module_))

let aliases_for registry (module_ : Ast.module_) =
  let aliases = Check_types.aliases () in
  List.iter
    (fun item ->
      match item with
      | Ast.Import import_ ->
          let target_module = Check_registry.module_key import_.module_name in
          let alias = Option.value ~default:import_.name import_.alias in
          (* Through facades: resolve to the origin-qualified name so
             nominal type identity and declarations line up. *)
          let target_name =
            Check_registry.canonical registry
              (target_module ^ "::" ^ import_.name)
          in
          Hashtbl.replace aliases.Check_types.names alias target_name;
          Hashtbl.replace aliases.Check_types.type_names alias target_name
      | _ -> ())
    module_.items;
  aliases

let validate_dep_caps project_opt checked =
  match project_opt with
  | None -> Ok checked
  | Some (project : Project.project) -> (
      let inferred =
        Security_checks.check ~registry:checked.Checker.registry checked.modules
      in
      let known_caps =
        [
          "fs";
          "net";
          "rng";
          "db";
          "env";
          "stdio";
          "time";
          "plugin";
          "crypto";
          "process";
          "unsafe";
          "root_capability";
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
        match String.split_on_char '.' name with
        | domain :: _ -> domain
        | [] -> ""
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
                        Some (param_name, Check_attributes.PStrList scopes)
                    | _ -> None)
                required.Check_attributes.priv_params
          in
          Check_attributes.call_missing [ required ]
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
              (fun grant ->
                (grant.Project.grant_verb, grant.Project.grant_scopes))
              grants
      in
      let violations = ref [] in
      List.iter
        (fun (checked_module : Checker.checked_module) ->
          (* Direct and transitive dependency roots both participate
             in grant validation; [permissions.<name>] is keyed by the
             resolved package name either way. *)
          (* Normalize both sides before the prefix match: a dep root
             spelled with `./`, `../` or duplicate separators must not
             silently miss its module (which would skip grant
             validation entirely). *)
          let dep_roots =
            List.map
              (fun (name, root) -> (name, Project.normalize_absolute root))
              (List.map
                 (fun dep -> (dep.Project.dep_name, dep.Project.dep_root))
                 project.Project.dependencies
              @ List.map
                  (fun (name, root, _source_root) -> (name, root))
                  (transitive_deps project))
          in
          let dep_name =
            let dep_roots =
              List.sort
                (fun (_, left) (_, right) ->
                  compare (String.length right) (String.length left))
                dep_roots
            in
            let module_path =
              Project.normalize_absolute
                checked_module.Checker.checked_module_path
            in
            match
              List.find_opt
                (fun (_, root) ->
                  String.starts_with ~prefix:(root ^ "/") module_path)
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
                        | Some requirements ->
                            requirements.Security_checks.privs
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
                              ^ dep_name ^ "] (grant `"
                              ^ required.Check_attributes.priv_name ^ "`)" ^ ""
                              )
                            ~span:
                              (Span.point
                                 ~file:
                                   checked_module.Checker.checked_module_path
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
                             ^ "` not granted in pia.toml [permissions."
                             ^ dep_name ^ "]")
                            ~span:
                              (Span.point
                                 ~file:
                                   checked_module.Checker.checked_module_path
                                 ~line:1 ~column:1 ~offset:0)
                            ()
                          :: !violations)
                    caps)
                checked_module.Checker.checked_functions)
        checked.modules;
      match !violations with
      | [] -> Ok checked
      | _ -> Error (List.rev !violations))

let rec check_source_stage ~source_name ~contents ~options =
  (* Expression spans are registered by the parser for this
     compilation; drop any left over from a previous one (e.g. in
     long-lived LSP sessions) before parsing starts. *)
  Ast.clear_expression_spans ();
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
                    ||
                    match project_opt with
                    | Some project ->
                        Option.value ~default:false project.Project.strict
                    | None -> false)
              with
              | Error error ->
                  Error
                    [
                      Diagnostic.error ~code:error.Contract_trust.code
                        ~message:error.message
                        ~span:(Span.empty ~file:root_path)
                        ();
                    ]
              | Ok trust_config ->
                  let anchors, own_anchor = anchors_for_project project_opt in
                  let root_logical =
                    match own_anchor with
                    | Some anchor -> (
                        match logical_of_path [ anchor ] root_path with
                        | Some logical -> logical
                        | None -> module_name_from_path root_path)
                    | None -> module_name_from_path root_path
                  in
                  let root =
                    {
                      module_name = root_logical;
                      module_path = root_path;
                      module_source = contents;
                      syntax = root_syntax;
                    }
                  in
                  let accumulated = ref [] in
                  let seen = ref [ canonical_path root_path ] in
                  let known_logical : (string, string) Hashtbl.t =
                    Hashtbl.create 16
                  in
                  Hashtbl.replace known_logical root_logical
                    (canonical_path root_path);
                  let stack = ref [] in
                  let parse_errors = ref [] in
                  let load_warnings = ref [] in
                  bind_stage
                    (collect_stage anchors own_anchor trust_config root_path
                       root_logical root_syntax accumulated seen known_logical
                       stack parse_errors load_warnings) (fun rewritten_root ->
                      match !parse_errors with
                      | [] -> (
                          let root = { root with syntax = rewritten_root } in
                          match
                            check_modules_stage_with_project project_opt
                              (!accumulated @ [ root ]) ~options
                          with
                          | Ok checked ->
                              Ok
                                {
                                  checked with
                                  Checker.warnings =
                                    List.rev !load_warnings
                                    @ checked.Checker.warnings;
                                }
                          | Error _ as failure -> failure)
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
  List.iter
    (fun source ->
      Checker.register_reexports registry source.module_name source.syntax)
    expanded_modules;
  let aliases source = aliases_for registry source.syntax in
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
      ~unseal:options.Check_session.unseal
      ~release:options.Check_session.release
      ~no_expose_all:options.Check_session.no_expose_all
  in
  let warnings_before_security = List.length !Check_session.warnings in
  let _inferred_requirements =
    Security_checks.check ~registry
      ~strict:(options.Check_session.strict || options.Check_session.release)
      checked.modules
  in
  Trust_checks.check ~registry checked.modules;
  (* Warnings emitted by the security pass land
     in Check_session.warnings after the checker result captured its
     own list — merge the fresh ones in, oldest first. *)
  let fresh_count =
    List.length !Check_session.warnings - warnings_before_security
  in
  let rec take_first n = function
    | [] -> []
    | _ when n <= 0 -> []
    | head :: rest -> head :: take_first (n - 1) rest
  in
  {
    checked with
    Checker.warnings =
      checked.Checker.warnings
      @ List.rev (take_first fresh_count !Check_session.warnings);
  }

and check_modules_stage modules ~options =
  try Ok (check_modules modules ~options) with
  | Check_error.Errors diagnostics -> Error diagnostics
  | Check_error.Check_error error -> Error [ Check.diagnostic_of_error error ]
  | exception_ ->
      Error
        [
          Diagnostic.error ~code:"E_INTERNAL"
            ~message:(Printexc.to_string exception_)
            ();
        ]

and check_modules_stage_with_project project_opt modules ~options =
  let options =
    {
      options with
      Check_session.strict =
        (options.Check_session.release
        ||
        match project_opt with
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
