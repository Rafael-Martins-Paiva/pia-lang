type options = Check_session.options

let default_options = Check_session.default_options
let version = "0.1.0"

(* Typed pipeline: each stage (check, contract, compile) is a function
   returning a stage_result; stages compose with bind/map and no
   exception crosses a stage boundary except through the single
   conversion point `stage`, which turns the checker's
   exception-as-flow internals (lex/parse/check errors) into typed
   diagnostic failures at the boundary. *)

type 'a stage_result = ('a, Diagnostic.t list) result

let bind_stage result continue =
  match result with Ok value -> continue value | Error _ as failure -> failure

let map_stage continue = function
  | Ok value -> Ok (continue value)
  | Error _ as failure -> failure

let source_span source =
  Span.point ~file:source.Source_file.name ~line:1 ~column:1 ~offset:0

let diagnostic_of_exception source exception_ =
  match exception_ with
  | Check_error.Errors diagnostics -> diagnostics
  | Check_error.Check_error error ->
      let diagnostic = Check.diagnostic_of_error error in
      let diagnostic =
        match diagnostic.span with
        | Some _ -> diagnostic
        | None -> { diagnostic with span = Some (source_span source) }
      in
      [ diagnostic ]
  | Parser.Parse_error error ->
      [
        Diagnostic.error ~code:error.code ~message:error.message
          ~span:error.span ();
      ]
  | Lexer.Lexer_error error ->
      [
        Diagnostic.error ~code:error.code ~message:error.message
          ~span:error.span ();
      ]
  | exception_ ->
      [
        Diagnostic.error ~code:"E_INTERNAL"
          ~message:(Printexc.to_string exception_)
          ~span:(source_span source) ();
      ]

(* The single exception-to-result conversion point for a stage. *)
let stage source run =
  try Ok (run ())
  with exception_ -> Error (diagnostic_of_exception source exception_)

let fail1 code message source =
  Error [ Diagnostic.error ~code ~message ~span:(source_span source) () ]

(* ---- stage 1: lex/parse/check ---------------------------------------- *)

let check_stage source ~options : Checker.result stage_result =
  (* Loader stages return typed results; spanless diagnostics (checker
     failures without a span) gain the root source span here, matching
     the previous exception-conversion behavior. *)
  match
    Loader.check_source_stage ~source_name:source.Source_file.name
      ~contents:source.contents ~options
  with
  | Ok checked -> Ok checked
  | Error diagnostics ->
      Error
        (List.map
           (fun diagnostic ->
             match diagnostic.Diagnostic.span with
             | Some _ -> diagnostic
             | None -> { diagnostic with span = Some (source_span source) })
           diagnostics)

let checked_with_warnings_stage source ~options :
    (Checker.result * Diagnostic.t list) stage_result =
  match check_stage source ~options with
  | Ok checked -> Ok (checked, checked.Checker.warnings)
  | Error diagnostics -> Error (List.rev !Check_session.warnings @ diagnostics)

let check_with_warnings source ~options =
  match checked_with_warnings_stage source ~options with
  | Ok (_, warnings) -> Ok warnings
  | Error diagnostics -> Error diagnostics

let check source ~options =
  match check_stage source ~options with Ok _ -> Ok () | Error d -> Error d

let module_name_from_path path =
  let base = Filename.basename path in
  match Filename.chop_suffix_opt ~suffix:".pia" base with
  | Some name -> name
  | None -> base

(* ---- stage 2: contract ------------------------------------------------ *)

let root_module_stage source (checked : Checker.result) :
    Checker.checked_module stage_result =
  let root_name =
    if source.Source_file.name = "" then "_"
    else
      Check_registry.module_key (module_name_from_path source.Source_file.name)
  in
  (* The loader names the root module by its logical dotted path
     (e.g. a folder entry src/auth/users.pia is auth.users), and
     expands nested modules from the same file afterwards; the
     root is the shortest-named checked module from the root
     file's own path. Basename match is only a fallback. *)
  let same_file =
    List.filter
      (fun checked_module ->
        Loader.canonical_path checked_module.Checker.checked_module_path
        = Loader.canonical_path source.Source_file.name)
      checked.modules
  in
  let shortest_named modules =
    match modules with
    | [] -> None
    | first :: rest ->
        Some
          (List.fold_left
             (fun best candidate ->
               if
                 String.length candidate.Checker.checked_module_name
                 < String.length best.Checker.checked_module_name
               then candidate
               else best)
             first rest)
  in
  match shortest_named same_file with
  | Some checked_module -> Ok checked_module
  | None -> (
      match
        List.find_opt
          (fun checked_module ->
            checked_module.Checker.checked_module_name = root_name)
          checked.modules
      with
      | Some checked_module -> Ok checked_module
      | None -> (
          match List.rev checked.modules with
          | checked_module :: _ -> Ok checked_module
          | [] -> fail1 "E_INTERNAL" "no checked modules" source))

let contract_stage source (checked : Checker.result) checked_module ~options :
    string stage_result =
  let sign_seed_result =
    match options.Check_session.sign_key_path with
    | None -> Ok None
    | Some path -> (
        match Contract_trust.read_seed_file path with
        | Ok seed -> Ok (Some seed)
        | Error error -> Error error)
  in
  match sign_seed_result with
  | Error error -> fail1 error.Contract_trust.code error.message source
  | Ok sign_seed ->
      stage source (fun () ->
          Contract.generate ?sign_seed ~registry:checked.registry
            ~checked_modules:checked.modules checked_module)

let contract_with_warnings source ~options =
  bind_stage (checked_with_warnings_stage source ~options)
    (fun (checked, warnings) ->
      bind_stage (root_module_stage source checked) (fun checked_module ->
          map_stage
            (fun rendered -> (rendered, warnings))
            (contract_stage source checked checked_module ~options)))

let contract source ~options =
  match contract_with_warnings source ~options with
  | Ok (rendered, _) -> Ok rendered
  | Error diagnostics -> Error diagnostics

let artifact_path source_name =
  match Filename.chop_suffix_opt ~suffix:".pia" source_name with
  | Some base -> base ^ ".exe"
  | None -> source_name ^ ".exe"

let compile_c checked ~output_path ~object_mode ~extra_objects ~debug_hooks =
  Cgen.build checked ~output_path ~object_mode ~extra_objects ~debug_hooks

let object_path_for source_name =
  match Filename.chop_suffix_opt ~suffix:".pia" source_name with
  | Some base -> base ^ ".o"
  | None -> source_name ^ ".o"

let contract_object_path contract_path =
  match Filename.chop_suffix_opt ~suffix:".piai" contract_path with
  | Some base -> base ^ ".o"
  | None -> contract_path ^ ".o"

(* ---- stage 3: compile -------------------------------------------------- *)

let contract_modules_of (checked : Checker.result) =
  List.filter
    (fun checked_module ->
      String.ends_with ~suffix:".piai"
        checked_module.Checker.checked_module_path)
    checked.modules

let runtime_fingerprint () =
  match Cgen.find_runtime_dir () with
  | None -> None
  | Some dir ->
      let buffer = Buffer.create 1024 in
      List.iter
        (fun name ->
          Buffer.add_string buffer name;
          Buffer.add_char buffer '\000';
          Buffer.add_string buffer
            (Build_cache.file_hash (Filename.concat dir name));
          Buffer.add_char buffer '\n')
        (try
           Array.to_list (Sys.readdir dir)
           |> List.filter (fun name ->
                  String.starts_with ~prefix:"pia_runtime" name
                  && (Filename.check_suffix name ".c"
                     || Filename.check_suffix name ".h"))
           |> List.sort String.compare
         with Sys_error _ -> []);
      Some (dir ^ "\000" ^ Sha256.hex (Buffer.contents buffer))

let compile_stage source (checked : Checker.result) warnings ~options :
    (string * Diagnostic.t list) stage_result =
  let compile ~object_mode ~extra_objects ~output_path =
    (* The content-addressed cache is consulted only after checking:
       the fingerprint covers the exact checked module graph, so a
       hit implies identical generated C and artifact. Failures are
       never stored, and any cache IO problem falls back to a real
       compile instead of failing an otherwise good build. *)
    let runtime = runtime_fingerprint () in
    let cache_config =
      {
        Build_cache.enabled =
          options.Check_session.cache_enabled && runtime <> None;
        dir = options.Check_session.cache_dir;
      }
    in
    let fingerprint =
      match runtime with
      | None -> None
      | Some runtime_fingerprint ->
          Some
            (Build_cache.fingerprint ~version ~options
               ~modules:
                 (List.map
                    (fun (module_ : Checker.checked_module) ->
                      ( module_.Checker.checked_module_name,
                        module_.Checker.checked_module_path,
                        module_.Checker.checked_module_source ))
                    checked.modules)
               ~object_mode ~extra_objects ~runtime_fingerprint)
    in
    let restored =
      match fingerprint with
      | None -> false
      | Some key -> (
          match
            Build_cache.lookup_entry cache_config
              ~source_name:source.Source_file.name key ~object_mode
          with
          | None -> false
          | Some entry -> (
              try
                Build_cache.restore entry ~object_mode ~output_path;
                true
              with Sys_error _ | Unix.Unix_error _ -> false))
    in
    if restored then Ok (output_path, warnings)
    else
      let result =
        stage source (fun () ->
            ( compile_c checked ~output_path ~object_mode ~extra_objects
                ~debug_hooks:options.Check_session.debug_hooks,
              warnings ))
      in
      match (result, fingerprint) with
      | Ok _, Some key ->
          let generated_c = output_path ^ ".c" in
          ignore
            (Build_cache.store cache_config ~source_name:source.Source_file.name
               key ~object_mode ~artifact:output_path ~generated_c
               ~generated_map:(generated_c ^ ".map.json"));
          result
      | _ -> result
  in
  let contract_modules = contract_modules_of checked in
  if options.Check_session.emit_object then
    if options.Check_session.extra_c_files <> [] then
      fail1 "E_BUILD"
        "cannot combine --object with --c-file: user C files only link into a \
         full executable build"
        source
    else
      match contract_modules with
      | first :: _ ->
          fail1 "E_BUILD"
            ("cannot emit object: module `" ^ first.Checker.checked_module_name
           ^ "` was loaded from a .piai contract; object compilation needs \
              .pia sources for every module")
            source
      | [] ->
          compile ~object_mode:true ~extra_objects:[]
            ~output_path:(object_path_for source.Source_file.name)
  else
    match
      List.find_opt
        (fun path -> not (Sys.file_exists path))
        options.Check_session.extra_c_files
    with
    | Some missing ->
        fail1 "E_BUILD"
          ("user C file `" ^ missing
         ^ "` not found (--c-file); compiled/linked into the executable \
            alongside the generated C")
          source
    | None -> (
        let objects =
          options.Check_session.extra_c_files
          @ List.map
              (fun checked_module ->
                contract_object_path checked_module.Checker.checked_module_path)
              contract_modules
        in
        match
          List.find_opt (fun path -> not (Sys.file_exists path)) objects
        with
        | Some missing ->
            fail1 "E_BUILD"
              ("separate compilation: object `" ^ missing
             ^ "` not found; build the dependency first with `pia build \
                <source>.pia --object`")
              source
        | None ->
            compile ~object_mode:false ~extra_objects:objects
              ~output_path:(artifact_path source.Source_file.name))

let build_with_warnings source ~options =
  bind_stage (checked_with_warnings_stage source ~options)
    (fun (checked, warnings) -> compile_stage source checked warnings ~options)

let build source ~options =
  match build_with_warnings source ~options with
  | Ok (artifact, _) -> Ok artifact
  | Error diagnostics -> Error diagnostics
