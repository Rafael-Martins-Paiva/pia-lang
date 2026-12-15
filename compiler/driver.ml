type options = Check_session.options

let default_options = Check_session.default_options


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

let checked_source source ~options =
  try
    Ok
      (Loader.check_source ~source_name:source.Source_file.name
         ~contents:source.contents ~options:options)
  with exception_ -> Error (diagnostic_of_exception source exception_)

let checked_source_with_warnings source ~options =
  match checked_source source ~options with
  | Ok checked -> Ok (checked, checked.Checker.warnings)
  | Error diagnostics ->
      Error (List.rev !Check_session.warnings @ diagnostics)

let check_with_warnings source ~options =
  match checked_source_with_warnings source ~options with
  | Ok (_, warnings) -> Ok warnings
  | Error diagnostics -> Error diagnostics

let check source ~options =
  match checked_source source ~options with
  | Ok _ -> Ok ()
  | Error diagnostics -> Error diagnostics

let module_name_from_path path =
  let base = Filename.basename path in
  match Filename.chop_suffix_opt ~suffix:".pia" base with
  | Some name -> name
  | None -> base

let contract_with_warnings source ~options =
  match checked_source_with_warnings source ~options with
  | Error diagnostics -> Error diagnostics
  | Ok (checked, warnings) ->
      let root_name =
        if source.Source_file.name = "" then "_"
        else Check_registry.module_key (module_name_from_path source.Source_file.name)
      in
      let checked_module =
        match
          List.find_opt
            (fun checked_module ->
              checked_module.Checker.checked_module_name = root_name)
            checked.modules
        with
        | Some checked_module -> checked_module
        | None -> (
            match List.rev checked.modules with
            | checked_module :: _ -> checked_module
            | [] ->
                Check_error.fail ~code:"E_INTERNAL" ~message:"no checked modules" ())
      in
      Ok
        ( Contract.generate ~registry:checked.registry
            ~checked_modules:checked.modules checked_module,
          warnings )

let contract source ~options =
  match contract_with_warnings source ~options with
  | Ok (rendered, _) -> Ok rendered
  | Error diagnostics -> Error diagnostics

let artifact_path source_name =
  match Filename.chop_suffix_opt ~suffix:".pia" source_name with
  | Some base -> base ^ ".exe"
  | None -> source_name ^ ".exe"

let compile_c checked ~output_path ~object_mode ~extra_objects =
  Cgen.build checked ~output_path ~object_mode ~extra_objects

let object_path_for source_name =
  match Filename.chop_suffix_opt ~suffix:".pia" source_name with
  | Some base -> base ^ ".o"
  | None -> source_name ^ ".o"

let contract_object_path contract_path =
  match Filename.chop_suffix_opt ~suffix:".piai" contract_path with
  | Some base -> base ^ ".o"
  | None -> contract_path ^ ".o"

let build_with_warnings source ~options =
  match checked_source_with_warnings source ~options with
  | Error diagnostics -> Error diagnostics
  | Ok (checked, warnings) ->
      let contract_modules =
        List.filter
          (fun checked_module ->
            String.ends_with ~suffix:".piai"
              checked_module.Checker.checked_module_path)
          checked.modules
      in
      let compile ~object_mode ~extra_objects ~output_path =
        try
          Ok
            ( compile_c checked ~output_path ~object_mode ~extra_objects,
              warnings )
        with exception_ -> Error (diagnostic_of_exception source exception_)
      in
      if options.Check_session.emit_object then
        (match contract_modules with
        | first :: _ ->
            Error
              [
                Diagnostic.error ~code:"E_BUILD"
                  ~message:
                    ("cannot emit object: module `"
                    ^ first.Checker.checked_module_name
                    ^ "` was loaded from a .piai contract; object compilation \
                       needs .pia sources for every module")
                  ~span:(source_span source) ();
              ]
        | [] ->
            compile ~object_mode:true ~extra_objects:[]
              ~output_path:(object_path_for source.Source_file.name))
      else
        let objects =
          List.map
            (fun checked_module ->
              contract_object_path checked_module.Checker.checked_module_path)
            contract_modules
        in
        (match List.find_opt (fun path -> not (Sys.file_exists path)) objects with
        | Some missing ->
            Error
              [
                Diagnostic.error ~code:"E_BUILD"
                  ~message:
                    ("separate compilation: object `" ^ missing
                   ^ "` not found; build the dependency first with \
                      `pia build <source>.pia --object`")
                  ~span:(source_span source) ();
              ]
        | None ->
            compile ~object_mode:false ~extra_objects:objects
              ~output_path:(artifact_path source.Source_file.name))

let build source ~options =
  match build_with_warnings source ~options with
  | Ok (artifact, _) -> Ok artifact
  | Error diagnostics -> Error diagnostics
