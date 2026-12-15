type options = Check_session.options

let default_options = Check_session.default_options


let source_span source =
  Span.point ~file:source.Source_file.name ~line:1 ~column:1 ~offset:0

let diagnostic_of_exception source exception_ =
  match exception_ with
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

let check source ~options =
  match checked_source source ~options with
  | Ok _ -> Ok ()
  | Error diagnostics -> Error diagnostics

let module_name_from_path path =
  let base = Filename.basename path in
  match Filename.chop_suffix_opt ~suffix:".pia" base with
  | Some name -> name
  | None -> base

let contract source ~options =
  match checked_source source ~options with
  | Error diagnostics -> Error diagnostics
  | Ok checked ->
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
        (Contract.generate ~registry:checked.registry
           ~checked_modules:checked.modules checked_module)

let artifact_path source_name =
  match Filename.chop_suffix_opt ~suffix:".pia" source_name with
  | Some base -> base ^ ".exe"
  | None -> source_name ^ ".exe"

let compile_c checked ~output_path = Cgen.build checked ~output_path

let build source ~options =
  match checked_source source ~options with
  | Error diagnostics -> Error diagnostics
  | Ok checked -> (
      try
        Ok
          (compile_c checked
             ~output_path:(artifact_path source.Source_file.name))
      with exception_ -> Error (diagnostic_of_exception source exception_))
