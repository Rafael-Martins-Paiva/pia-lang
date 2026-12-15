module Driver = Pia.Driver
module Diagnostic = Pia.Diagnostic

type check_request = { source_name : string; options : Driver.options }

type command =
  | Check of check_request
  | Check_json of check_request
  | Contract of check_request
  | Build of check_request
  | Run of check_request
  | Test of check_request
  | Test_snapshot of check_request * bool
  | Fmt of string * bool * bool
  | Doc of check_request
  | New of string
  | Clean of string
  | Explain of string
  | Repl
  | Watch of check_request * string * bool
  | Version
  | Help

let usage =
  String.concat "\n"
    [
      "Usage:";
      "  pia check [--release] [--unseal=module|*] [--legacy-visibility] \
       [--no-expose-all] [--json] <file.pia>";
      "  pia contract [--release] [--unseal=module|*] <file.pia>";
      "  pia build [--release] [--unseal=module|*] <file.pia>";
      "  pia run [--release] [--unseal=module|*] <file.pia>";
      "  pia test [file-or-directory] [--snapshot|--update-snapshots]";
      "  pia fmt [--check|--write] <file.pia>";
      "  pia doc <file.pia>";
      "  pia new <directory>";
      "  pia clean [directory]";
      "  pia explain <diagnostic-code>";
      "  pia repl";
      "  pia watch [file.pia] [check|build|run|test] [--once]";
      "  pia version";
      "  pia help";
    ]

let usage_diagnostic message =
  Diagnostic.error ~code:"E_USAGE" ~message ~hints:[ usage ] ()

let io_diagnostic path message =
  Diagnostic.error ~code:"E_IO" ~message
    ~hints:[ "check that `" ^ path ^ "` exists and is readable" ]
    ()

let read_file path =
  try
    let channel = open_in_bin path in
    let contents =
      Fun.protect
        ~finally:(fun () -> close_in_noerr channel)
        (fun () ->
          let length = in_channel_length channel in
          really_input_string channel length)
    in
    Ok contents
  with Sys_error message -> Error message

let add_unseal options value =
  { options with Driver.unseal = options.Driver.unseal @ [ value ] }

let parse_fmt args =
  let rec loop source_name write check remaining =
    match remaining with
    | [] -> (
        match source_name with
        | None -> Error [ usage_diagnostic "missing source file" ]
        | Some name -> Ok (name, write, check))
    | "--write" :: rest | "-w" :: rest -> loop source_name true check rest
    | "--check" :: rest -> loop source_name write true rest
    | arg :: _ when String.starts_with ~prefix:"--" arg ->
        Error [ usage_diagnostic ("unknown option `" ^ arg ^ "`") ]
    | value :: rest -> (
        match source_name with
        | None -> loop (Some value) write check rest
        | Some _ -> Error [ usage_diagnostic "multiple source files" ])
  in
  loop None false false args

let parse_watch args =
  let rec loop source_name action once remaining =
    match remaining with
    | [] ->
        let source_name =
          match source_name with None -> "main.pia" | Some name -> name
        in
        Ok (source_name, action, once)
    | "--once" :: rest -> loop source_name action true rest
    | value :: rest
      when Option.is_some source_name
           && (value = "check" || value = "build" || value = "run"
             || value = "test") ->
        loop source_name value once rest
    | value :: rest -> (
        match source_name with
        | None -> loop (Some value) action once rest
        | Some _ -> Error [ usage_diagnostic "multiple source files" ])
  in
  loop None "check" false args

let parse_check args =
  let rec loop options source_name remaining =
    match remaining with
    | [] -> (
        match source_name with
        | None -> Error [ usage_diagnostic "missing source file" ]
        | Some name -> Ok { source_name = name; options })
    | "--release" :: rest ->
        loop { options with Driver.release = true } source_name rest
    | "--legacy-visibility" :: rest ->
        loop { options with Driver.legacy_visibility = true } source_name rest
    | "--no-expose-all" :: rest ->
        loop { options with Driver.no_expose_all = true } source_name rest
    | arg :: rest when String.starts_with ~prefix:"--unseal=" arg ->
        let value = String.sub arg 9 (String.length arg - 9) in
        loop (add_unseal options value) source_name rest
    | "--unseal" :: value :: rest ->
        loop (add_unseal options value) source_name rest
    | arg :: _ when String.starts_with ~prefix:"--" arg ->
        Error [ usage_diagnostic ("unknown option `" ^ arg ^ "`") ]
    | value :: rest -> (
        match source_name with
        | None -> loop options (Some value) rest
        | Some _ -> Error [ usage_diagnostic "multiple source files" ])
  in
  loop Driver.default_options None args

let parse_argv argv =
  match Array.to_list argv with
  | [] -> Ok Help
  | _program :: args -> (
      match args with
      | [] -> Ok Help
      | [ "help" ] | [ "--help" ] | [ "-h" ] -> Ok Help
      | [ "version" ] | [ "--version" ] -> Ok Version
      | "check" :: rest -> (
          let json = List.mem "--json" rest in
          let rest = List.filter (fun argument -> argument <> "--json") rest in
          match parse_check rest with
          | Ok request ->
              if json then Ok (Check_json request) else Ok (Check request)
          | Error diagnostics -> Error diagnostics)
      | "contract" :: rest ->
          Result.map (fun request -> Contract request) (parse_check rest)
      | "build" :: rest ->
          Result.map (fun request -> Build request) (parse_check rest)
      | "run" :: rest ->
          Result.map (fun request -> Run request) (parse_check rest)
      | "test" :: rest ->
          let snapshot =
            List.mem "--snapshot" rest || List.mem "--update-snapshots" rest
          in
          let update_snapshots = List.mem "--update-snapshots" rest in
          let rest =
            List.filter
              (fun argument ->
                argument <> "--snapshot" && argument <> "--update-snapshots")
              rest
          in
          let request =
            parse_check (match rest with [] -> [ "." ] | _ -> rest)
          in
          Result.map
            (fun request ->
              if snapshot then Test_snapshot (request, update_snapshots)
              else Test request)
            request
      | "fmt" :: rest ->
          Result.map
            (fun (source_name, write, check) -> Fmt (source_name, write, check))
            (parse_fmt rest)
      | "doc" :: rest ->
          Result.map (fun request -> Doc request) (parse_check rest)
      | "new" :: [ name ] -> Ok (New name)
      | "new" :: _ ->
          Error [ usage_diagnostic "`pia new` expects one directory name" ]
      | "clean" :: [] -> Ok (Clean ".")
      | "clean" :: [ directory ] -> Ok (Clean directory)
      | "clean" :: _ ->
          Error [ usage_diagnostic "`pia clean` expects at most one directory" ]
      | "explain" :: [ code ] -> Ok (Explain (String.uppercase_ascii code))
      | "explain" :: _ ->
          Error [ usage_diagnostic "`pia explain` expects one diagnostic code" ]
      | [ "repl" ] -> Ok Repl
      | "repl" :: _ ->
          Error [ usage_diagnostic "`pia repl` expects no arguments" ]
      | "watch" :: rest -> (
          match parse_watch rest with
          | Error diagnostics -> Error diagnostics
          | Ok (source_name, action, once) ->
              Ok
                (Watch
                   ( { source_name; options = Driver.default_options },
                     action,
                     once )))
      | command :: _ ->
          Error [ usage_diagnostic ("unknown command `" ^ command ^ "`") ])

let run_check request =
  match read_file request.source_name with
  | Error message -> Error [ io_diagnostic request.source_name message ]
  | Ok contents ->
      Pia.check_source ~source_name:request.source_name ~contents
        ~options:request.options ()

let run_contract request =
  match read_file request.source_name with
  | Error message -> Error [ io_diagnostic request.source_name message ]
  | Ok contents ->
      Pia.contract_source ~source_name:request.source_name ~contents
        ~options:request.options ()

let run_format source_name write check =
  match read_file source_name with
  | Error message -> Error [ io_diagnostic source_name message ]
  | Ok contents ->
      let formatted = Pia.Pia_format.format_source contents in
      if check then
        if formatted = contents then Ok ()
        else
          Error
            [
              Diagnostic.error ~code:"E_FORMAT"
                ~message:("source is not formatted: " ^ source_name)
                ~hints:[ "run `pia fmt --write <file.pia>`" ]
                ();
            ]
      else if write then
        try
          let channel = open_out_bin source_name in
          Fun.protect
            ~finally:(fun () -> close_out_noerr channel)
            (fun () -> output_string channel formatted);
          Ok ()
        with Sys_error message -> Error [ io_diagnostic source_name message ]
      else (
        print_string formatted;
        Ok ())

let run_doc request =
  match run_contract request with
  | Error diagnostics -> Error diagnostics
  | Ok rendered_contract ->
      let title =
        match
          Filename.chop_suffix_opt ~suffix:".pia"
            (Filename.basename request.source_name)
        with
        | Some name -> name
        | None -> Filename.basename request.source_name
      in
      let rendered_doc =
        String.concat "\n"
          [
            "# " ^ title;
            "";
            "Checked Pia contract for `" ^ request.source_name ^ "`.";
            "";
            "```json";
            rendered_contract;
            "```";
            "";
          ]
      in
      print_string rendered_doc;
      Ok ()

let run_new directory =
  if directory = "" then
    Error [ usage_diagnostic "`pia new` requires a non-empty directory name" ]
  else if Sys.file_exists directory then
    Error [ io_diagnostic directory "destination already exists" ]
  else
    try
      Sys.mkdir directory 0o755;
      let source_name = Filename.concat directory "main.pia" in
      let channel = open_out_bin source_name in
      Fun.protect
        ~finally:(fun () -> close_out_noerr channel)
        (fun () ->
          output_string channel
            "def main() -> unit:\n    print(\"hello, pia\")\n");
      print_endline directory;
      Ok ()
    with Sys_error message -> Error [ io_diagnostic directory message ]

let generated_artifact name =
  Filename.check_suffix name ".exe"
  || Filename.check_suffix name ".exe.c"
  || Filename.check_suffix name ".build.log"
  || Filename.check_suffix name ".test.log"
  || Filename.check_suffix name ".piai"
  || Filename.check_suffix name ".test"

let rec scan_clean directory removed =
  let entries =
    try Array.to_list (Sys.readdir directory) |> List.sort String.compare
    with Sys_error _ -> []
  in
  List.fold_left
    (fun removed name ->
      if name.[0] = '.' || name = "_build" then removed
      else
        let path = Filename.concat directory name in
        if Sys.is_directory path then scan_clean path removed
        else if generated_artifact name then
          try
            Sys.remove path;
            removed + 1
          with Sys_error _ -> removed
        else removed)
    removed entries

let run_clean directory =
  if not (Sys.file_exists directory) then
    Error [ io_diagnostic directory "directory does not exist" ]
  else if not (Sys.is_directory directory) then
    Error [ io_diagnostic directory "clean target is not a directory" ]
  else
    let removed = scan_clean directory 0 in
    Printf.printf "cleaned=%d\n" removed;
    Ok ()

let diagnostic_explanation code =
  match code with
  | "E_TYPE_MISMATCH" ->
      Some
        "Two checked types cannot unify, or an operation received operands it \
         does not support. Compare expected + actual types, conversions, \
         fields, return values, and argument types."
  | "E_TYPE_UNKNOWN" ->
      Some
        "A named type, constructor, value, or type parameter is not in scope. \
         Check spelling, scope, imports, #[expose], and type-param \
         declarations."
  | "E_TYPE_ARITY" ->
      Some
        "A constructor or type received the wrong number of arguments or type \
         arguments. Check declaration + call arity."
  | "E_TYPE_PARAM" ->
      Some
        "A type parameter or ordinary parameter is duplicated or invalid. Type \
         params use `def name[T](...)`, `record Name[T]`, `enum Name[T]`."
  | "E_TYPE_FIELD_UNKNOWN" ->
      Some
        "A record field does not exist on the inferred record type. Check \
         field spelling + inferred construction type."
  | "E_TYPE_CONSTRUCTOR_FIELD" | "E_TYPE_CONSTRUCTOR_FIELD_UNKNOWN"
  | "E_TYPE_CONSTRUCTOR_FIELD_DUPLICATE" ->
      Some
        "A constructor field is missing, unknown, duplicated, or incompatible. \
         Named matching + construction require declared `name: type` payloads."
  | "E_MATCH_NON_EXHAUSTIVE" ->
      Some
        "A match does not cover every possible constructor + scalar value. Add \
         missing cases or `case _:`."
  | "E_MATCH_PATTERN" | "E_MATCH_PATTERN_TYPE" | "E_MATCH_PATTERN_ARITY"
  | "E_MATCH_PATTERN_FIELD" | "E_MATCH_PATTERN_VARS" ->
      Some
        "A pattern does not match the scrutinee, arity, payload fields, or \
         shared OR bindings. See `pia check` notes + docs/PROFILE matching \
         rules."
  | "E_MUTABILITY" ->
      Some
        "A mutation target is immutable. Use `let mut`, mutate a mutable \
         record field, or rebind immutably."
  | "E_LEX" ->
      Some
        "The lexer rejected source text. Check indentation, string escapes, \
         numeric literals, attributes, or invalid characters."
  | "E_PARSE_UNEXPECTED_TOKEN" | "E_PARSE_EXPECTED_EXPRESSION"
  | "E_PARSE_EXPECTED_INDENT" ->
      Some
        "The parser found a token that cannot occur at this position. Check \
         preceding syntax, indentation, `:`, `case`, `else`, and block \
         structure."
  | "E_IO" ->
      Some
        "A source or artifact path could not be read or written. Check path, \
         permissions, and directory existence."
  | "E_USAGE" -> Some "The CLI command or options are invalid. Run `pia help`."
  | "E_BUILD" ->
      Some
        "The generated C build failed. Inspect the `.build.log`, C compiler \
         output, and generated `.exe.c`."
  | "E_RUN" ->
      Some
        "The built program exited non-zero. Inspect runtime diagnostics above."
  | "E_TEST" ->
      Some
        "One or more `pia test` test programs failed. Inspect per-test output."
  | "E_CAP_UNAUTHORIZED" | "E_CAP" ->
      Some
        "A capability required by called code is not available. Add an \
         appropriate `#[cap]` or `with`, respecting module ceilings."
  | "E_EFFECT_UNAUTHORIZED" | "E_EFFECT" ->
      Some
        "An effect required by called code is not permitted. Add an \
         appropriate `#[effect]`, respecting `pure` + module ceilings."
  | "E_TRUST" ->
      Some
        "A trust requirement cannot be established from checked module + \
         caller trust. No cryptographic trust root is implied."
  | "E_SECRET_PUBLIC" ->
      Some
        "Secret-derived data cannot flow to a public output. Use \
         `declassify(value, reason=\"...\", authority=\"...\")` explicitly."
  | _ -> None

let run_explain code =
  match diagnostic_explanation code with
  | Some explanation ->
      print_endline code;
      print_endline explanation;
      Ok ()
  | None ->
      Error
        [
          Diagnostic.error ~code:"E_USAGE"
            ~message:("no extended explanation registered for `" ^ code ^ "`")
            ~hints:[ "run `pia check --json` for stable machine diagnostics" ]
            ();
        ]

let print_diagnostics diagnostics =
  prerr_endline (Diagnostic.render_all diagnostics)

let run_repl () =
  let directory = Filename.concat (Filename.get_temp_dir_name ()) "pia-repl" in
  (try if not (Sys.file_exists directory) then Sys.mkdir directory 0o755
   with Sys_error _ -> ());
  let source_name = Filename.concat directory "repl.pia" in
  let remove_if_exists path =
    if Sys.file_exists path then try Sys.remove path with Sys_error _ -> ()
  in
  let artifact =
    match Filename.chop_suffix_opt ~suffix:".pia" source_name with
    | Some base -> base ^ ".exe"
    | None -> source_name ^ ".exe"
  in
  let rec loop () =
    print_string "pia> ";
    flush stdout;
    match input_line stdin with
    | exception End_of_file -> print_endline ""
    | expression ->
        let expression = String.trim expression in
        if expression = "quit" || expression = "exit" then ()
        else if expression = "" then loop ()
        else
          let source = "def main() -> unit:\n    print(" ^ expression ^ ")\n" in
          remove_if_exists source_name;
          remove_if_exists artifact;
          remove_if_exists (artifact ^ ".c");
          remove_if_exists (artifact ^ ".build.log");
          let channel = open_out_bin source_name in
          Fun.protect
            ~finally:(fun () -> close_out_noerr channel)
            (fun () -> output_string channel source);
          (match
             Pia.build_source ~source_name ~contents:source
               ~options:Driver.default_options ()
           with
          | Error diagnostics -> print_diagnostics diagnostics
          | Ok _ ->
              let executable =
                if Filename.is_relative artifact then
                  Filename.concat Filename.current_dir_name artifact
                else artifact
              in
              let status = Sys.command (Filename.quote executable) in
              if status <> 0 then
                print_diagnostics
                  [
                    Diagnostic.error ~code:"E_RUN"
                      ~message:"expression evaluation failed" ();
                  ]);
          remove_if_exists artifact;
          remove_if_exists (artifact ^ ".c");
          remove_if_exists (artifact ^ ".build.log");
          loop ()
  in
  loop ()

let run_build_request request =
  match read_file request.source_name with
  | Error message -> Error [ io_diagnostic request.source_name message ]
  | Ok contents ->
      Pia.build_source ~source_name:request.source_name ~contents
        ~options:request.options ()

let run_program request =
  match run_build_request request with
  | Error diagnostics -> Error diagnostics
  | Ok artifact ->
      let executable =
        if Filename.is_relative artifact && Filename.dirname artifact = "." then
          Filename.concat Filename.current_dir_name artifact
        else artifact
      in
      let status = Sys.command (Filename.quote executable) in
      if status = 0 then Ok ()
      else
        Error
          [
            Diagnostic.error ~code:"E_RUN"
              ~message:("program exited with status " ^ string_of_int status)
              ~hints:[ "inspect the program output above" ]
              ();
          ]

let print_diagnostics_json diagnostics =
  print_endline (Diagnostic.render_json diagnostics)

let json_requested argv =
  match Array.to_list argv with
  | _program :: "check" :: rest -> List.mem "--json" rest
  | _ -> false

let remove_if_exists path =
  if Sys.file_exists path then try Sys.remove path with Sys_error _ -> ()

let artifact_base source_name =
  match Filename.chop_suffix_opt ~suffix:".pia" source_name with
  | Some base -> base ^ ".exe"
  | None -> source_name ^ ".exe"

let test_file_name name =
  Filename.check_suffix name ".pia"
  && (Filename.check_suffix name "_test.pia"
     || Filename.check_suffix name ".test.pia"
     || String.starts_with ~prefix:"test_" (Filename.basename name))

let rec scan_test_directory directory accumulated =
  let entries =
    try Array.to_list (Sys.readdir directory) |> List.sort String.compare
    with Sys_error _ -> []
  in
  List.fold_left
    (fun accumulated name ->
      if name.[0] = '.' || name = "_build" then accumulated
      else
        let path = Filename.concat directory name in
        if Sys.is_directory path then scan_test_directory path accumulated
        else if test_file_name name then path :: accumulated
        else accumulated)
    accumulated entries

let discover_tests root =
  if Sys.file_exists root && Sys.is_directory root then
    List.rev (scan_test_directory root [])
  else if Sys.file_exists root then [ root ]
  else []

let cleanup_test_artifacts artifact =
  remove_if_exists artifact;
  remove_if_exists (artifact ^ ".c");
  remove_if_exists (artifact ^ ".build.log");
  remove_if_exists (artifact ^ ".test.log")

let snapshot_path source_name =
  match Filename.chop_suffix_opt ~suffix:".pia" source_name with
  | Some base -> base ^ ".snap"
  | None -> source_name ^ ".snap"

let write_snapshot path contents =
  let channel = open_out_bin path in
  Fun.protect
    ~finally:(fun () -> close_out_noerr channel)
    (fun () -> output_string channel contents)

let run_one_test_snapshot options source_name snapshot update_snapshots =
  let artifact = artifact_base source_name in
  let output_path = artifact ^ ".test.log" in
  remove_if_exists output_path;
  match read_file source_name with
  | Error message ->
      Printf.eprintf "not ok - %s\n" source_name;
      prerr_endline (Diagnostic.render (io_diagnostic source_name message));
      false
  | Ok contents -> (
      match Pia.build_source ~source_name ~contents ~options () with
      | Error diagnostics ->
          Printf.eprintf "not ok - %s\n" source_name;
          print_diagnostics diagnostics;
          cleanup_test_artifacts artifact;
          false
      | Ok _ ->
          let executable =
            if Filename.is_relative artifact && Filename.dirname artifact = "."
            then Filename.concat Filename.current_dir_name artifact
            else artifact
          in
          let status =
            Sys.command
              (Filename.quote executable ^ " > " ^ Filename.quote output_path
             ^ " 2>&1")
          in
          let output =
            match read_file output_path with
            | Ok contents -> contents
            | Error _ -> ""
          in
          let runtime_passed = status = 0 in
          let passed =
            if runtime_passed then
              if snapshot then
                let snapshot_file = snapshot_path source_name in
                if update_snapshots then (
                  write_snapshot snapshot_file output;
                  true)
                else if Sys.file_exists snapshot_file then (
                  match read_file snapshot_file with
                  | Ok expected ->
                      if expected = output then true
                      else (
                        Printf.eprintf "snapshot mismatch - %s\n" snapshot_file;
                        Printf.eprintf
                          "--- expected snapshot ---\n\
                           %s\n\
                           --- actual output ---\n\
                           %s\n"
                          expected output;
                        false)
                  | Error message ->
                      Printf.eprintf "snapshot read failed - %s\n%s\n"
                        snapshot_file message;
                      false)
                else (
                  write_snapshot snapshot_file output;
                  true)
              else true
            else false
          in
          if passed then Printf.printf "ok - %s\n" source_name
          else (
            Printf.eprintf "not ok - %s\n" source_name;
            if not runtime_passed then (
              if output <> "" then prerr_endline output;
              Printf.eprintf "test exited with status %d\n" status));
          cleanup_test_artifacts artifact;
          passed)

let run_tests_snapshot request snapshot update_snapshots =
  if not (Sys.file_exists request.source_name) then
    Error [ io_diagnostic request.source_name "test path does not exist" ]
  else
    let tests = discover_tests request.source_name in
    let rec run remaining passed failed =
      match remaining with
      | [] ->
          Printf.printf "tests=%d failures=%d\n" (passed + failed) failed;
          if failed = 0 then Ok ()
          else
            Error
              [
                Diagnostic.error ~code:"E_TEST"
                  ~message:("tests failed: " ^ string_of_int failed)
                  ();
              ]
      | test :: rest ->
          if
            run_one_test_snapshot request.options test snapshot update_snapshots
          then run rest (passed + 1) failed
          else run rest passed (failed + 1)
    in
    run tests 0 0

let run_tests request = run_tests_snapshot request false false

let run_watch_action request action =
  let print_result = function
    | Ok () -> ()
    | Error diagnostics -> print_diagnostics diagnostics
  in
  match action with
  | "build" -> (
      match run_build_request request with
      | Ok artifact ->
          print_endline artifact;
          ()
      | Error diagnostics -> print_diagnostics diagnostics)
  | "run" -> print_result (run_program request)
  | "test" -> print_result (run_tests request)
  | _ -> (
      match run_check request with
      | Ok () -> print_endline "ok"
      | Error diagnostics -> print_diagnostics diagnostics)

let file_mtime path =
  try Some (Unix.stat path).Unix.st_mtime
  with Unix.Unix_error _ | Sys_error _ -> None

let rec watch_loop request action last_modified first =
  let current_modified = file_mtime request.source_name in
  let changed =
    first
    ||
    match (last_modified, current_modified) with
    | Some previous, Some current -> previous <> current
    | Some _, None | None, Some _ -> true
    | None, None -> false
  in
  if changed then run_watch_action request action;
  Unix.sleepf 0.5;
  watch_loop request action current_modified false

let run_watch request action once =
  if not (Sys.file_exists request.source_name) then
    Error [ io_diagnostic request.source_name "watch source does not exist" ]
  else if once then (
    run_watch_action request action;
    Ok ())
  else
    try watch_loop request action (file_mtime request.source_name) true with
    | Unix.Unix_error (_, _, _) ->
        Error [ io_diagnostic request.source_name "watch failed" ]
    | Sys_error message -> Error [ io_diagnostic request.source_name message ]

let main argv =
  match parse_argv argv with
  | Error diagnostics ->
      if json_requested argv then print_diagnostics_json diagnostics
      else print_diagnostics diagnostics;
      2
  | Ok Help ->
      print_endline usage;
      0
  | Ok Version ->
      print_endline Pia.version;
      0
  | Ok (Check request) -> (
      match run_check request with
      | Ok () -> 0
      | Error diagnostics ->
          print_diagnostics diagnostics;
          1)
  | Ok (Check_json request) -> (
      match run_check request with
      | Ok () ->
          print_diagnostics_json [];
          0
      | Error diagnostics ->
          print_diagnostics_json diagnostics;
          1)
  | Ok (Contract request) -> (
      match run_contract request with
      | Ok rendered_contract ->
          print_endline rendered_contract;
          0
      | Error diagnostics ->
          print_diagnostics diagnostics;
          1)
  | Ok (Build request) -> (
      match run_build_request request with
      | Ok artifact ->
          print_endline artifact;
          0
      | Error diagnostics ->
          print_diagnostics diagnostics;
          1)
  | Ok (Run request) -> (
      match run_program request with
      | Ok () -> 0
      | Error diagnostics ->
          print_diagnostics diagnostics;
          1)
  | Ok (Test request) -> (
      match run_tests request with
      | Ok () -> 0
      | Error diagnostics ->
          print_diagnostics diagnostics;
          1)
  | Ok (Test_snapshot (request, update_snapshots)) -> (
      match run_tests_snapshot request true update_snapshots with
      | Ok () -> 0
      | Error diagnostics ->
          print_diagnostics diagnostics;
          1)
  | Ok (Fmt (source_name, write, check)) -> (
      match run_format source_name write check with
      | Ok () -> 0
      | Error diagnostics ->
          print_diagnostics diagnostics;
          1)
  | Ok (Doc request) -> (
      match run_doc request with
      | Ok () -> 0
      | Error diagnostics ->
          print_diagnostics diagnostics;
          1)
  | Ok (New directory) -> (
      match run_new directory with
      | Ok () -> 0
      | Error diagnostics ->
          print_diagnostics diagnostics;
          1)
  | Ok (Clean directory) -> (
      match run_clean directory with
      | Ok () -> 0
      | Error diagnostics ->
          print_diagnostics diagnostics;
          1)
  | Ok (Explain code) -> (
      match run_explain code with
      | Ok () -> 0
      | Error diagnostics ->
          print_diagnostics diagnostics;
          1)
  | Ok Repl ->
      run_repl ();
      0
  | Ok (Watch (request, action, once)) -> (
      match run_watch request action once with
      | Ok () -> 0
      | Error diagnostics ->
          print_diagnostics diagnostics;
          1)

let () = exit (main Sys.argv)
