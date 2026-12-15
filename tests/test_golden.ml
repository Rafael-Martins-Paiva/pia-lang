let read_file path =
  let channel = open_in_bin path in
  Fun.protect
    ~finally:(fun () -> close_in_noerr channel)
    (fun () ->
      let length = in_channel_length channel in
      really_input_string channel length)

let write_file path contents =
  let channel = open_out_bin path in
  Fun.protect
    ~finally:(fun () -> close_out_noerr channel)
    (fun () -> output_string channel contents)

let fail name message =
  prerr_endline ("FAIL - " ^ name ^ ": " ^ message);
  exit 1

let ok name = print_endline ("ok - " ^ name)

let check_result name = function
  | Ok () -> ()
  | Error diagnostics -> fail name (Pia.Diagnostic.render_all diagnostics)

let build_result name = function
  | Ok _ -> ()
  | Error diagnostics -> fail name (Pia.Diagnostic.render_all diagnostics)

let source_names directory =
  Sys.readdir directory |> Array.to_list
  |> List.filter (fun name -> Filename.check_suffix name ".pia")
  |> List.sort String.compare

let check_source temp_directory stem =
  let source_path = Filename.concat temp_directory (stem ^ ".pia") in
  let contents = read_file source_path in
  check_result stem
    (Pia.check_source ~source_name:source_path ~contents
       ~options:Pia.Driver.default_options ());
  ok stem

let run_example temp_directory outputs_directory generated_c_directory stem =
  let source_path = Filename.concat temp_directory (stem ^ ".pia") in
  let contents = read_file source_path in
  let output_path = Filename.concat temp_directory (stem ^ ".exe") in
  build_result stem
    (Pia.build_source ~source_name:source_path ~contents
       ~options:Pia.Driver.default_options ());
  let runtime_output_path = Filename.concat temp_directory (stem ^ ".output") in
  let status =
    Sys.command
      (Filename.quote output_path ^ " > " ^ Filename.quote runtime_output_path)
  in
  if status <> 0 then
    fail stem ("executable exited with status " ^ string_of_int status);
  let actual_output = read_file runtime_output_path in
  let expected_output =
    read_file (Filename.concat outputs_directory (stem ^ ".expected"))
  in
  if actual_output <> expected_output then
    fail stem
      ("output mismatch\n--- expected ---\n" ^ expected_output
     ^ "--- actual ---\n" ^ actual_output);
  let generated_c_cases =
    [ "hello"; "nested_modules"; "generic"; "matching"; "mutation" ]
  in
  (if List.mem stem generated_c_cases then
     let actual_c = read_file (output_path ^ ".c") in
     let expected_c =
       read_file
         (Filename.concat generated_c_directory (stem ^ ".exe.c.expected"))
     in
     if actual_c <> expected_c then fail stem "generated C mismatch");
  ok stem

let cleanup_directory directory =
  if Sys.file_exists directory then (
    Sys.readdir directory
    |> Array.iter (fun name ->
           let path = Filename.concat directory name in
           if not (Sys.is_directory path) then Sys.remove path);
    Unix.rmdir directory)

let () =
  let root_directory =
    match Sys.getenv_opt "DUNE_SOURCEROOT" with
    | Some root -> root
    | None -> Sys.getcwd ()
  in
  let examples_directory = Filename.concat root_directory "examples" in
  let outputs_directory =
    Filename.concat root_directory "tests/golden/outputs"
  in
  let generated_c_directory =
    Filename.concat root_directory "tests/golden/generated_c"
  in
  let names = source_names examples_directory in
  let stems =
    List.filter_map
      (fun name -> Filename.chop_suffix_opt ~suffix:".pia" name)
      names
  in
  let temp_directory = Filename.temp_file "pia-golden-" "" in
  Sys.remove temp_directory;
  Unix.mkdir temp_directory 0o755;
  let run () =
    List.iter
      (fun name ->
        let contents = read_file (Filename.concat examples_directory name) in
        write_file (Filename.concat temp_directory name) contents)
      names;
    if List.mem "token" stems then check_source temp_directory "token";
    List.iter
      (run_example temp_directory outputs_directory generated_c_directory)
      (List.filter (fun stem -> stem <> "token") stems)
  in
  Fun.protect ~finally:(fun () -> cleanup_directory temp_directory) run;
  print_endline "golden examples passed"
