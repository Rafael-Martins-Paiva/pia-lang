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

let remove_file_if_exists path = if Sys.file_exists path then Sys.remove path
let milliseconds started finished = (finished -. started) *. 1000.0

let measure name run =
  let started = Unix.gettimeofday () in
  let result = run () in
  let finished = Unix.gettimeofday () in
  let elapsed = milliseconds started finished in
  Printf.printf "%s_ms=%.3f\n" name elapsed;
  result

let check_exn result =
  match result with
  | Ok value -> value
  | Error diagnostics ->
      prerr_endline (Pia.Diagnostic.render_all diagnostics);
      exit 1

let () =
  let root_directory =
    match Sys.getenv_opt "DUNE_SOURCEROOT" with
    | Some root -> root
    | None -> Sys.getcwd ()
  in
  let source_path = Filename.concat root_directory "examples/hello.pia" in
  let contents = read_file source_path in
  let temp_directory = Filename.temp_file "pia-bench-" "" in
  Sys.remove temp_directory;
  Unix.mkdir temp_directory 0o755;
  let temp_source = Filename.concat temp_directory "hello.pia" in
  write_file temp_source contents;
  let source_name = temp_source in
  let options = Pia.Driver.default_options in
  let check () =
    check_exn (Pia.check_source ~source_name ~contents ~options ());
    ()
  in
  let contract () =
    match Pia.contract_source ~source_name ~contents ~options () with
    | Ok rendered -> rendered
    | Error diagnostics ->
        prerr_endline (Pia.Diagnostic.render_all diagnostics);
        exit 1
  in
  let build () =
    match Pia.build_source ~source_name ~contents ~options () with
    | Ok output -> output
    | Error diagnostics ->
        prerr_endline (Pia.Diagnostic.render_all diagnostics);
        exit 1
  in
  let () = measure "check" check in
  let rendered_contract = measure "contract" contract in
  let output_path = measure "build" build in
  let output_base =
    Filename.chop_suffix_opt ~suffix:".exe" output_path
    |> Option.value ~default:output_path
  in
  let generated_c = output_base ^ ".exe.c" in
  let generated_c =
    if Sys.file_exists generated_c then generated_c else output_path ^ ".c"
  in
  let generated_c_size =
    if Sys.file_exists generated_c then (Unix.stat generated_c).st_size else 0
  in
  let run () =
    let output = Filename.concat temp_directory "run.output" in
    let status =
      Sys.command (Filename.quote output_path ^ " > " ^ Filename.quote output)
    in
    if status <> 0 then exit status
  in
  let () = measure "run" run in
  let gc_stat = Gc.stat () in
  Printf.printf "contract_bytes=%d\n" (String.length rendered_contract);
  Printf.printf "generated_c_bytes=%d\n" generated_c_size;
  Printf.printf "ocaml_heap_words=%d\n" gc_stat.heap_words;
  Sys.readdir temp_directory
  |> Array.iter (fun name ->
         let path = Filename.concat temp_directory name in
         if not (Sys.is_directory path) then remove_file_if_exists path);
  Unix.rmdir temp_directory
