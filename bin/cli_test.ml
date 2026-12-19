module Diagnostic = Pia.Diagnostic

open Cli_common
open Cli_parse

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

let status_to_code = function
  | Unix.WEXITED code -> code
  | Unix.WSIGNALED signal -> 128 + signal
  | Unix.WSTOPPED _ -> 1

(* Run [executable] with stdout/stderr redirected to [output_path],
   optionally bounded by [timeout_secs] (0 = unbounded). Returns
   (exit_code, timed_out). A timed-out child is SIGKILLed and
   reported with the conventional timeout status 124. *)
let run_exec_with_timeout executable output_path timeout_secs =
  flush_all ();
  match Unix.fork () with
  | 0 ->
      let descriptor =
        Unix.openfile output_path
          [ Unix.O_WRONLY; Unix.O_CREAT; Unix.O_TRUNC ]
          0o666
      in
      Unix.dup2 descriptor Unix.stdout;
      Unix.dup2 descriptor Unix.stderr;
      (try Unix.execv executable [| executable |]
       with Unix.Unix_error _ -> Unix._exit 127)
  | pid ->
      if timeout_secs <= 0 then begin
        let _, status = Unix.waitpid [] pid in
        (status_to_code status, false)
      end else begin
        let deadline =
          Unix.gettimeofday () +. float_of_int timeout_secs
        in
        let rec loop () =
          match Unix.waitpid [ Unix.WNOHANG ] pid with
          | waited_pid, status when waited_pid = pid ->
              (status_to_code status, false)
          | _ ->
              if Unix.gettimeofday () >= deadline then begin
                (try Unix.kill pid Sys.sigkill
                 with Unix.Unix_error _ -> ());
                ignore (Unix.waitpid [] pid);
                (124, true)
              end else begin
                Unix.sleepf 0.01;
                loop ()
              end
        in
        loop ()
      end

let run_one_test_snapshot options timeout_secs source_name snapshot
    update_snapshots =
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
          let status, timed_out =
            (try run_exec_with_timeout executable output_path timeout_secs
             with Unix.Unix_error _ -> (127, false))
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
            if timed_out then
              Printf.eprintf "test timed out after %d seconds\n" timeout_secs
            else if not runtime_passed then (
              if output <> "" then prerr_endline output;
              Printf.eprintf "test exited with status %d\n" status));
          cleanup_test_artifacts artifact;
          passed)

let string_contains_substring haystack needle =
  let needle_length = String.length needle in
  let haystack_length = String.length haystack in
  let rec search index =
    if index + needle_length > haystack_length then false
    else if String.sub haystack index needle_length = needle then true
    else search (index + 1)
  in
  needle_length = 0 || search 0

let finish_tests passed failed =
  Printf.printf "tests=%d failures=%d\n" (passed + failed) failed;
  flush_all ();
  if failed = 0 then Ok ()
  else
    Error
      [
        Diagnostic.error ~code:"E_TEST"
          ~message:("tests failed: " ^ string_of_int failed)
          ();
      ]

let run_tests_snapshot request snapshot update_snapshots test_options =
  if not (Sys.file_exists request.source_name) then
    Error [ io_diagnostic request.source_name "test path does not exist" ]
  else
    let tests = discover_tests request.source_name in
    let tests =
      match test_options.test_filter with
      | None -> tests
      | Some needle ->
          List.filter
            (fun test -> string_contains_substring test needle)
            tests
    in
    let run_sequential () =
      let rec run remaining passed failed =
        match remaining with
        | [] -> finish_tests passed failed
        | test :: rest ->
            if
              run_one_test_snapshot request.options
                test_options.test_timeout_secs test snapshot update_snapshots
            then run rest (passed + 1) failed
            else run rest passed (failed + 1)
      in
      run tests 0 0
    in
    let total = List.length tests in
    let workers = min test_options.test_jobs total in
    if workers <= 1 then run_sequential ()
    else begin
      (* Workers each run a strided slice of the test list and
         report "<passed> <failed>" over a pipe; per-test ok/not-ok
         lines go straight to the shared stdout/stderr. *)
      flush_all ();
      let indexed = List.mapi (fun i t -> (i, t)) tests in
      let pipes_and_pids =
        List.init workers (fun worker ->
            let read_fd, write_fd = Unix.pipe () in
            let pid =
              match Unix.fork () with
              | 0 ->
                  Unix.close read_fd;
                  let mine =
                    List.filter
                      (fun (i, _) -> i mod workers = worker)
                      indexed
                  in
                  let passed, failed =
                    List.fold_left
                      (fun (passed, failed) (_, test) ->
                        if
                          run_one_test_snapshot request.options
                            test_options.test_timeout_secs test snapshot
                            update_snapshots
                        then (passed + 1, failed)
                        else (passed, failed + 1))
                      (0, 0) mine
                  in
                  flush_all ();
                  ignore
                    (Unix.write_substring write_fd
                       (string_of_int passed ^ " " ^ string_of_int failed ^ "\n")
                       0 (String.length (string_of_int passed ^ " " ^ string_of_int failed ^ "\n")));
                  Unix.close write_fd;
                  Unix._exit 0
              | pid -> pid
            in
            Unix.close write_fd;
            (read_fd, pid))
      in
      let read_counts read_fd =
        let buffer = Buffer.create 32 in
        let chunk = Bytes.create 64 in
        let rec loop () =
          match Unix.read read_fd chunk 0 (Bytes.length chunk) with
          | 0 -> ()
          | n ->
              Buffer.add_subbytes buffer chunk 0 n;
              loop ()
        in
        (try loop () with Unix.Unix_error _ -> ());
        Unix.close read_fd;
        match String.split_on_char ' ' (String.trim (Buffer.contents buffer)) with
        | [ p; f ] -> (
            match (int_of_string_opt p, int_of_string_opt f) with
            | Some p, Some f -> (p, f)
            | _ -> (0, 1))
        | _ -> (0, 1)
      in
      let counts =
        List.map
          (fun (read_fd, pid) ->
            let counts = read_counts read_fd in
            ignore (Unix.waitpid [] pid);
            counts)
          pipes_and_pids
      in
      let passed =
        List.fold_left (fun total (p, _) -> total + p) 0 counts
      in
      let failed =
        List.fold_left (fun total (_, f) -> total + f) 0 counts
      in
      finish_tests passed failed
    end

let run_tests request test_options =
  run_tests_snapshot request false false test_options
