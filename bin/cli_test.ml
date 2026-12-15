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
