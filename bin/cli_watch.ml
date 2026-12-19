open Cli_common
open Cli_parse
open Cli_check
open Cli_test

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
  | "run" -> (
      match run_program request [] with
      | Ok _ -> ()
      | Error diagnostics -> print_diagnostics diagnostics)
  | "test" -> print_result (run_tests request default_test_options)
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
