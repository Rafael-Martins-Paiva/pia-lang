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

(* Watched set: the entry file plus every local module reachable
   through its import graph. Imports are collected by parsing (not
   checking) each reachable file, so a file mid-edit with a parse
   error still watches the imports it had; dotted names resolve
   against the importing file's directory with progressively
   shorter prefixes (file `a/b.pia` preferred over nested `b`
   inside `a.pia`, mirroring loader precedence). Shipped stdlib
   modules (not found locally) are not watched. The set is
   recomputed every poll, so imports added while watching enter
   the set without a restart, and a changed set counts as a change
   even if no mtime moved. *)
let imports_of_file path =
  match read_file path with
  | Error _ -> []
  | Ok contents -> (
      try
        let module_ = Pia__Parser.parse_source ~file:path contents in
        let names = ref [] in
        let rec visit_items items =
          List.iter
            (fun item ->
              match item with
              | Pia__Ast.Import import ->
                  names := import.Pia__Ast.module_name :: !names
              | Pia__Ast.Submodule submodule ->
                  visit_items submodule.Pia__Ast.items
              | _ -> ())
            items
        in
        visit_items module_.Pia__Ast.items;
        !names
      with _ -> [])

let resolve_import importing_path dotted =
  let directory = Filename.dirname importing_path in
  let parts = String.split_on_char '.' dotted in
  let rec find count =
    if count <= 0 then None
    else
      let path =
        List.fold_left Filename.concat directory
          (List.filteri (fun i _ -> i < count) parts)
        ^ ".pia"
      in
      if Sys.file_exists path then Some path else find (count - 1)
  in
  find (List.length parts)

let watched_files entry =
  let visited = ref [] in
  let rec visit path =
    if List.mem path !visited then ()
    else begin
      visited := path :: !visited;
      List.iter
        (fun dotted ->
          match resolve_import path dotted with
          | Some dependency -> visit dependency
          | None -> ())
        (imports_of_file path)
    end
  in
  visit entry;
  List.sort_uniq String.compare !visited

let watch_snapshot entry =
  List.map (fun path -> (path, file_mtime path)) (watched_files entry)

let rec watch_loop request action last_snapshot first =
  let current_snapshot = watch_snapshot request.source_name in
  let changed = first || current_snapshot <> last_snapshot in
  if changed then run_watch_action request action;
  Unix.sleepf 0.5;
  watch_loop request action current_snapshot false

let run_watch request action once =
  if not (Sys.file_exists request.source_name) then
    Error [ io_diagnostic request.source_name "watch source does not exist" ]
  else if once then (
    run_watch_action request action;
    Ok ())
  else
    try watch_loop request action (watch_snapshot request.source_name) true with
    | Unix.Unix_error (_, _, _) ->
        Error [ io_diagnostic request.source_name "watch failed" ]
    | Sys_error message -> Error [ io_diagnostic request.source_name message ]
