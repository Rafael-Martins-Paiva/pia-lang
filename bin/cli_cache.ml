module Diagnostic = Pia.Diagnostic

open Cli_common

let run_cache action dir =
  let config = Pia.Build_cache.config ~enabled:true ~dir in
  match action with
  | "info" -> (
      match Pia.Build_cache.info config ~source_name:"." with
      | None ->
          print_endline "cache: disabled";
          Ok ()
      | Some (directory, entries, bytes) ->
          Printf.printf "cache: %s\nentries: %d\nbytes: %d\n" directory entries
            bytes;
          Ok ())
  | "clear" -> (
      match Pia.Build_cache.clear config ~source_name:"." with
      | Ok removed ->
          Printf.printf "cache cleared: %d entr%s removed\n" removed
            (if removed = 1 then "y" else "ies");
          Ok ()
      | Error message ->
          Error [ Diagnostic.error ~code:"E_CACHE" ~message () ])
  | _ -> Error [ usage_diagnostic "`pia cache` expects `info` or `clear`" ]
