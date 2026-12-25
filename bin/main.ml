module Driver = Pia.Driver
module Diagnostic = Pia.Diagnostic
open Cli_common
open Cli_parse
open Cli_check
open Cli_scaffold
open Cli_explain
open Cli_repl
open Cli_lsp
open Cli_cache
open Cli_test
open Cli_watch
open Cli_debug

let json_requested argv =
  match Array.to_list argv with
  | _program :: "check" :: rest -> List.mem "--json" rest
  | _ -> false

let dispatch_unit result =
  match result with
  | Ok () -> 0
  | Error diagnostics ->
      print_diagnostics diagnostics;
      1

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
  | Ok (Check request) -> dispatch_unit (run_check request)
  | Ok (Check_json request) -> (
      match run_check_with_warnings request with
      | Ok warnings ->
          print_diagnostics_json warnings;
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
  | Ok (Run (request, program_args)) -> (
      match run_program request program_args with
      | Ok exit_code -> exit_code
      | Error diagnostics ->
          print_diagnostics diagnostics;
          1)
  | Ok (Test (request, test_options)) ->
      dispatch_unit (run_tests request test_options)
  | Ok (Test_snapshot ((request, test_options), update_snapshots)) ->
      dispatch_unit
        (run_tests_snapshot request true update_snapshots test_options)
  | Ok (Fmt (source_name, write, check)) ->
      dispatch_unit (run_format source_name write check)
  | Ok (Doc request) -> dispatch_unit (run_doc request)
  | Ok (New directory) -> dispatch_unit (run_new directory)
  | Ok (Clean directory) -> dispatch_unit (run_clean directory)
  | Ok (Explain code) -> dispatch_unit (run_explain code)
  | Ok (Keygen path) -> dispatch_unit (run_keygen path)
  | Ok Repl ->
      run_repl ();
      0
  | Ok Lsp -> run_lsp ()
  | Ok Debug_adapter -> run_debug_adapter ()
  | Ok (Cache (action, dir)) -> dispatch_unit (run_cache action dir)
  | Ok (Watch (request, action, once)) ->
      dispatch_unit (run_watch request action once)

let () = exit (main Sys.argv)
