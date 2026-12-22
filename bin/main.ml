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
open Cli_pion
open Cli_debug

let json_requested argv =
  match Array.to_list argv with
  | _program :: "check" :: rest -> List.mem "--json" rest
  | _ -> false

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
  | Ok (Test (request, test_options)) -> (
      match run_tests request test_options with
      | Ok () -> 0
      | Error diagnostics ->
          print_diagnostics diagnostics;
          1)
  | Ok (Test_snapshot ((request, test_options), update_snapshots)) -> (
      match run_tests_snapshot request true update_snapshots test_options with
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
  | Ok (Keygen path) -> (
      match run_keygen path with
      | Ok () -> 0
      | Error diagnostics ->
          print_diagnostics diagnostics;
          1)
  | Ok Repl ->
      run_repl ();
      0
  | Ok Lsp -> run_lsp ()
  | Ok Debug_adapter -> run_debug_adapter ()
  | Ok (Cache (action, dir)) -> (
      match run_cache action dir with
      | Ok () -> 0
      | Error diagnostics ->
          print_diagnostics diagnostics;
          1)
  | Ok (Pion_add (name, path, directory)) -> (
      match run_pion_add name path directory with
      | Ok () -> 0
      | Error diagnostics ->
          print_diagnostics diagnostics;
          1)
  | Ok (Pion_sign (key_path, directory)) -> (
      match run_pion_sign key_path directory with
      | Ok () -> 0
      | Error diagnostics ->
          print_diagnostics diagnostics;
          1)
  | Ok (Pion_remove (name, directory)) -> (
      match run_pion_remove name directory with
      | Ok () -> 0
      | Error diagnostics ->
          print_diagnostics diagnostics;
          1)
  | Ok (Pion_update (name_opt, directory)) -> (
      match run_pion_update name_opt directory with
      | Ok () -> 0
      | Error diagnostics ->
          print_diagnostics diagnostics;
          1)
  | Ok (Pion (action, directory)) -> (
      match run_pion action directory with
      | Ok () -> 0
      | Error diagnostics ->
          print_diagnostics diagnostics;
          1)
  | Ok (Watch (request, action, once)) -> (
      match run_watch request action once with
      | Ok () -> 0
      | Error diagnostics ->
          print_diagnostics diagnostics;
          1)

let () = exit (main Sys.argv)
