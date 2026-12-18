module Driver = Pia.Driver
module Diagnostic = Pia.Diagnostic

open Cli_common
open Cli_parse

let run_check_with_warnings request =
  match read_file request.source_name with
  | Error message -> Error [ io_diagnostic request.source_name message ]
  | Ok contents ->
      Pia.check_source_with_warnings ~source_name:request.source_name
        ~contents ~options:request.options ()

let print_warnings warnings =
  if warnings <> [] then print_diagnostics warnings

let run_check request =
  match run_check_with_warnings request with
  | Ok warnings ->
      print_warnings warnings;
      Ok ()
  | Error diagnostics -> Error diagnostics

let run_contract request =
  match read_file request.source_name with
  | Error message -> Error [ io_diagnostic request.source_name message ]
  | Ok contents -> (
      match
        Pia.contract_source_with_warnings ~source_name:request.source_name
          ~contents ~options:request.options ()
      with
      | Ok (rendered, warnings) ->
          print_warnings warnings;
          Ok rendered
      | Error diagnostics -> Error diagnostics)

let hex_encode bytes =
  let output = Buffer.create (String.length bytes * 2) in
  String.iter
    (fun byte ->
      Buffer.add_string output (Printf.sprintf "%02x" (Char.code byte)))
    bytes;
  Buffer.contents output

let run_keygen path =
  try
    let seed = Pia__Contract_trust.random_seed () in
    let descriptor =
      Unix.openfile path [ Unix.O_WRONLY; Unix.O_CREAT; Unix.O_TRUNC ] 0o600
    in
    Fun.protect
      ~finally:(fun () -> Unix.close descriptor)
      (fun () ->
        ignore (Unix.fchmod descriptor 0o600);
        let _written =
          Unix.write_substring descriptor (hex_encode seed ^ "\n") 0
            (String.length (hex_encode seed) + 1)
        in
        ());
    let public = Pia__Ed25519.public_key_of_seed seed in
    print_endline
      (Pia__Contract_trust.key_id_of_public public ^ " " ^ hex_encode public);
    Ok ()
  with Sys_error message -> Error [ io_diagnostic path message ]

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

let doc_short_name name =
  match String.rindex_opt name ':' with
  | Some index -> String.sub name (index + 1) (String.length name - index - 1)
  | None -> name

let doc_contract_items rendered =
  try
    let json = Pia.Json.parse rendered in
    match Pia.Json.get "exposed_items" json with
    | Some (Pia.Json.Arr items) ->
        List.filter_map
          (fun item ->
            match
              ( Option.bind (Pia.Json.get "kind" item) Pia.Json.as_string,
                Option.bind (Pia.Json.get "name" item) Pia.Json.as_string,
                Option.bind
                  (Pia.Json.get "type_signature" item)
                  Pia.Json.as_string )
            with
            | Some kind, Some name, Some signature ->
                Some (kind, name, signature)
            | _ -> None)
          items
    | _ -> []
  with Pia.Json.Parse_error _ -> []

let run_doc request =
  match read_file request.source_name with
  | Error message -> Error [ io_diagnostic request.source_name message ]
  | Ok contents -> (
      match
        Pia.contract_source_with_warnings ~source_name:request.source_name
          ~contents ~options:request.options ()
      with
      | Error diagnostics -> Error diagnostics
      | Ok (rendered_contract, warnings) ->
          print_warnings warnings;
          let title =
            match
              Filename.chop_suffix_opt ~suffix:".pia"
                (Filename.basename request.source_name)
            with
            | Some name -> name
            | None -> Filename.basename request.source_name
          in
          let comments = doc_comments contents in
          let _ = title in
          let sections =
            List.concat_map
              (fun (_kind, name, signature) ->
                let short = doc_short_name name in
                let comment =
                  match List.assoc_opt short comments with
                  | Some found -> found
                  | None -> (
                      match List.assoc_opt name comments with
                      | Some found -> found
                      | None -> [])
                in
                [ "## " ^ short; ""; "```pia"; signature; "```"; "" ]
                @ (match comment with [] -> [] | _ -> comment @ [ "" ]))
              (doc_contract_items rendered_contract)
          in
          let rendered_doc =
            String.concat "\n"
              ([
                 "# " ^ title;
                 "";
                 "Checked Pia contract for `" ^ request.source_name ^ "`.";
                 "";
               ]
              @ sections
              @ [
                  "## Contract";
                  "";
                  "```json";
                  rendered_contract;
                  "```";
                  "";
                ])
          in
          print_string rendered_doc;
          Ok ())

let run_build_request request =
  match read_file request.source_name with
  | Error message -> Error [ io_diagnostic request.source_name message ]
  | Ok contents -> (
      match
        Pia.build_source_with_warnings ~source_name:request.source_name
          ~contents ~options:request.options ()
      with
      | Ok (artifact, warnings) ->
          print_warnings warnings;
          Ok artifact
      | Error diagnostics -> Error diagnostics)

(* Execute the built program directly (no shell, so program arguments
   need no quoting) and return its exit code: the status becomes the
   `pia run` process status, including `main -> int` results. A
   program killed by a signal reports 128 + signal number. *)
let run_program request program_args =
  match run_build_request request with
  | Error diagnostics -> Error diagnostics
  | Ok artifact ->
      let executable =
        if Filename.is_relative artifact && Filename.dirname artifact = "." then
          Filename.concat Filename.current_dir_name artifact
        else artifact
      in
      let argv = Array.of_list (executable :: program_args) in
      try
        match Unix.fork () with
        | 0 ->
            (try Unix.execv executable argv
             with Unix.Unix_error _ -> Unix._exit 127)
        | pid -> (
            let _, status = Unix.waitpid [] pid in
            match status with
            | Unix.WEXITED code -> Ok code
            | Unix.WSIGNALED signal -> Ok (128 + signal)
            | Unix.WSTOPPED _ -> Ok 1)
      with Unix.Unix_error (Unix.ENOENT, _, _) ->
        Error
          [
            Diagnostic.error ~code:"E_RUN"
              ~message:("cannot execute built program `" ^ executable ^ "`")
              ~hints:[ "inspect the program output above" ]
              ();
          ]
