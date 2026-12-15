module Driver = Pia.Driver
module Diagnostic = Pia.Diagnostic

open Cli_common

let run_repl () =
  let directory = Filename.temp_file "pia-repl-" "" in
  (try Sys.remove directory with Sys_error _ -> ());
  (try Sys.mkdir directory 0o700 with Sys_error _ -> ());
  let source_name = Filename.concat directory "repl.pia" in
  let contains_substring haystack needle =
    let needle_length = String.length needle in
    let rec search index =
      if index + needle_length > String.length haystack then false
      else if String.sub haystack index needle_length = needle then true
      else search (index + 1)
    in
    needle_length = 0 || search 0
  in
  let rtrim line =
    let rec last index =
      if index < 0 then -1
      else
        match line.[index] with
        | ' ' | '\t' | '\r' -> last (index - 1)
        | _ -> index
    in
    let end_index = last (String.length line - 1) in
    if end_index < 0 then "" else String.sub line 0 (end_index + 1)
  in
  let remove_if_exists path =
    if Sys.file_exists path then try Sys.remove path with Sys_error _ -> ()
  in
  let artifact =
    match Filename.chop_suffix_opt ~suffix:".pia" source_name with
    | Some base -> base ^ ".exe"
    | None -> source_name ^ ".exe"
  in
  let write_source source =
    remove_if_exists source_name;
    let channel = open_out_bin source_name in
    Fun.protect
      ~finally:(fun () -> close_out_noerr channel)
      (fun () -> output_string channel source)
  in
  (* The session is the accumulated declaration text. Every evaluation
     rebuilds one program from declaration prefix + generated main, so
     module-level bindings, sequential assignments, imports and function
     definitions entered earlier stay in scope for later lines. *)
  let program_source ~decls ~body_lines =
    let stdio_import =
      if contains_substring decls "from std_io import" then ""
      else "from std_io import print\n"
    in
    let body =
      String.concat "\n"
        (List.map
           (fun line ->
             if String.trim line = "" then "" else "    " ^ line)
           body_lines)
    in
    stdio_import ^ decls ^ "\ndef main() -> unit:\n" ^ body ^ "\n"
  in
  let check_program decls body_lines =
    let source = program_source ~decls ~body_lines in
    match
      Pia.check_source ~source_name ~contents:source
        ~options:Driver.default_options ()
    with
    | Ok () -> true
    | Error diagnostics ->
        print_diagnostics diagnostics;
        false
  in
  let build_and_run decls body_lines =
    let source = program_source ~decls ~body_lines in
    write_source source;
    remove_if_exists artifact;
    remove_if_exists (artifact ^ ".c");
    remove_if_exists (artifact ^ ".build.log");
    let ran =
      match
        Pia.build_source ~source_name ~contents:source
          ~options:Driver.default_options ()
      with
      | Error diagnostics ->
          print_diagnostics diagnostics;
          false
      | Ok _ ->
          let executable =
            if Filename.is_relative artifact then
              Filename.concat Filename.current_dir_name artifact
            else artifact
          in
          let status = Sys.command (Filename.quote executable) in
          if status <> 0 then (
            print_diagnostics
              [
                Diagnostic.error ~code:"E_RUN"
                  ~message:"expression evaluation failed" ();
              ];
            false)
          else true
    in
    remove_if_exists artifact;
    remove_if_exists (artifact ^ ".c");
    remove_if_exists (artifact ^ ".build.log");
    ran
  in
  let is_assignment line =
    let length = String.length line in
    let is_ident_start c =
      (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || c = '_'
    in
    let is_ident_char c = is_ident_start c || (c >= '0' && c <= '9') in
    if length = 0 || not (is_ident_start line.[0]) then false
    else
      let rec scan index =
        if index >= length then false
        else if is_ident_char line.[index] then scan (index + 1)
        else if line.[index] = ' ' || line.[index] = '\t' then scan (index + 1)
        else if line.[index] = '=' then
          index + 1 < length && line.[index + 1] <> '='
        else false
      in
      scan 1
  in
  let starts_with_any prefixes line =
    List.exists (fun prefix -> String.starts_with ~prefix line) prefixes
  in
  let is_declaration_start line =
    starts_with_any
      [
        "from ";
        "def ";
        "record ";
        "enum ";
        "exception ";
        "module ";
        "type ";
        "opaque ";
        "let ";
        "#[";
      ]
      line
  in
  let read_line_raw () =
    try Some (input_line stdin) with End_of_file -> None
  in
  let rec loop decls =
    print_string "pia> ";
    flush stdout;
    match read_line_raw () with
    | None -> ()
    | Some first_raw ->
        let first = String.trim first_raw in
        if first = "quit" || first = "exit" then ()
        else if first = "" then loop decls
        else (
          (* A declaration block continues over following lines until a
             blank line: openers end with `:` or are attributes. *)
          let needs_block =
            String.ends_with ~suffix:":" first
            || String.starts_with ~prefix:"#[" first
          in
          let rec collect acc =
            if not needs_block then acc
            else (
              print_string ".. ";
              flush stdout;
              match read_line_raw () with
              | None -> acc
              | Some raw ->
                  if String.trim raw = "" then acc
                  else collect (acc @ [ raw ]))
          in
          let block_lines = collect [ first_raw ] in
          let block =
            String.concat "\n" (List.map rtrim block_lines) ^ "\n"
          in
          if
            is_declaration_start first || is_assignment first
          then (
            let candidate = decls ^ block in
            if check_program candidate [ "unit" ] then loop candidate
            else loop decls)
          else
            let _ = build_and_run decls [ "print(" ^ first ^ ")" ] in
            loop decls)
  in
  loop "";
  remove_if_exists source_name;
  (try Unix.rmdir directory with Unix.Unix_error _ -> ())
