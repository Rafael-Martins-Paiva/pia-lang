module Driver = Pia.Driver
module Diagnostic = Pia.Diagnostic
module Check_session = Pia__Check_session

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
          ~options:
            {
              Driver.default_options with
              Check_session.cache_enabled = false;
            }
          ()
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
  (* Multiline continuation is decided by scanning the accumulated
     lines, never by parsing: unbalanced brackets, an open string,
     a trailing operator/comma, or an indented block opener (`...:`)
     since the last blank line all mean the entry is incomplete. A
     blank line submits a block entry but is kept inside brackets
     or strings, where it carries no meaning. This mirrors how
     Python-style REPLs delimit entries without needing the parser
     to accept partial programs. *)
  let code_part line =
    let length = String.length line in
    let rec scan index in_string escaped =
      if index >= length then length
      else
        let c = line.[index] in
        if in_string then
          if escaped then scan (index + 1) true false
          else if c = '\\' then scan (index + 1) true true
          else if c = '"' then scan (index + 1) false false
          else scan (index + 1) true false
        else if c = '"' then scan (index + 1) true false
        else if c = '#' then index
        else scan (index + 1) false false
    in
    rtrim (String.sub line 0 (scan 0 false false))
  in
  let scan_state lines =
    let text = String.concat "\n" lines in
    let length = String.length text in
    let rec scan index depth in_string escaped =
      if index >= length then (depth, in_string)
      else
        let c = text.[index] in
        if in_string then
          if escaped then scan (index + 1) depth true false
          else if c = '\\' then scan (index + 1) depth true true
          else if c = '"' then scan (index + 1) depth false false
          else scan (index + 1) depth true false
        else
          match c with
          | '#' ->
              let rec to_eol i =
                if i >= length || text.[i] = '\n' then i else to_eol (i + 1)
              in
              scan (to_eol index) depth false false
          | '"' -> scan (index + 1) depth true false
          | '(' | '[' | '{' -> scan (index + 1) (depth + 1) false false
          | ')' | ']' | '}' -> scan (index + 1) (max 0 (depth - 1)) false false
          | _ -> scan (index + 1) depth false false
    in
    scan 0 0 false false
  in
  let ends_with_word word line =
    let wlen = String.length word in
    let llen = String.length line in
    llen > wlen
    && String.sub line (llen - wlen) wlen = word
    &&
    let before = line.[llen - wlen - 1] in
    not
      ((before >= 'a' && before <= 'z')
       || (before >= 'A' && before <= 'Z')
       || (before >= '0' && before <= '9')
       || before = '_')
  in
  let trailing_continuation lines =
    let rec last_code = function
      | [] -> None
      | [ line ] -> Some (code_part line)
      | _line :: rest -> (
          match last_code rest with
          | Some code when code <> "" -> Some code
          | _ -> Some (code_part _line))
    in
    match last_code lines with
    | None -> false
    | Some code ->
        let ends suffix = String.ends_with ~suffix code in
        code <> ""
        && (List.exists ends [ ","; "+"; "-"; "*"; "/"; "%" ]
            || List.exists ends [ "=="; "!="; "<="; ">="; "="; "." ]
            || ends_with_word "and" code
            || ends_with_word "or" code)
  in
  let bracket_or_string lines =
    let depth, in_string = scan_state lines in
    depth > 0 || in_string
  in
  let in_block lines =
    let rec segment acc = function
      | [] -> List.rev acc
      | line :: rest ->
          if String.trim line = "" then segment [] rest
          else segment (line :: acc) rest
    in
    List.exists
      (fun line -> String.ends_with ~suffix:":" (code_part line))
      (segment [] lines)
  in
  let incomplete lines =
    bracket_or_string lines || trailing_continuation lines || in_block lines
  in
  let first_word line =
    let trimmed = String.trim line in
    let length = String.length trimmed in
    let rec scan index =
      if index >= length then index
      else
        let c = trimmed.[index] in
        if
          (c >= 'a' && c <= 'z')
          || (c >= 'A' && c <= 'Z')
          || (c >= '0' && c <= '9')
          || c = '_'
        then scan (index + 1)
        else index
    in
    String.sub trimmed 0 (scan 0)
  in
  let is_statement_start first =
    List.mem (first_word first)
      [
        "if"; "while"; "for"; "match"; "try"; "with"; "borrow"; "select";
        "errdefer";
      ]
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
          let rec collect acc =
            if not (incomplete acc) then acc
            else (
              print_string ".. ";
              flush stdout;
              match read_line_raw () with
              | None -> acc
              | Some raw ->
                  if
                    String.trim raw = ""
                    && not (bracket_or_string acc || trailing_continuation acc)
                  then acc
                  else collect (acc @ [ raw ]))
          in
          let block_lines = collect [ first_raw ] in
          let trimmed_lines = List.map rtrim block_lines in
          (* Pia statements are line-oriented outside brackets: a
             newline after a binary operator is a parse error even
             when the continuation line is indented. Joining such a
             continuation onto its logical line is a REPL-level
             convenience; bracketed continuations are left alone
             because the parser already accepts newlines there.
             Block body lines keep the indentation the user typed. *)
          let rec join_continuations = function
            | [] -> []
            | [ line ] -> [ line ]
            | first :: second :: rest ->
                if
                  String.trim second <> ""
                  && trailing_continuation [ first ]
                  && not (bracket_or_string [ first ])
                then
                  join_continuations
                    ((rtrim first ^ " " ^ String.trim second) :: rest)
                else first :: join_continuations (second :: rest)
          in
          let trimmed_lines = join_continuations trimmed_lines in
          let block = String.concat "\n" trimmed_lines ^ "\n" in
          if is_declaration_start first || is_assignment first then (
            let candidate = decls ^ block in
            if check_program candidate [ "unit" ] then loop candidate
            else loop decls)
          else if is_statement_start first then (
            let _ = build_and_run decls trimmed_lines in
            loop decls)
          else if List.length trimmed_lines > 1 then (
            (* A multiline expression keeps its own indentation under
               the wrapping print call; the closing paren gets its
               own line so block-shaped expressions stay aligned. *)
            let body =
              match trimmed_lines with
              | [] -> []
              | first_line :: rest ->
                  let last =
                    match List.rev rest with
                    | [] -> first_line
                    | last_line :: _ -> last_line
                  in
                  let init =
                    match rest with
                    | [] -> []
                    | _ ->
                        let keep = List.length rest - 1 in
                        List.filteri (fun index _ -> index < keep) rest
                  in
                  ("print(" ^ first_line) :: (init @ [ last ^ ")" ])
            in
            let _ = build_and_run decls body in
            loop decls)
          else
            let _ = build_and_run decls [ "print(" ^ first ^ ")" ] in
            loop decls)
  in
  loop "";
  remove_if_exists source_name;
  (try Unix.rmdir directory with Unix.Unix_error _ -> ())
