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
        ~options:{ Driver.default_options with Pia__Check_session.strict = false } ()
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
          ~options:{ Driver.default_options with Pia__Check_session.strict = false }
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
  let history_file =
    match Sys.getenv_opt "PIA_REPL_HISTORY" with
    | Some path -> Some path
    | None -> (
        match Sys.getenv_opt "HOME" with
        | Some home -> Some (Filename.concat home ".pia_repl_history")
        | None -> None)
  in
  let load_history () =
    match history_file with
    | None -> []
    | Some path -> (
        try
          let channel = open_in_bin path in
          Fun.protect
            ~finally:(fun () -> close_in_noerr channel)
            (fun () ->
              let rec lines acc =
                try lines (input_line channel :: acc)
                with End_of_file -> List.rev acc
              in
              lines [])
        with Sys_error _ -> [])
  in
  let append_history_entry line =
    match history_file with
    | None -> ()
    | Some path -> (
        try
          let descriptor =
            Unix.openfile path
              [ Unix.O_WRONLY; Unix.O_CREAT; Unix.O_APPEND ]
              0o666
          in
          ignore
            (Unix.write_substring descriptor (line ^ "\n") 0
               (String.length line + 1));
          Unix.close descriptor
        with Unix.Unix_error _ | Sys_error _ -> ())
  in
  let history_entries = ref (load_history ()) in
  let record_history line =
    if String.trim line <> "" then begin
      let trimmed = rtrim line in
      history_entries :=
        (if List.length !history_entries >= 1000 then
           List.tl !history_entries
         else !history_entries)
        @ [ trimmed ];
      append_history_entry trimmed
    end
  in
  let ident_words text =
    let words = ref [] in
    let length = String.length text in
    let is_start c =
      (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || c = '_'
    in
    let is_char c = is_start c || (c >= '0' && c <= '9') in
    let index = ref 0 in
    while !index < length do
      if is_start text.[!index] then begin
        let start = !index in
        while !index < length && is_char text.[!index] do
          incr index
        done;
        words :=
          String.sub text start (!index - start) :: !words
      end else incr index
    done;
    !words
  in
  let completion_candidates decls =
    let words =
      Pia__Token.keywords
      @ ident_words decls
      @ List.concat_map ident_words !history_entries
    in
    List.sort_uniq String.compare words
  in
  (* Line reading: plain input_line when stdin is not a terminal;
     otherwise a small raw-mode editor with history (up/down) and
     TAB completion against keywords, session declarations and
     history words. *)
  let read_line_raw ~prompt ~candidates () =
    if not (Unix.isatty Unix.stdin) then
      (try Some (input_line stdin) with End_of_file -> None)
    else begin
      let saved = Unix.tcgetattr Unix.stdin in
      let raw =
        {
          saved with
          Unix.c_icanon = false;
          Unix.c_echo = false;
          Unix.c_isig = false;
        }
      in
      let restore () = Unix.tcsetattr Unix.stdin Unix.TCSANOW saved in
      let finish result =
        restore ();
        result
      in
      let buffer = Buffer.create 64 in
      let cursor = ref 0 in
      let history_index : int option ref = ref None in
      let stash = ref "" in
      let byte = Bytes.create 1 in
      let read_byte () =
        try
          match Unix.read Unix.stdin byte 0 1 with
          | 0 -> None
          | _ -> Some (Bytes.get byte 0)
        with Unix.Unix_error _ -> None
      in
      let redraw () =
        let text = Buffer.contents buffer in
        Printf.fprintf stdout "\r%s%s\027[K" prompt text;
        for _ = 1 to String.length text - !cursor do
          output_char stdout '\b'
        done;
        flush stdout
      in
      let set_buffer text =
        Buffer.clear buffer;
        Buffer.add_string buffer text;
        cursor := String.length text;
        redraw ()
      in
      let insert c =
        let text = Buffer.contents buffer in
        let pos = !cursor in
        let new_text =
          String.sub text 0 pos
          ^ String.make 1 c
          ^ (if pos < String.length text then
               String.sub text pos (String.length text - pos)
             else "")
        in
        Buffer.clear buffer;
        Buffer.add_string buffer new_text;
        cursor := pos + 1;
        redraw ()
      in
      let backspace () =
        if !cursor > 0 then begin
          let text = Buffer.contents buffer in
          let pos = !cursor in
          let new_text =
            String.sub text 0 (pos - 1)
            ^ (if pos < String.length text then
                 String.sub text pos (String.length text - pos)
               else "")
          in
          Buffer.clear buffer;
          Buffer.add_string buffer new_text;
          cursor := pos - 1;
          redraw ()
        end
      in
      let history_move step =
        let entries = !history_entries in
        if entries <> [] then
          match !history_index with
          | None ->
              if step < 0 then begin
                stash := Buffer.contents buffer;
                let idx = List.length entries - 1 in
                history_index := Some idx;
                set_buffer (List.nth entries idx)
              end
          | Some idx ->
              let next = idx + step in
              if next < 0 then begin
                history_index := Some 0;
                set_buffer (List.nth entries 0)
              end else if next >= List.length entries then begin
                history_index := None;
                set_buffer !stash
              end else begin
                history_index := Some next;
                set_buffer (List.nth entries next)
              end
      in
      let common_prefix words =
        match words with
        | [] -> ""
        | first :: _ ->
            let limit =
              List.fold_left
                (fun acc word -> min acc (String.length word))
                (String.length first) words
            in
            let rec find_cut i =
              if i <= 0 then 0
              else if
                List.for_all
                  (fun word ->
                    String.starts_with ~prefix:(String.sub first 0 i) word)
                  words
              then i
              else find_cut (i - 1)
            in
            String.sub first 0 (find_cut limit)
      in
      let complete () =
        let text = Buffer.contents buffer in
        let pos = !cursor in
        let is_char c =
          (c >= 'a' && c <= 'z')
          || (c >= 'A' && c <= 'Z')
          || (c >= '0' && c <= '9')
          || c = '_'
        in
        let rec start_of i =
          if i <= 0 || not (is_char text.[i - 1]) then i
          else start_of (i - 1)
        in
        let start = start_of pos in
        let prefix = String.sub text start (pos - start) in
        if prefix <> "" then begin
          let matches =
            List.filter
              (fun word ->
                String.starts_with ~prefix word && word <> prefix)
              candidates
          in
          match matches with
          | [] -> ()
          | [ one ] ->
              let new_text =
                String.sub text 0 start
                ^ one
                ^ (if pos < String.length text then
                     String.sub text pos (String.length text - pos)
                   else "")
              in
              Buffer.clear buffer;
              Buffer.add_string buffer new_text;
              cursor := start + String.length one;
              redraw ()
          | _ ->
              let common = common_prefix (prefix :: matches) in
              if String.length common > String.length prefix then begin
                let new_text =
                  String.sub text 0 start
                  ^ common
                  ^ (if pos < String.length text then
                       String.sub text pos (String.length text - pos)
                     else "")
                in
                Buffer.clear buffer;
                Buffer.add_string buffer new_text;
                cursor := start + String.length common;
                redraw ()
              end else begin
                Printf.fprintf stdout "\n%s\n" (String.concat "  " matches);
                output_string stdout prompt;
                output_string stdout (Buffer.contents buffer);
                let backspaces =
                  Buffer.length buffer - !cursor
                in
                for _ = 1 to backspaces do
                  output_char stdout '\b'
                done;
                flush stdout
              end
        end
      in
      let handle_escape () =
        match read_byte () with
        | Some '[' -> (
            match read_byte () with
            | Some 'A' -> history_move (-1)
            | Some 'B' -> history_move 1
            | Some 'C' ->
                if !cursor < Buffer.length buffer then begin
                  incr cursor;
                  output_string stdout "\027[C";
                  flush stdout
                end
            | Some 'D' ->
                if !cursor > 0 then begin
                  decr cursor;
                  output_char stdout '\b';
                  flush stdout
                end
            | _ -> ())
        | _ -> ()
      in
      let rec loop () =
        match read_byte () with
        | None ->
            finish
              (if Buffer.length buffer = 0 then None
               else Some (Buffer.contents buffer))
        | Some ('\n' | '\r') ->
            output_char stdout '\n';
            flush stdout;
            finish (Some (Buffer.contents buffer))
        | Some '\x03' ->
            output_string stdout "^C\n";
            flush stdout;
            finish (Some "")
        | Some '\x04' ->
            if Buffer.length buffer = 0 then finish None else loop ()
        | Some '\x1b' ->
            handle_escape ();
            loop ()
        | Some '\t' ->
            complete ();
            loop ()
        | Some ('\127' | '\b') ->
            backspace ();
            loop ()
        | Some c when c >= ' ' ->
            insert c;
            loop ()
        | Some _ -> loop ()
      in
      Unix.tcsetattr Unix.stdin Unix.TCSANOW raw;
      (try loop ()
       with exn ->
         restore ();
         raise exn)
    end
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
        else if
          c = '-' && index + 1 < length && line.[index + 1] = '-'
        then index
        else if c = '*' && index + 1 < length && line.[index + 1] = '-' then
          let rec find_close cursor =
            if cursor + 1 >= length then length
            else if line.[cursor] = '*' && line.[cursor + 1] = '-' then
              cursor + 2
            else find_close (cursor + 1)
          in
          scan (find_close (index + 2)) false false
        else scan (index + 1) false false
    in
    rtrim (String.sub line 0 (scan 0 false false))
  in
  let scan_state lines =
    let text = String.concat "\n" lines in
    let length = String.length text in
    let at index char =
      index + 1 < length && text.[index] = '*' && text.[index + 1] = char
    in
    let rec scan index depth in_string escaped in_comment =
      if index >= length then (depth, in_string, in_comment)
      else
        let c = text.[index] in
        if in_string then
          if escaped then scan (index + 1) depth true false in_comment
          else if c = '\\' then scan (index + 1) depth true true in_comment
          else if c = '"' then scan (index + 1) depth false false in_comment
          else scan (index + 1) depth true false in_comment
        else if in_comment then
          if at index '-' then
            scan (index + 2) depth false false false
          else scan (index + 1) depth false false true
        else
          match c with
          | '-' when index + 1 < length && text.[index + 1] = '-' ->
              let rec to_eol i =
                if i >= length || text.[i] = '\n' then i else to_eol (i + 1)
              in
              scan (to_eol index) depth false false false
          | '*' when at index '-' ->
              scan (index + 2) depth false false true
          | '"' -> scan (index + 1) depth true false false
          | '(' | '[' | '{' -> scan (index + 1) (depth + 1) false false false
          | ')' | ']' | '}' ->
              scan (index + 1) (max 0 (depth - 1)) false false false
          | _ -> scan (index + 1) depth false false false
    in
    scan 0 0 false false false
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
    let depth, in_string, in_comment = scan_state lines in
    depth > 0 || in_string || in_comment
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
  let type_of_expression decls expression =
    let stdio_import =
      if contains_substring decls "from std_io import" then ""
      else "from std_io import print\n"
    in
    let source =
      stdio_import ^ decls
      ^ "\ndef __repl_probe():\n    return (" ^ expression ^ ")\n"
    in
    match
      Pia.check_source_checked ~source_name ~contents:source
        ~options:{ Driver.default_options with Pia__Check_session.strict = false } ()
    with
    | Ok checked ->
        let probes =
          List.concat_map
            (fun (m : Pia__Checker.checked_module) ->
              m.Pia__Checker.checked_functions)
            checked.Pia__Checker.modules
        in
        (match
           List.find_opt
             (fun (f : Pia__Checker.checked_function) ->
               f.Pia__Checker.checked_function_info
                 .Pia__Check_registry.func_short_name
               = "__repl_probe")
             probes
         with
        | Some probe ->
            print_endline
              (Pia__Check_types.type_name
                 probe.Pia__Checker.checked_function_info
                   .Pia__Check_registry.func_return)
        | None -> prerr_endline "error[E_REPL]: could not type expression")
    | Error diagnostics -> print_diagnostics diagnostics
  in
  let repl_help =
    String.concat "\n"
      [
        ":help          show this help";
        ":type <expr>   print the type of an expression in the current session";
        "quit / exit    leave the REPL";
        "Up/down arrows recall history; TAB completes identifiers";
        "               (history persists in ~/.pia_repl_history)";
      ]
  in
  let rec loop decls =
    print_string "pia> ";
    flush stdout;
    let candidates = completion_candidates decls in
    match read_line_raw ~prompt:"pia> " ~candidates () with
    | None -> ()
    | Some first_raw ->
        record_history first_raw;
        let first = String.trim first_raw in
        if first = "quit" || first = "exit" then ()
        else if first = ":help" then (
          print_endline repl_help;
          loop decls)
        else if String.starts_with ~prefix:":type " first then (
          type_of_expression decls
            (String.trim (String.sub first 6 (String.length first - 6)));
          loop decls)
        else if first = "" then loop decls
        else (
          let rec collect acc =
            if not (incomplete acc) then acc
            else (
              print_string ".. ";
              flush stdout;
              match read_line_raw ~prompt:".. " ~candidates () with
              | None -> acc
              | Some raw ->
                  record_history raw;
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
          let rec join_continuations seen = function
            | [] -> []
            | [ line ] -> [ line ]
            | first :: second :: rest ->
                if
                  String.trim second <> ""
                  && trailing_continuation [ first ]
                  && not (bracket_or_string (seen @ [ first ]))
                then
                  join_continuations seen
                    ((rtrim first ^ " " ^ String.trim second) :: rest)
                else
                  first :: join_continuations (seen @ [ first ])
                               (second :: rest)
          in
          let trimmed_lines = join_continuations [] trimmed_lines in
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
