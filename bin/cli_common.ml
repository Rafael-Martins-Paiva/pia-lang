module Diagnostic = Pia.Diagnostic
module Json = Pia.Json

let usage =
  String.concat "\n"
    [
      "Usage:";
      "  pia check [--release] [--strict] [--unseal=module|*] \
       [--no-expose-all] [--json] [--trust-root <file>] [--trust-revoke \
       <file>] <file.pia>";
      "  pia contract [--release] [--strict] [--unseal=module|*] [--sign-key \
       <keyfile>] <file.pia>";
      "  pia build [--release] [--strict] [--unseal=module|*] [--object] \
       [--no-cache] [--cache-dir <dir>] [--c-file <file.c>]... [--trust-root \
       <file>] [--trust-revoke <file>] <file.pia>";
      "  pia run [--release] [--strict] [--unseal=module|*] [--no-cache] \
       [--cache-dir <dir>] [--c-file <file.c>]... [--trust-root <file>] \
       [--trust-revoke <file>] [--debug] <file.pia> [-- <program-args>...]";
      "  pia cache info|clear [--cache-dir <dir>]";
      "  pia keygen <keyfile>";
      "  pia test [file-or-directory] [--timeout <secs>] [--filter <substr>] \
       [-j <jobs>] [--snapshot|--update-snapshots]";
      "  pia fmt [--check|--write] <file.pia>";
      "  pia doc <file.pia>";
      "  pia new <directory>";
      "  pia clean [directory]";
      "  pia explain <diagnostic-code>";
      "  pia repl";
      "  pia lsp";
      "  pia debug";
      "  pia watch [file.pia] [check|build|run|test] [--once]";
      "  pia version";
      "  pia help";
    ]

let usage_diagnostic message =
  Diagnostic.error ~code:"E_USAGE" ~message
    ~hints:[ "run `pia help` for usage" ]
    ()

let io_diagnostic path message =
  Diagnostic.error ~code:"E_IO" ~message
    ~hints:[ "check the path and permissions for `" ^ path ^ "`" ]
    ()

let read_file path =
  try
    let channel = open_in_bin path in
    let contents =
      Fun.protect
        ~finally:(fun () -> close_in_noerr channel)
        (fun () ->
          let length = in_channel_length channel in
          really_input_string channel length)
    in
    Ok contents
  with Sys_error message -> Error message

let print_diagnostics diagnostics =
  prerr_endline (Diagnostic.render_all diagnostics)

let print_diagnostics_json diagnostics =
  print_endline (Diagnostic.render_json diagnostics)

let contains_substring haystack needle =
  let needle_length = String.length needle in
  let haystack_length = String.length haystack in
  let rec search index =
    if index + needle_length > haystack_length then false
    else if String.sub haystack index needle_length = needle then true
    else search (index + 1)
  in
  needle_length = 0 || search 0

let remove_if_exists path =
  if Sys.file_exists path then try Sys.remove path with Sys_error _ -> ()

let artifact_base source_name =
  match Filename.chop_suffix_opt ~suffix:".pia" source_name with
  | Some base -> base ^ ".exe"
  | None -> source_name ^ ".exe"

let status_to_code = function
  | Unix.WEXITED code -> code
  | Unix.WSIGNALED signal -> 128 + signal
  | Unix.WSTOPPED _ -> 1

let is_ident_char c =
  (c >= 'a' && c <= 'z')
  || (c >= 'A' && c <= 'Z')
  || (c >= '0' && c <= '9')
  || c = '_'

(* Execute [executable] directly (no shell), inheriting stdio, and
   return its exit code (128 + signal when killed). A failed exec in
   the child reports 127. *)
let exec_and_wait executable args =
  flush_all ();
  match Unix.fork () with
  | 0 -> (
      try Unix.execv executable (Array.of_list (executable :: args))
      with Unix.Unix_error _ -> Unix._exit 127)
  | pid ->
      let rec wait () =
        try
          let _, status = Unix.waitpid [] pid in
          status_to_code status
        with Unix.Unix_error (Unix.EINTR, _, _) -> wait ()
      in
      wait ()

(* Content-Length framed JSON messages on stdio, shared by the LSP
   and DAP servers. Returns [None] on EOF, a missing/invalid length
   header, or a truncated body. *)
let send_json value =
  let body = Json.render value in
  Printf.printf "Content-Length: %d\r\n\r\n%s" (String.length body) body;
  flush stdout

let read_message () =
  let content_length = ref None in
  let rec read_headers () =
    match input_line stdin with
    | exception End_of_file -> None
    | line ->
        let line = String.trim line in
        if line = "" then Some ()
        else if String.starts_with ~prefix:"Content-Length:" line then (
          (match
             int_of_string_opt
               (String.trim
                  (String.sub line
                     (String.length "Content-Length:")
                     (String.length line - String.length "Content-Length:")))
           with
          | Some parsed -> content_length := Some parsed
          | None -> ());
          read_headers ())
        else read_headers ()
  in
  match read_headers () with
  | None -> None
  | Some () -> (
      match !content_length with
      | None -> None
      | Some length when length < 0 -> None
      | Some length -> (
          try Some (really_input_string stdin length) with End_of_file -> None))

let doc_comment_of_line line =
  let trimmed = String.trim line in
  if String.starts_with ~prefix:"#[" trimmed then None
  else if String.starts_with ~prefix:"--" trimmed then
    Some (String.trim (String.sub trimmed 2 (String.length trimmed - 2)))
  else None

let find_block_comment_close text =
  let length = String.length text in
  let rec scan index =
    if index + 1 >= length then None
    else if text.[index] = '*' && text.[index + 1] = '-' then Some index
    else scan (index + 1)
  in
  scan 0

let doc_item_name_of_line line =
  let trimmed = String.trim line in
  let length = String.length trimmed in
  let ident_at start =
    let rec scan index =
      if index < length && is_ident_char trimmed.[index] then scan (index + 1)
      else index
    in
    let stop = scan start in
    if stop > start then Some (String.sub trimmed start (stop - start))
    else None
  in
  let keywords =
    [ "def "; "record "; "enum "; "exception "; "type "; "opaque " ]
  in
  let by_keyword =
    List.find_map
      (fun keyword ->
        if String.starts_with ~prefix:keyword trimmed then
          ident_at (String.length keyword)
        else None)
      keywords
  in
  match by_keyword with
  | Some _ as found -> found
  | None -> (
      match ident_at 0 with
      | None -> None
      | Some name ->
          let index = String.length name in
          let rec skip_spaces i =
            if i < length && trimmed.[i] = ' ' then skip_spaces (i + 1) else i
          in
          let next = skip_spaces index in
          if next < length && (trimmed.[next] = '=' || trimmed.[next] = ':')
          then Some name
          else None)

let doc_comments source =
  let lines = String.split_on_char '\n' source in
  let result = ref [] in
  let pending = ref [] in
  let in_block_comment = ref false in
  List.iter
    (fun line ->
      let trimmed = String.trim line in
      if !in_block_comment then (
        match find_block_comment_close trimmed with
        | Some close ->
            let text = String.trim (String.sub trimmed 0 close) in
            if text <> "" then pending := text :: !pending;
            in_block_comment := false
        | None -> if trimmed <> "" then pending := trimmed :: !pending)
      else if String.starts_with ~prefix:"*-" trimmed then (
        let rest = String.sub trimmed 2 (String.length trimmed - 2) in
        match find_block_comment_close rest with
        | Some close ->
            let text = String.trim (String.sub rest 0 close) in
            if text <> "" then pending := text :: !pending
        | None ->
            let text = String.trim rest in
            if text <> "" then pending := text :: !pending;
            in_block_comment := true)
      else
        match doc_comment_of_line line with
        | Some text -> pending := text :: !pending
        | None ->
            if String.starts_with ~prefix:"#[" trimmed then ()
            else if trimmed = "" then pending := []
            else (
              (match doc_item_name_of_line line with
              | Some name when !pending <> [] ->
                  result := (name, List.rev !pending) :: !result
              | _ -> ());
              pending := []))
    lines;
  List.rev !result
