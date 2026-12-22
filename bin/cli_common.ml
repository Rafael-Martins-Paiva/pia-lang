module Diagnostic = Pia.Diagnostic

let usage =
  String.concat "\n"
    [
      "Usage:";
      "  pia check [--release] [--strict] [--unseal=module|*] \
       [--no-expose-all] [--json] [--trust-root <file>] \
       [--trust-revoke <file>] <file.pia>";
      "  pia contract [--release] [--strict] [--unseal=module|*] \
       [--sign-key <keyfile>] <file.pia>";
      "  pia build [--release] [--strict] [--unseal=module|*] [--object] \
       [--no-cache] [--cache-dir <dir>] [--c-file <file.c>]... \
       [--trust-root <file>] \
       [--trust-revoke <file>] <file.pia>";
      "  pia run [--release] [--strict] [--unseal=module|*] [--no-cache] \
       [--cache-dir <dir>] [--c-file <file.c>]... [--trust-root <file>] \
       [--trust-revoke <file>] \
       <file.pia> [-- <program-args>...]";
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
      "  pia watch [file.pia] [check|build|run|test] [--once]";
      "  pia pion <lock|install|verify|init> [directory]";
      "  pia pion add <name> <path|git:url[@rev]|registry:req[@dir]> [directory]";
       "  pia pion sign <keyfile> [directory]";
      "  pia pion remove <name> [directory]";
      "  pia pion update [name] [directory]";
      "  pia version";
      "  pia help";
    ]

let usage_diagnostic message =
  Diagnostic.error ~code:"E_USAGE" ~message ~hints:[ usage ] ()

let io_diagnostic path message =
  Diagnostic.error ~code:"E_IO" ~message
    ~hints:[ "check that `" ^ path ^ "` exists and is readable" ]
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
    let is_ident_char c =
      (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || (c >= '0' && c <= '9')
      || c = '_'
    in
    let rec scan index =
      if index < length && is_ident_char trimmed.[index] then scan (index + 1)
      else index
    in
    let stop = scan start in
    if stop > start then Some (String.sub trimmed start (stop - start)) else None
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

