module Driver = Pia.Driver
module Diagnostic = Pia.Diagnostic

open Cli_common

module Json = Pia.Json

type json = Json.t

exception Json_error = Json.Parse_error

let obj_get = Json.get
let as_string = Json.as_string
let as_int = Json.as_int

(* Minimal LSP server: initialize/shutdown/exit lifecycle plus full-sync
   document tracking with publishDiagnostics driven by the Pia checker.
   The JSON parser/renderer here is hand-written: the project has zero
   external dependencies and no JSON parser anywhere else. *)

exception Exit_server of int


let ident_at_offset line offset =
  let length = String.length line in
  let is_ident_char c =
    (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || (c >= '0' && c <= '9') || c = '_'
  in
  if offset < 0 || offset >= length || not (is_ident_char line.[offset]) then ""
  else
    let rec expand_left index =
      if index > 0 && is_ident_char line.[index - 1] then expand_left (index - 1) else index
    in
    let rec expand_right index =
      if index < length && is_ident_char line.[index] then expand_right (index + 1) else index
    in
    let start = expand_left offset in
    String.sub line start (expand_right offset - start)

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
                  (String.sub line (String.length "Content-Length:")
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
      | Some length -> (
          try Some (really_input_string stdin length)
          with End_of_file -> None))

let percent_decode value =
  let length = String.length value in
  let rec loop index acc =
    if index >= length then Buffer.contents acc
    else if
      value.[index] = '%' && index + 2 < length
      && int_of_string_opt
           ("0x" ^ String.sub value (index + 1) 2)
           <> None
    then (
      Buffer.add_char acc
        (Char.chr
           (Option.get (int_of_string_opt ("0x" ^ String.sub value (index + 1) 2))));
      loop (index + 3) acc)
    else (
      Buffer.add_char acc value.[index];
      loop (index + 1) acc)
  in
  loop 0 (Buffer.create length)

let uri_to_path uri =
  if String.starts_with ~prefix:"file://" uri then
    let rest = String.sub uri 7 (String.length uri - 7) in
    let path =
      if String.starts_with ~prefix:"/" rest then rest
      else
        match String.index_opt rest '/' with
        | Some slash -> String.sub rest slash (String.length rest - slash)
        | None -> rest
    in
    percent_decode path
  else uri

let diagnostic_json (diagnostic : Diagnostic.t) =
  let start_line, start_character, end_line, end_character =
    match diagnostic.span with
    | None -> (0, 0, 0, 0)
    | Some span ->
        let start_line = max 0 (span.start_pos.line - 1) in
        let start_character = max 0 (span.start_pos.column - 1) in
        let end_line = max 0 (span.end_pos.line - 1) in
        let end_character = max 0 (span.end_pos.column - 1) in
        let end_character =
          if end_line = start_line && end_character <= start_character then
            start_character + 1
          else end_character
        in
        (start_line, start_character, end_line, end_character)
  in
  let message =
    let extras = diagnostic.notes @ diagnostic.hints in
    match extras with
    | [] -> diagnostic.message
    | _ -> diagnostic.message ^ "\n" ^ String.concat "\n" extras
  in
  Json.Obj
    [
      ( "range",
        Json.Obj
          [
            ( "start",
              Json.Obj
                [
                  ("line", Json.Int start_line);
                  ("character", Json.Int start_character);
                ] );
            ( "end",
              Json.Obj
                [ ("line", Json.Int end_line); ("character", Json.Int end_character) ] );
          ] );
      ( "severity",
        Json.Int (match diagnostic.severity with Diagnostic.Error -> 1 | Warning -> 2)
      );
      ("code", Json.Str diagnostic.code);
      ("source", Json.Str "pia");
      ("message", Json.Str message);
    ]


let completion_kind_of_line line =
  let trimmed = String.trim line in
  if String.starts_with ~prefix:"def " trimmed then 3
  else if
    String.starts_with ~prefix:"record " trimmed
    || String.starts_with ~prefix:"enum " trimmed
    || String.starts_with ~prefix:"type " trimmed
    || String.starts_with ~prefix:"exception " trimmed
    || String.starts_with ~prefix:"opaque " trimmed
  then 7
  else 6

let completion_items_for_document text =
  let lines = String.split_on_char '\n' text in
  let declared =
    List.filter_map
      (fun line ->
        match doc_item_name_of_line line with
        | Some name ->
            Some
              (Json.Obj
                 [
                   ("label", Json.Str name);
                   ("kind", Json.Int (completion_kind_of_line line));
                   ("detail", Json.Str (String.trim line));
                 ])
        | None -> None)
      lines
  in
  let imported =
    List.filter_map
      (fun line ->
        let trimmed = String.trim line in
        if String.starts_with ~prefix:"from " trimmed then
          let from_module =
            match String.split_on_char ' ' trimmed with
            | _ :: module_name :: _ -> module_name
            | _ -> ""
          in
          let names_part =
            match String.split_on_char ' ' trimmed with
            | _ :: _ :: "import" :: rest -> String.concat " " rest
            | _ -> ""
          in
          if names_part = "" then None
          else
            Some
              (List.map
                 (fun raw ->
                   let name = String.trim raw in
                   let label =
                     match String.split_on_char ' ' name with
                     | [ _; "as"; alias ] -> alias
                     | _ -> name
                   in
                   Json.Obj
                     [
                       ("label", Json.Str label);
                       ("kind", Json.Int 3);
                       ("detail", Json.Str ("from " ^ from_module));
                     ])
                 (String.split_on_char ',' names_part))
        else None)
      lines
  in
  let keywords =
    [
      "def"; "return"; "let"; "mut"; "rec"; "if"; "elif"; "else"; "while";
      "for"; "in"; "match"; "case"; "raise"; "try"; "finally"; "errdefer";
      "fn"; "record"; "enum"; "exception"; "module"; "from"; "import"; "as";
      "and"; "or"; "not"; "with"; "assert"; "true"; "false"; "unit"; "type";
      "opaque"; "trait"; "impl"; "where";
    ]
  in
  let keyword_items =
    List.map
      (fun word ->
        Json.Obj [ ("label", Json.Str word); ("kind", Json.Int 14); ("detail", Json.Str "keyword") ])
      keywords
  in
  let builtin_items =
    List.map
      (fun word ->
        Json.Obj [ ("label", Json.Str word); ("kind", Json.Int 3); ("detail", Json.Str "builtin") ])
      [
        "len"; "clone"; "to_str"; "to_int"; "to_float"; "panic"; "assert";
        "declassify"; "Some"; "None"; "Ok"; "Err";
      ]
  in
  let all = declared @ List.concat imported @ keyword_items @ builtin_items in
  let seen = Hashtbl.create 64 in
  List.filter
    (fun item ->
      match obj_get "label" item with
      | Some (Json.Str label) when not (Hashtbl.mem seen label) ->
          Hashtbl.replace seen label ();
          true
      | _ -> false)
    all

let run_lsp () =
  let documents : (string, string) Hashtbl.t = Hashtbl.create 16 in
  let shutdown_received = ref false in
  let respond id result =
    send_json (Json.Obj [ ("jsonrpc", Json.Str "2.0"); ("id", id); ("result", result) ])
  in
  let respond_error id code message =
    send_json
      (Json.Obj
         [
           ("jsonrpc", Json.Str "2.0");
           ("id", id);
           ( "error",
             Json.Obj [ ("code", Json.Int code); ("message", Json.Str message) ] );
         ])
  in
  let notify method_name params =
    send_json
      (Json.Obj [ ("jsonrpc", Json.Str "2.0"); ("method", Json.Str method_name); ("params", params) ])
  in
  let publish uri text =
    let path = uri_to_path uri in
    let diagnostics =
      match
        Pia.check_source_with_warnings ~source_name:path ~contents:text
          ~options:Driver.default_options ()
      with
      | Ok warnings -> warnings
      | Error diagnostics -> diagnostics
    in
    notify "textDocument/publishDiagnostics"
      (Json.Obj
         [
           ("uri", Json.Str uri);
           ("diagnostics", Json.Arr (List.map diagnostic_json diagnostics));
         ])
  in
  let publish_empty uri =
    notify "textDocument/publishDiagnostics"
      (Json.Obj [ ("uri", Json.Str uri); ("diagnostics", Json.Arr []) ])
  in
  let text_document params =
    match obj_get "textDocument" params with
    | Some document -> document
    | None -> Json.Obj []
  in
  let document_uri params =
    Option.bind (obj_get "uri" (text_document params)) as_string
  in
  let handle message =
    let method_name =
      Option.bind (obj_get "method" message) as_string
    in
    let id = obj_get "id" message in
    let params =
      match obj_get "params" message with Some params -> params | None -> Json.Null
    in
    match method_name with
    | None -> ()
    | Some "initialize" -> (
        match id with
        | Some id ->
            respond id
              (Json.Obj
                 [
                   ( "capabilities",
                     Json.Obj
                       [
                         ("textDocumentSync", Json.Int 1);
                         ("hoverProvider", Json.Bool true);
                         ("completionProvider", Json.Bool true);
                       ] );
                   ( "serverInfo",
                     Json.Obj [ ("name", Json.Str "pia"); ("version", Json.Str Pia.version) ]
                   );
                 ])
        | None -> ())
    | Some "initialized" -> ()
    | Some "shutdown" ->
        shutdown_received := true;
        (match id with Some id -> respond id Json.Null | None -> ())
    | Some "exit" -> raise (Exit_server (if !shutdown_received then 0 else 1))
    | Some "textDocument/hover" -> (
        let position = match obj_get "position" params with Some p -> p | None -> Json.Null in
        let line_number =
          Option.value ~default:0 (Option.bind (obj_get "line" position) as_int)
        in
        let character =
          Option.value ~default:0 (Option.bind (obj_get "character" position) as_int)
        in
        let result =
          match document_uri params with
          | None -> Json.Null
          | Some uri -> (
              match Hashtbl.find_opt documents uri with
              | None -> Json.Null
              | Some text ->
                  let lines = String.split_on_char '\n' text in
                  (match List.nth_opt lines line_number with
                  | None -> Json.Null
                  | Some line ->
                      let name = ident_at_offset line character in
                      if name = "" then Json.Null
                      else
                        let declaration =
                          List.find_opt
                            (fun candidate ->
                              doc_item_name_of_line candidate = Some name)
                            lines
                        in
                        (match declaration with
                        | None -> Json.Null
                        | Some declaration_line ->
                            let signature = String.trim declaration_line in
                            let signature =
                              if String.ends_with ~suffix:":" signature then
                                String.sub signature 0 (String.length signature - 1)
                              else signature
                            in
                            let comment =
                              match List.assoc_opt name (doc_comments text) with
                              | Some found -> "\n\n" ^ String.concat "\n" found
                              | None -> ""
                            in
                            Json.Obj
                              [
                                ( "contents",
                                  Json.Obj
                                    [
                                      ("kind", Json.Str "markdown");
                                      ( "value",
                                        Json.Str
                                          ("```pia\n" ^ signature ^ "\n```"
                                         ^ comment) );
                                    ] );
                              ])))
        in
        match id with Some id -> respond id result | None -> ())
    | Some "textDocument/completion" -> (
        let result =
          match document_uri params with
          | Some uri -> (
              match Hashtbl.find_opt documents uri with
              | Some text -> Json.Arr (completion_items_for_document text)
              | None -> Json.Arr [])
          | None -> Json.Arr []
        in
        match id with Some id -> respond id result | None -> ())
    | Some "textDocument/didOpen" -> (
        match (document_uri params, Option.bind (obj_get "text" (text_document params)) as_string) with
        | Some uri, Some text ->
            Hashtbl.replace documents uri text;
            publish uri text
        | _ -> ())
    | Some "textDocument/didChange" -> (
        let change_text =
          match obj_get "contentChanges" params with
          | Some (Json.Arr changes) -> (
              match List.rev changes with
              | last :: _ -> Option.bind (obj_get "text" last) as_string
              | [] -> None)
          | _ -> None
        in
        (match (document_uri params, change_text) with
        | Some uri, Some text ->
            Hashtbl.replace documents uri text;
            publish uri text
        | _ -> ()))
    | Some "textDocument/didSave" -> (
        match document_uri params with
        | Some uri -> (
            match Hashtbl.find_opt documents uri with
            | Some text -> publish uri text
            | None -> ())
        | None -> ())
    | Some "textDocument/didClose" -> (
        match document_uri params with
        | Some uri ->
            Hashtbl.remove documents uri;
            publish_empty uri
        | None -> ())
    | Some name -> (
        match id with
        | Some id -> respond_error id (-32601) ("method not found: " ^ name)
        | None -> ())
  in
  let rec loop () =
    match read_message () with
    | None -> 0
    | Some body -> (
        (try
           let message = Json.parse body in
           handle message
         with
        | Json_error problem ->
            respond_error Json.Null (-32700) ("parse error: " ^ problem)
        | Exit_server _ as exit -> raise exit);
        loop ())
  in
  try loop ()
  with Exit_server code -> code
