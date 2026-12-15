type severity = Error | Warning

type t = {
  severity : severity;
  code : string;
  span : Span.t option;
  message : string;
  notes : string list;
  hints : string list;
}

let make ~severity ~code ~message ?span ?(notes = []) ?(hints = []) () =
  { severity; code; span; message; notes; hints }

let error ~code ~message ?span ?notes ?hints () =
  make ~severity:Error ~code ~message ?span ?notes ?hints ()

let warning ~code ~message ?span ?notes ?hints () =
  make ~severity:Warning ~code ~message ?span ?notes ?hints ()

let severity_name : severity -> string = function
  | Error -> "error"
  | Warning -> "warning"

let read_file path =
  try
    let channel = open_in_bin path in
    let contents =
      Fun.protect
        ~finally:(fun () -> close_in_noerr channel)
        (fun () -> really_input_string channel (in_channel_length channel))
    in
    Some contents
  with Sys_error _ -> None

let source_snippet span =
  if span.Span.file = "" then None
  else
    match read_file span.file with
    | None -> None
    | Some contents ->
        let lines = String.split_on_char '\n' contents in
        let line_number = span.start_pos.line in
        if line_number < 1 || line_number > List.length lines then None
        else
          let source_line = List.nth lines (line_number - 1) in
          let source_line =
            if String.ends_with ~suffix:"\r" source_line then
              String.sub source_line 0 (String.length source_line - 1)
            else source_line
          in
          let gutter_width = String.length (string_of_int line_number) in
          let blank_gutter = String.make gutter_width ' ' in
          let source_length = String.length source_line in
          let column = max 1 span.start_pos.column in
          let caret_padding =
            String.make (min (column - 1) source_length) ' '
          in
          let width =
            if span.end_pos.line = line_number then
              max 1 (span.end_pos.column - span.start_pos.column)
            else max 1 (source_length - column + 1)
          in
          let width = max 1 (min width (max 1 (source_length - column + 1))) in
          Some
            [
              Printf.sprintf "%s |" blank_gutter;
              Printf.sprintf "%d | %s" line_number source_line;
              Printf.sprintf "%s | %s%s" blank_gutter caret_padding
                (String.make width '^');
            ]

let render diagnostic =
  let location =
    match diagnostic.span with
    | None -> ""
    | Some span -> Span.format_location span ^ ": "
  in
  let heading =
    Printf.sprintf "%s%s[%s]: %s" location
      (severity_name diagnostic.severity)
      diagnostic.code diagnostic.message
  in
  let snippet =
    match diagnostic.span with
    | None -> []
    | Some span -> (
        match source_snippet span with Some lines -> lines | None -> [])
  in
  let notes = List.map (fun note -> "  note: " ^ note) diagnostic.notes in
  let hints = List.map (fun hint -> "  hint: " ^ hint) diagnostic.hints in
  String.concat "\n" (((heading :: snippet) @ notes) @ hints)

let render_all diagnostics = String.concat "\n\n" (List.map render diagnostics)

let json_string value =
  let output = Buffer.create (String.length value + 8) in
  Buffer.add_char output '"';
  String.iter
    (fun char ->
      match char with
      | '"' -> Buffer.add_string output "\\\""
      | '\\' -> Buffer.add_string output "\\\\"
      | '\n' -> Buffer.add_string output "\\n"
      | '\r' -> Buffer.add_string output "\\r"
      | '\t' -> Buffer.add_string output "\\t"
      | '\b' -> Buffer.add_string output "\\b"
      | '\012' -> Buffer.add_string output "\\f"
      | char when Char.code char < 0x20 ->
          Buffer.add_string output (Printf.sprintf "\\u%04x" (Char.code char))
      | char -> Buffer.add_char output char)
    value;
  Buffer.add_char output '"';
  Buffer.contents output

let json_list render items =
  "[" ^ String.concat "," (List.map render items) ^ "]"

let json_object fields =
  "{"
  ^ String.concat ","
      (List.map (fun (name, value) -> json_string name ^ ":" ^ value) fields)
  ^ "}"

let json_string_list = json_list json_string

let render_pos (position : Span.pos) =
  json_object
    [
      ("offset", string_of_int position.offset);
      ("line", string_of_int position.line);
      ("column", string_of_int position.column);
    ]

let render_span (span : Span.t) =
  json_object
    [
      ("file", json_string span.file);
      ("start_pos", render_pos span.start_pos);
      ("end_pos", render_pos span.end_pos);
    ]

let render_json diagnostics =
  let render diagnostic =
    json_object
      [
        ("severity", json_string (severity_name diagnostic.severity));
        ("code", json_string diagnostic.code);
        ( "span",
          match diagnostic.span with
          | None -> "null"
          | Some span -> render_span span );
        ("message", json_string diagnostic.message);
        ("notes", json_string_list diagnostic.notes);
        ("hints", json_string_list diagnostic.hints);
      ]
  in
  json_list render diagnostics
