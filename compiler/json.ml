(* Minimal JSON reader/renderer shared by the compiler (contract
   loading) and the `pia lsp` server in bin/. The project has zero
   external dependencies, so this hand-written parser is the only one. *)

type t =
  | Null
  | Bool of bool
  | Int of int
  | Float of float
  | Str of string
  | Arr of t list
  | Obj of (string * t) list

exception Parse_error of string

let json_escape into value =
  String.iter
    (fun c ->
      match c with
      | '"' -> Buffer.add_string into "\\\""
      | '\\' -> Buffer.add_string into "\\\\"
      | '\n' -> Buffer.add_string into "\\n"
      | '\r' -> Buffer.add_string into "\\r"
      | '\t' -> Buffer.add_string into "\\t"
      | c when Char.code c < 0x20 -> Printf.bprintf into "\\u%04x" (Char.code c)
      | c -> Buffer.add_char into c)
    value

let rec render_into into = function
  | Null -> Buffer.add_string into "null"
  | Bool true -> Buffer.add_string into "true"
  | Bool false -> Buffer.add_string into "false"
  | Int value -> Printf.bprintf into "%d" value
  | Float value -> Printf.bprintf into "%g" value
  | Str value ->
      Buffer.add_char into '"';
      json_escape into value;
      Buffer.add_char into '"'
  | Arr items ->
      Buffer.add_char into '[';
      List.iteri
        (fun index item ->
          if index > 0 then Buffer.add_char into ',';
          render_into into item)
        items;
      Buffer.add_char into ']'
  | Obj fields ->
      Buffer.add_char into '{';
      List.iteri
        (fun index (name, value) ->
          if index > 0 then Buffer.add_char into ',';
          render_into into (Str name);
          Buffer.add_char into ':';
          render_into into value)
        fields;
      Buffer.add_char into '}'

let render value =
  let into = Buffer.create 256 in
  render_into into value;
  Buffer.contents into

(* Canonical rendering (RFC 8785 subset for the value shapes this
   project emits): object keys sorted bytewise, no whitespace,
   minimal string escaping with the short control forms. Used as
   the signed payload for contract provenance so verification
   does not depend on field order or formatting choices of the
   generator. Numbers render as ints (contracts carry no floats
   as JSON numbers; %g fallback is deterministic on both sides
   because both canonicalize from parsed values). *)
let canonical_escape into value =
  String.iter
    (fun c ->
      match c with
      | '"' -> Buffer.add_string into "\\\""
      | '\\' -> Buffer.add_string into "\\\\"
      | '\n' -> Buffer.add_string into "\\n"
      | '\r' -> Buffer.add_string into "\\r"
      | '\t' -> Buffer.add_string into "\\t"
      | '\008' -> Buffer.add_string into "\\b"
      | '\012' -> Buffer.add_string into "\\f"
      | c when Char.code c < 0x20 -> Printf.bprintf into "\\u%04x" (Char.code c)
      | c -> Buffer.add_char into c)
    value

let rec canonical_into into = function
  | Null -> Buffer.add_string into "null"
  | Bool true -> Buffer.add_string into "true"
  | Bool false -> Buffer.add_string into "false"
  | Int value -> Printf.bprintf into "%d" value
  | Float value -> Printf.bprintf into "%g" value
  | Str value ->
      Buffer.add_char into '"';
      canonical_escape into value;
      Buffer.add_char into '"'
  | Arr items ->
      Buffer.add_char into '[';
      List.iteri
        (fun index item ->
          if index > 0 then Buffer.add_char into ',';
          canonical_into into item)
        items;
      Buffer.add_char into ']'
  | Obj fields ->
      let sorted =
        List.sort (fun (left, _) (right, _) -> String.compare left right) fields
      in
      Buffer.add_char into '{';
      List.iteri
        (fun index (name, value) ->
          if index > 0 then Buffer.add_char into ',';
          Buffer.add_char into '"';
          canonical_escape into name;
          Buffer.add_string into "\":";
          canonical_into into value)
        sorted;
      Buffer.add_char into '}'

let canonical_render value =
  let into = Buffer.create 256 in
  canonical_into into value;
  Buffer.contents into

let parse source =
  let length = String.length source in
  let position = ref 0 in
  let peek () = if !position >= length then None else Some source.[!position] in
  let rec skip_ws () =
    match peek () with
    | Some (' ' | '\t' | '\n' | '\r') ->
        incr position;
        skip_ws ()
    | _ -> ()
  in
  let expect c =
    skip_ws ();
    match peek () with
    | Some actual when actual = c -> incr position
    | _ -> raise (Parse_error (Printf.sprintf "expected `%c`" c))
  in
  let read_hex4 () =
    if !position + 4 > length then
      raise (Parse_error "truncated unicode escape");
    let digits = String.sub source !position 4 in
    position := !position + 4;
    match int_of_string_opt ("0x" ^ digits) with
    | Some value -> value
    | None -> raise (Parse_error "invalid unicode escape")
  in
  let add_utf8 into codepoint =
    if codepoint < 0x80 then Buffer.add_char into (Char.chr codepoint)
    else if codepoint < 0x800 then (
      Buffer.add_char into (Char.chr (0xC0 lor (codepoint lsr 6)));
      Buffer.add_char into (Char.chr (0x80 lor (codepoint land 0x3F))))
    else if codepoint < 0x10000 then (
      Buffer.add_char into (Char.chr (0xE0 lor (codepoint lsr 12)));
      Buffer.add_char into (Char.chr (0x80 lor ((codepoint lsr 6) land 0x3F)));
      Buffer.add_char into (Char.chr (0x80 lor (codepoint land 0x3F))))
    else (
      Buffer.add_char into (Char.chr (0xF0 lor (codepoint lsr 18)));
      Buffer.add_char into (Char.chr (0x80 lor ((codepoint lsr 12) land 0x3F)));
      Buffer.add_char into (Char.chr (0x80 lor ((codepoint lsr 6) land 0x3F)));
      Buffer.add_char into (Char.chr (0x80 lor (codepoint land 0x3F))))
  in
  let parse_string () =
    expect '"';
    let into = Buffer.create 64 in
    let rec loop () =
      match peek () with
      | None -> raise (Parse_error "unterminated string")
      | Some '"' ->
          incr position;
          Buffer.contents into
      | Some '\\' ->
          incr position;
          (match peek () with
          | None -> raise (Parse_error "unterminated escape")
          | Some esc -> (
              incr position;
              match esc with
              | '"' -> Buffer.add_char into '"'
              | '\\' -> Buffer.add_char into '\\'
              | '/' -> Buffer.add_char into '/'
              | 'b' -> Buffer.add_char into '\b'
              | 'f' -> Buffer.add_char into '\012'
              | 'n' -> Buffer.add_char into '\n'
              | 'r' -> Buffer.add_char into '\r'
              | 't' -> Buffer.add_char into '\t'
              | 'u' ->
                  let first = read_hex4 () in
                  let codepoint =
                    if
                      first >= 0xD800 && first <= 0xDBFF
                      && !position + 1 < length
                      && source.[!position] = '\\'
                      && source.[!position + 1] = 'u'
                    then (
                      position := !position + 2;
                      let second = read_hex4 () in
                      if second >= 0xDC00 && second <= 0xDFFF then
                        0x10000 + ((first - 0xD800) lsl 10) + (second - 0xDC00)
                      else 0xFFFD)
                    else if first >= 0xD800 && first <= 0xDFFF then 0xFFFD
                    else first
                  in
                  add_utf8 into codepoint
              | _ -> raise (Parse_error "invalid escape")));
          loop ()
      | Some c ->
          Buffer.add_char into c;
          incr position;
          loop ()
    in
    loop ()
  in
  let parse_number () =
    let start = !position in
    let is_digit = function '0' .. '9' -> true | _ -> false in
    let rec scan () =
      match peek () with
      | Some c
        when is_digit c || c = '-' || c = '+' || c = '.' || c = 'e' || c = 'E'
        ->
          incr position;
          scan ()
      | _ -> ()
    in
    scan ();
    let text = String.sub source start (!position - start) in
    match int_of_string_opt text with
    | Some value -> Int value
    | None -> (
        match float_of_string_opt text with
        | Some value -> Float value
        | None -> raise (Parse_error "invalid number"))
  in
  let parse_literal word value =
    let word_length = String.length word in
    if
      !position + word_length > length
      || String.sub source !position word_length <> word
    then raise (Parse_error "invalid literal");
    position := !position + word_length;
    value
  in
  (* Depth-bounded: contracts/lockfiles are untrusted input, and an
     unbounded `[[[[…` would overflow the OCaml stack (a crash, not a
     Parse_error) in servers embedding this parser (LSP, loader). *)
  let max_depth = 512 in
  let rec parse_value depth =
    if depth > max_depth then raise (Parse_error "maximum nesting depth exceeded");
    skip_ws ();
    match peek () with
    | None -> raise (Parse_error "unexpected end of input")
    | Some '{' -> (
        incr position;
        skip_ws ();
        match peek () with
        | Some '}' ->
            incr position;
            Obj []
        | _ ->
            let rec fields acc =
              let name = parse_string () in
              expect ':';
              let value = parse_value (depth + 1) in
              skip_ws ();
              match peek () with
              | Some ',' ->
                  incr position;
                  fields ((name, value) :: acc)
              | Some '}' ->
                  incr position;
                  Obj (List.rev ((name, value) :: acc))
              | _ -> raise (Parse_error "expected `,` or `}` in object")
            in
            fields [])
    | Some '[' -> (
        incr position;
        skip_ws ();
        match peek () with
        | Some ']' ->
            incr position;
            Arr []
        | _ ->
            let rec items acc =
              let value = parse_value (depth + 1) in
              skip_ws ();
              match peek () with
              | Some ',' ->
                  incr position;
                  items (value :: acc)
              | Some ']' ->
                  incr position;
                  Arr (List.rev (value :: acc))
              | _ -> raise (Parse_error "expected `,` or `]` in array")
            in
            items [])
    | Some '"' -> Str (parse_string ())
    | Some 't' -> parse_literal "true" (Bool true)
    | Some 'f' -> parse_literal "false" (Bool false)
    | Some 'n' -> parse_literal "null" Null
    | Some ('-' | '0' .. '9') -> parse_number ()
    | Some c -> raise (Parse_error (Printf.sprintf "unexpected `%c`" c))
  in
  let value = parse_value 0 in
  skip_ws ();
  if !position <> length then raise (Parse_error "trailing characters");
  value

let get name = function Obj fields -> List.assoc_opt name fields | _ -> None
let as_string = function Str value -> Some value | _ -> None

let as_int = function
  | Int value -> Some value
  | Float value -> Some (int_of_float value)
  | _ -> None
