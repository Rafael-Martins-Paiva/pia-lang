type pos = {
  offset : int;
  line : int;
  column : int;
}

type t = {
  file : string;
  start_pos : pos;
  end_pos : pos;
}

let pos offset line column = { offset; line; column }

let point ~file ~line ~column ~offset =
  let start_pos = pos offset line column in
  { file; start_pos; end_pos = start_pos }

let make ~file ~start_pos ~end_pos = { file; start_pos; end_pos }

let empty ~file =
  let start_pos = pos 0 1 1 in
  make ~file ~start_pos ~end_pos:start_pos

let pos_of_offset contents requested_offset =
  let length = String.length contents in
  let final_offset = max 0 (min requested_offset length) in
  let rec scan offset line column =
    if offset >= final_offset then pos offset line column
    else
      match contents.[offset] with
      | '\n' -> scan (offset + 1) (line + 1) 1
      | _ -> scan (offset + 1) line (column + 1)
  in
  scan 0 1 1

let of_offsets ~file ~contents ~start_offset ~end_offset =
  let start_pos = pos_of_offset contents start_offset in
  let end_pos = pos_of_offset contents end_offset in
  make ~file ~start_pos ~end_pos

let merge left right =
  let start_pos =
    if left.start_pos.offset <= right.start_pos.offset then left.start_pos
    else right.start_pos
  in
  let end_pos =
    if left.end_pos.offset >= right.end_pos.offset then left.end_pos
    else right.end_pos
  in
  let file = if String.equal left.file "" then right.file else left.file in
  make ~file ~start_pos ~end_pos

let format_location span =
  Printf.sprintf "%s:%d:%d" span.file span.start_pos.line span.start_pos.column
