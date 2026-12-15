let mangle name =
  let output = Buffer.create (String.length name + 8) in
  String.iter
    (fun char ->
      match char with
      | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '_' ->
          Buffer.add_char output char
      | _ -> Buffer.add_char output '_')
    name;
  let rendered = Buffer.contents output in
  if rendered = "" then "_"
  else if rendered.[0] >= '0' && rendered.[0] <= '9' then "_" ^ rendered
  else rendered

let func_name name = "pia_fn_" ^ mangle name
let function_pointer_name name = "pia_fnptr_" ^ mangle name
let value_name name = "pia_value_" ^ mangle name
let constructor_name name = "pia_ctor_" ^ mangle name
let local_name name = "pia_var_" ^ mangle name
let local_value name = "(*" ^ local_name name ^ ")"

let constructor_short name =
  match String.rindex_opt name ':' with
  | None -> name
  | Some index -> String.sub name (index + 1) (String.length name - index - 1)

let constructor_key current_module name =
  if String.contains name ':' then
    String.concat "::" (String.split_on_char '.' name)
  else if String.contains name '.' then
    String.concat "::" (String.split_on_char '.' name)
  else if name = "Some" || name = "None" || name = "Ok" || name = "Err" then
    name
  else current_module ^ "::" ^ name

let c_string value =
  let output = Buffer.create (String.length value + 8) in
  Buffer.add_char output '"';
  String.iter
    (fun char ->
      let code = Char.code char in
      if char = '"' then Buffer.add_string output "\\\""
      else if char = '\\' then Buffer.add_string output "\\\\"
      else if char = '\n' then Buffer.add_string output "\\n"
      else if char = '\r' then Buffer.add_string output "\\r"
      else if char = '\t' then Buffer.add_string output "\\t"
      else if code < 0x20 || code >= 0x7f then
        Buffer.add_string output (Printf.sprintf "\\%03o" code)
      else Buffer.add_char output char)
    value;
  Buffer.add_char output '"';
  Buffer.contents output

let c_bytes value =
  let output = Buffer.create (String.length value + 8) in
  Buffer.add_char output '"';
  String.iter
    (fun char ->
      Buffer.add_string output (Printf.sprintf "\\%03o" (Char.code char)))
    value;
  Buffer.add_char output '"';
  Buffer.contents output

let clean_number raw = String.concat "" (String.split_on_char '_' raw)
