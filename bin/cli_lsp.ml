module Driver = Pia.Driver
module Diagnostic = Pia.Diagnostic

open Cli_common

module Json = Pia.Json
module Span = Pia__Span
module Ast = Pia__Ast
module Parser = Pia__Parser
module Loader = Pia__Loader
module Check_types = Pia__Check_types
module Check_registry = Pia__Check_registry
module Checker = Pia__Checker

type json = Json.t

exception Json_error = Json.Parse_error

let obj_get = Json.get
let as_string = Json.as_string
let as_int = Json.as_int

(* Language server over stdio with incremental document sync.
   Completion, hover, definition and signature help resolve through
   a symbol index built from the checker registry when the document
   checks, so imported names carry their checked cross-module
   signatures and exposure is honoured. When the document is
   mid-edit and does not check, the same index falls back to a
   syntactic walk of the current file and its imported modules
   (#[expose] taken from the parsed attributes), so tooling keeps
   working on incomplete code. *)

exception Exit_server of int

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

let path_to_uri path =
  let buffer = Buffer.create (String.length path + 8) in
  Buffer.add_string buffer "file://";
  String.iter
    (fun c ->
      let code = Char.code c in
      if
        (c >= 'a' && c <= 'z')
        || (c >= 'A' && c <= 'Z')
        || (c >= '0' && c <= '9')
        || c = '/' || c = '-' || c = '.' || c = '_' || c = '~' || c = ':'
      then Buffer.add_char buffer c
      else Printf.bprintf buffer "%%%02X" code)
    path;
  Buffer.contents buffer

let read_file_opt path =
  try
    let channel = open_in_bin path in
    let contents =
      Fun.protect
        ~finally:(fun () -> close_in_noerr channel)
        (fun () -> really_input_string channel (in_channel_length channel))
    in
    Some contents
  with Sys_error _ -> None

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

(* ----- UTF-16 position <-> byte offset conversion -------------------- *)

let utf8_at text index =
  let length = String.length text in
  if index >= length then (0, 0)
  else
    let b0 = Char.code text.[index] in
    let cont i =
      i < length && Char.code text.[i] land 0xC0 = 0x80
    in
    if b0 < 0x80 then (b0, 1)
    else if b0 land 0xE0 = 0xC0 && cont (index + 1) then
      (((b0 land 0x1F) lsl 6) lor (Char.code text.[index + 1] land 0x3F), 2)
    else if b0 land 0xF0 = 0xE0 && cont (index + 1) && cont (index + 2) then
      ( ((b0 land 0x0F) lsl 12)
        lor ((Char.code text.[index + 1] land 0x3F) lsl 6)
        lor (Char.code text.[index + 2] land 0x3F),
        3 )
    else if
      b0 land 0xF8 = 0xF0 && cont (index + 1) && cont (index + 2) && cont (index + 3)
    then
      ( ((b0 land 0x07) lsl 18)
        lor ((Char.code text.[index + 1] land 0x3F) lsl 12)
        lor ((Char.code text.[index + 2] land 0x3F) lsl 6)
        lor (Char.code text.[index + 3] land 0x3F),
        4 )
    else (b0, 1)

let utf16_units codepoint = if codepoint > 0xFFFF then 2 else 1

let line_starts text =
  let length = String.length text in
  let rec loop index acc =
    if index >= length then List.rev acc
    else if text.[index] = '\n' then loop (index + 1) ((index + 1) :: acc)
    else loop (index + 1) acc
  in
  0 :: loop 0 []

let offset_at_position text ~line ~character =
  let starts = Array.of_list (line_starts text) in
  let start =
    if line < 0 then 0
    else if line >= Array.length starts then String.length text
    else starts.(line)
  in
  let rec walk index units =
    if units >= character || index >= String.length text then index
    else if text.[index] = '\n' then index
    else
      let codepoint, size = utf8_at text index in
      if size = 0 then index
      else walk (index + size) (units + utf16_units codepoint)
  in
  walk start 0

let position_at_offset text offset =
  let offset = max 0 (min offset (String.length text)) in
  let starts = line_starts text in
  let rec find line = function
    | [] -> line
    | next :: _ when next > offset -> line
    | _next :: rest -> find (line + 1) rest
  in
  let line = find 0 starts in
  let line_start = List.nth starts line in
  let rec units index total =
    if index >= offset then total
    else
      let codepoint, size = utf8_at text index in
      if size = 0 then total else units (index + size) (total + utf16_units codepoint)
  in
  (line, units line_start 0)

let apply_change text change =
  let replacement =
    Option.value ~default:"" (Option.bind (obj_get "text" change) as_string)
  in
  match obj_get "range" change with
  | None -> replacement
  | Some range ->
      let position name =
        match obj_get name range with
        | Some pos ->
            ( Option.value ~default:0 (Option.bind (obj_get "line" pos) as_int),
              Option.value ~default:0
                (Option.bind (obj_get "character" pos) as_int) )
        | None -> (0, 0)
      in
      let start_line, start_character = position "start" in
      let end_line, end_character = position "end" in
      let start = offset_at_position text ~line:start_line ~character:start_character in
      let finish = offset_at_position text ~line:end_line ~character:end_character in
      let start, finish = if start <= finish then (start, finish) else (finish, start) in
      String.sub text 0 start
      ^ replacement
      ^ String.sub text finish (String.length text - finish)

(* ----- symbol index --------------------------------------------------- *)

type symbol = {
  s_name : string;
  s_qualified : string;
  s_module : string;
  s_category : string;
  s_kind : int;
  s_signature : string;
  s_params : (string * string) list;
  s_fields : (string * string) list;
  s_exposed : bool;
  s_span : Span.t option;
  s_origin : string;
  s_ctor_of : string option;
}

type import_info = {
  imp_target : string;
  imp_name : string;
  imp_alias : string;
}

type index = {
  idx_root_key : string;
  idx_root_path : string;
  idx_symbols : symbol list;
  idx_methods : (string * symbol) list;
  idx_imports : import_info list;
  idx_submodules : string list list;
}

let module_key_of dotted =
  String.concat "::" (String.split_on_char '.' dotted)

let rindex_double_colon text =
  let length = String.length text in
  let rec loop index best =
    if index + 1 >= length then best
    else if text.[index] = ':' && text.[index + 1] = ':' then
      loop (index + 1) (Some index)
    else loop (index + 1) best
  in
  loop 0 None

let short_of_qualified qualified =
  match String.rindex_opt qualified ':' with
  | Some index ->
      let rest = String.sub qualified (index + 1) (String.length qualified - index - 1) in
      let rest =
        if String.starts_with ~prefix:":" rest then
          String.sub rest 1 (String.length rest - 1)
        else rest
      in
      rest
  | None -> qualified

let split_on_double_colon text =
  let rec loop index start acc =
    if index + 1 >= String.length text then
      List.rev (String.sub text start (index - start + 1) :: acc)
    else if text.[index] = ':' && text.[index + 1] = ':' then
      loop (index + 2) (index + 2) (String.sub text start (index - start) :: acc)
    else loop (index + 1) start acc
  in
  if text = "" then []
  else loop 0 0 []

let display_module module_key =
  String.concat "." (split_on_double_colon module_key)

let render_type = Check_types.render_type
let checked_type_name = Check_types.checked_type_name

let type_params_suffix params =
  if params = [] then "" else "[" ^ String.concat ", " params ^ "]"

let parse_ast_opt path text =
  try Some (Parser.parse_source ~file:path text) with _ -> None

let resolve_dep_path current_path target_dotted =
  let directory = Filename.dirname current_path in
  let relative =
    String.concat Filename.dir_sep (String.split_on_char '.' target_dotted)
  in
  let nested = Filename.concat directory (relative ^ ".pia") in
  if Sys.file_exists nested then Some nested
  else
    let first = String.split_on_char '.' target_dotted |> List.hd in
    let flat = Filename.concat directory (first ^ ".pia") in
    if Sys.file_exists flat then Some flat
    else Loader.find_stdlib_module relative

let exposure_of attributes name =
  let exposed_all, exposed_names = Checker.expose_spec attributes in
  (exposed_all || List.mem name exposed_names, exposed_all, exposed_names)

let demote_all_exposed _ = (true, true, [])

let func_signature name type_params params return_type =
  "def " ^ name ^ type_params_suffix type_params ^ "("
  ^ String.concat ", "
      (List.map
         (fun (pname, ptype, has_default) ->
           pname ^ ": " ^ ptype ^ (if has_default then " =?" else ""))
         params)
  ^ ") -> " ^ return_type

let syntactic_func_params (decl : Ast.function_decl) =
  List.map
    (fun (param : Ast.parameter) ->
      (param.name, render_type param.type_expr, param.default <> None))
    decl.params

let rec symbols_of_items ~origin ~module_key ~exposed_all ~exposed_names items =
  let exposed name = exposed_all || List.mem name exposed_names in
  List.concat_map
    (fun item ->
      match item with
      | Ast.Function decl ->
          let params = syntactic_func_params decl in
          let return_type =
            match decl.return_type with
            | Some type_expr -> render_type type_expr
            | None -> "unit"
          in
          [
            {
              s_name = decl.name;
              s_qualified = module_key ^ "::" ^ decl.name;
              s_module = module_key;
              s_category = "function";
              s_kind = 3;
              s_signature =
                func_signature decl.name decl.type_params params return_type;
              s_params = List.map (fun (n, t, _) -> (n, t)) params;
              s_fields = [];
              s_exposed = exposed decl.name;
              s_span = decl.span;
              s_origin = origin;
              s_ctor_of = None;
            };
          ]
      | Ast.Record decl ->
          let fields =
            List.map
              (fun (field : Ast.field) -> (field.name, render_type field.type_expr))
              decl.fields
          in
          let type_qualified = module_key ^ "::" ^ decl.name in
          [
            {
              s_name = decl.name;
              s_qualified = type_qualified;
              s_module = module_key;
              s_category = "type";
              s_kind = 7;
              s_signature =
                "record " ^ decl.name ^ type_params_suffix decl.type_params
                ^ (if fields = [] then ""
                   else
                     ": "
                     ^ String.concat ", "
                         (List.map (fun (n, t) -> n ^ ": " ^ t) fields));
              s_params = fields;
              s_fields = fields;
              s_exposed = exposed decl.name;
              s_span = decl.span;
              s_origin = origin;
              s_ctor_of = None;
            };
          ]
      | Ast.Opaque decl ->
          [
            {
              s_name = decl.name;
              s_qualified = module_key ^ "::" ^ decl.name;
              s_module = module_key;
              s_category = "type";
              s_kind = 7;
              s_signature =
                "opaque " ^ decl.name ^ type_params_suffix decl.type_params;
              s_params = [];
              s_fields = [];
              s_exposed = exposed decl.name;
              s_span = decl.span;
              s_origin = origin;
              s_ctor_of = None;
            };
          ]
      | Ast.Enum decl ->
          let type_qualified = module_key ^ "::" ^ decl.name in
          let cases =
            List.map
              (fun (case : Ast.enum_case) ->
                ( case.name,
                  List.map render_type case.payload,
                  case.payload_names ))
              decl.cases
          in
          [
            {
              s_name = decl.name;
              s_qualified = type_qualified;
              s_module = module_key;
              s_category = "type";
              s_kind = 7;
              s_signature =
                "enum " ^ decl.name ^ type_params_suffix decl.type_params
                ^ ": "
                ^ String.concat " | "
                    (List.map (fun (n, tys, _) ->
                         n ^ "(" ^ String.concat ", " tys ^ ")") cases);
              s_params = [];
              s_fields = [];
              s_exposed = exposed decl.name;
              s_span = decl.span;
              s_origin = origin;
              s_ctor_of = None;
            };
          ]
          @ List.concat_map
              (fun (case_name, payload_types, payload_names) ->
                let names =
                  if List.length payload_names = List.length payload_types
                     && payload_names <> []
                  then payload_names
                  else
                    List.mapi (fun i _ -> "arg" ^ string_of_int i) payload_types
                in
                [
                  {
                    s_name = case_name;
                    s_qualified = type_qualified ^ "::" ^ case_name;
                    s_module = module_key;
                    s_category = "constructor";
                    s_kind = 9;
                    s_signature =
                      case_name ^ "(" ^ String.concat ", " payload_types ^ ")";
                    s_params = List.combine names payload_types;
                    s_fields = [];
                    s_exposed = exposed decl.name;
                    s_span = decl.span;
                    s_origin = origin;
                    s_ctor_of = Some type_qualified;
                  };
                ])
              cases
      | Ast.Value decl ->
          let signature =
            match decl.type_expr with
            | Some type_expr -> "let " ^ decl.name ^ ": " ^ render_type type_expr
            | None -> "let " ^ decl.name
          in
          [
            {
              s_name = decl.name;
              s_qualified = module_key ^ "::" ^ decl.name;
              s_module = module_key;
              s_category = "value";
              s_kind = 6;
              s_signature = signature;
              s_params = [];
              s_fields = [];
              s_exposed = exposed decl.name;
              s_span = decl.span;
              s_origin = origin;
              s_ctor_of = None;
            };
          ]
      | Ast.Exception decl ->
          [
            {
              s_name = decl.name;
              s_qualified = module_key ^ "::" ^ decl.name;
              s_module = module_key;
              s_category = "type";
              s_kind = 7;
              s_signature =
                "exception " ^ decl.name ^ type_params_suffix decl.type_params
                ^ "("
                ^ String.concat ", " (List.map render_type decl.payload)
                ^ ")";
              s_params =
                (if List.length decl.payload_names = List.length decl.payload
                    && decl.payload_names <> []
                 then List.combine decl.payload_names (List.map render_type decl.payload)
                 else
                   List.mapi
                     (fun i t -> ("arg" ^ string_of_int i, render_type t))
                     decl.payload);
              s_fields = [];
              s_exposed = exposed decl.name;
              s_span = decl.span;
              s_origin = origin;
              s_ctor_of = None;
            };
          ]
      | Ast.TypeAlias decl ->
          [
            {
              s_name = decl.name;
              s_qualified = module_key ^ "::" ^ decl.name;
              s_module = module_key;
              s_category = "type";
              s_kind = 7;
              s_signature =
                "type " ^ decl.name ^ type_params_suffix decl.type_params
                ^ " = " ^ render_type decl.target;
              s_params = [];
              s_fields = [];
              s_exposed = exposed decl.name;
              s_span = decl.span;
              s_origin = origin;
              s_ctor_of = None;
            };
          ]
      | Ast.Trait decl ->
          [
            {
              s_name = decl.name;
              s_qualified = module_key ^ "::" ^ decl.name;
              s_module = module_key;
              s_category = "trait";
              s_kind = 8;
              s_signature =
                "trait " ^ decl.name ^ type_params_suffix decl.type_params;
              s_params = [];
              s_fields = [];
              s_exposed = exposed decl.name;
              s_span = decl.span;
              s_origin = origin;
              s_ctor_of = None;
            };
          ]
          @ List.concat_map
              (fun (method_ : Ast.trait_method_decl) ->
                let params =
                  List.map
                    (fun (param : Ast.parameter) ->
                      (param.name, render_type param.type_expr, param.default <> None))
                    method_.params
                in
                let return_type =
                  match method_.return_type with
                  | Some type_expr -> render_type type_expr
                  | None -> "unit"
                in
                [
                  {
                    s_name = method_.name;
                    s_qualified =
                      module_key ^ "::" ^ decl.name ^ "::" ^ method_.name;
                    s_module = module_key;
                    s_category = "method";
                    s_kind = 2;
                    s_signature =
                      func_signature method_.name [] params return_type;
                    s_params = List.map (fun (n, t, _) -> (n, t)) params;
                    s_fields = [];
                    s_exposed = exposed decl.name;
                    s_span = method_.span;
                    s_origin = origin;
                    s_ctor_of = Some (module_key ^ "::" ^ decl.name);
                  };
                ])
              decl.methods
      | Ast.TraitImpl _ -> []
      | Ast.Import _ -> []
      | Ast.Submodule sub -> (
          match sub.name with
          | None -> []
          | Some name ->
              let sub_key = module_key ^ "::" ^ module_key_of name in
              let _exposed, sub_all, sub_names = exposure_of sub.attributes name in
              let module_symbol =
                {
                  s_name = name;
                  s_qualified = sub_key;
                  s_module = module_key;
                  s_category = "module";
                  s_kind = 9;
                  s_signature = "module " ^ name;
                  s_params = [];
                  s_fields = [];
                  s_exposed = exposed name;
                  s_span = sub.span;
                  s_origin = origin;
                  s_ctor_of = None;
                }
              in
              module_symbol
              :: symbols_of_items ~origin ~module_key:sub_key ~exposed_all:sub_all
                   ~exposed_names:sub_names sub.items))
    items

let syntactic_methods_of_items ~origin:_ ~module_key items =
  List.concat_map
    (fun item ->
      match item with
      | Ast.TraitImpl impl ->
          let target = render_type impl.target in
          let target_short = short_of_qualified target in
          List.map
            (fun (method_ : Ast.function_decl) ->
              let params = syntactic_func_params method_ in
              let return_type =
                match method_.return_type with
                | Some type_expr -> render_type type_expr
                | None -> "unit"
              in
              ( target_short,
                {
                  s_name = method_.name;
                  s_qualified = module_key ^ "::" ^ method_.name;
                  s_module = module_key;
                  s_category = "method";
                  s_kind = 2;
                  s_signature =
                    func_signature method_.name method_.type_params params return_type;
                  s_params = List.map (fun (n, t, _) -> (n, t)) params;
                  s_fields = [];
                  s_exposed = true;
                  s_span = method_.span;
                  s_origin = "";
                  s_ctor_of = None;
                } ))
            impl.methods
      | _ -> [])
    items

let rec submodule_paths_of_items prefix items =
  List.concat_map
    (fun item ->
      match item with
      | Ast.Submodule sub -> (
          match sub.name with
          | None -> []
          | Some name ->
              let path = prefix @ [ name ] in
              path :: submodule_paths_of_items path sub.items)
      | _ -> [])
    items

let imports_of_ast (module_ : Ast.module_) =
  List.filter_map
    (fun item ->
      match item with
      | Ast.Import decl ->
          Some
            {
              imp_target = module_key_of decl.module_name;
              imp_name = decl.name;
              imp_alias = Option.value ~default:decl.name decl.alias;
            }
      | _ -> None)
    module_.items

let imports_of_text text =
  let lines = String.split_on_char '\n' text in
  List.concat_map
    (fun line ->
      let trimmed = String.trim line in
      if String.starts_with ~prefix:"from " trimmed then
        match String.split_on_char ' ' trimmed with
        | _ :: module_name :: "import" :: rest ->
            let names_part = String.concat " " rest in
            List.filter_map
              (fun raw ->
                let name = String.trim raw in
                if name = "" then None
                else
                  match String.split_on_char ' ' name with
                  | [ imported; "as"; alias ] ->
                      Some
                        {
                          imp_target = module_key_of module_name;
                          imp_name = imported;
                          imp_alias = alias;
                        }
                  | _ ->
                      Some
                        {
                          imp_target = module_key_of module_name;
                          imp_name = name;
                          imp_alias = name;
                        })
              (String.split_on_char ',' names_part)
        | _ -> []
      else [])
    lines

let checker_symbols (checked : Checker.result) root_path =
  let registry = checked.registry in
  let module_path module_name =
    match
      List.find_opt
        (fun (m : Checker.checked_module) -> m.checked_module_name = module_name)
        checked.modules
    with
    | Some m -> m.checked_module_path
    | None -> root_path
  in
  let module_exposed module_name name =
    match
      List.find_opt
        (fun (m : Checker.checked_module) -> m.checked_module_name = module_name)
        checked.modules
    with
    | Some m ->
        m.checked_exposed_all || List.mem name m.checked_exposed_names
    | None -> false
  in
  let functions =
    Hashtbl.fold
      (fun qualified (info : Check_registry.function_info) accumulated ->
        let params =
          List.map
            (fun (param : Check_registry.param_info) ->
              ( param.param_name,
                checked_type_name param.param_type,
                param.param_default <> None ))
            info.func_params
        in
        let type_params =
          List.filter (fun p -> not (String.starts_with ~prefix:"'" p)) info.func_type_params
        in
        {
          s_name = info.func_short_name;
          s_qualified = qualified;
          s_module = info.func_module;
          s_category = "function";
          s_kind = 3;
          s_signature =
            func_signature info.func_short_name type_params params
              (checked_type_name info.func_return);
          s_params = List.map (fun (n, t, _) -> (n, t)) params;
          s_fields = [];
          s_exposed = info.func_exposed;
          s_span = None;
          s_origin = module_path info.func_module;
          s_ctor_of = None;
        }
        :: accumulated)
      registry.functions []
  in
  let values =
    Hashtbl.fold
      (fun qualified (info : Check_registry.value_info) accumulated ->
        {
          s_name = info.value_short_name;
          s_qualified = qualified;
          s_module = info.value_module;
          s_category = "value";
          s_kind = 6;
          s_signature =
            "let " ^ info.value_short_name ^ ": "
            ^ checked_type_name info.value_type;
          s_params = [];
          s_fields = [];
          s_exposed = module_exposed info.value_module info.value_short_name;
          s_span = None;
          s_origin = module_path info.value_module;
          s_ctor_of = None;
        }
        :: accumulated)
      registry.values []
  in
  let types =
    Hashtbl.fold
      (fun qualified (info : Check_registry.type_info) accumulated ->
        let fields, cases =
          match info.kind with
          | Check_registry.RecordType fields ->
              ( List.map
                  (fun (field : Check_registry.field_info) ->
                    (field.field_name, checked_type_name field.field_type))
                  fields,
                [] )
          | Check_registry.EnumType cases ->
              ( [],
                List.map
                  (fun (case : Check_registry.enum_case_info) ->
                    ( case.enum_case_name,
                      List.map checked_type_name case.enum_payload,
                      case.enum_payload_names ))
                  cases )
        in
        let signature =
          match info.kind with
          | Check_registry.RecordType _ ->
              "record " ^ info.type_short_name
              ^ type_params_suffix info.type_params
              ^ (if fields = [] then ""
                 else
                   ": "
                   ^ String.concat ", "
                       (List.map (fun (n, t) -> n ^ ": " ^ t) fields))
          | Check_registry.EnumType _ ->
              "enum " ^ info.type_short_name
              ^ type_params_suffix info.type_params
              ^ ": "
              ^ String.concat " | "
                  (List.map (fun (n, tys, _) ->
                       n ^ "(" ^ String.concat ", " tys ^ ")") cases)
        in
        {
          s_name = info.type_short_name;
          s_qualified = qualified;
          s_module = info.type_module;
          s_category = "type";
          s_kind = 7;
          s_signature = signature;
          s_params = fields;
          s_fields = fields;
          s_exposed = module_exposed info.type_module info.type_short_name;
          s_span = None;
          s_origin = module_path info.type_module;
          s_ctor_of = None;
        }
        :: accumulated)
      registry.types []
  in
  let constructors =
    Hashtbl.fold
      (fun qualified (info : Check_registry.constructor_info) accumulated ->
        let payload =
          match Hashtbl.find_opt registry.types info.ctor_type with
          | Some type_info -> (
              match type_info.kind with
              | Check_registry.RecordType fields ->
                  List.map
                    (fun (field : Check_registry.field_info) ->
                      (field.field_name, checked_type_name field.field_type))
                    fields
              | Check_registry.EnumType cases -> (
                  match
                    List.find_opt
                      (fun (case : Check_registry.enum_case_info) ->
                        case.enum_case_name = info.ctor_short_name)
                      cases
                  with
                  | Some case ->
                      let names =
                        if
                          List.length case.enum_payload_names
                          = List.length case.enum_payload
                          && case.enum_payload_names <> []
                        then case.enum_payload_names
                        else
                          List.mapi
                            (fun i _ -> "arg" ^ string_of_int i)
                            case.enum_payload
                      in
                      List.combine names
                        (List.map checked_type_name case.enum_payload)
                  | None -> []))
          | None -> []
        in
        let kind =
          match info.ctor_kind with
          | Check_registry.RecordConstructor -> 7
          | _ -> 9
        in
        {
          s_name = info.ctor_short_name;
          s_qualified = qualified;
          s_module = info.ctor_module;
          s_category = "constructor";
          s_kind = kind;
          s_signature =
            info.ctor_short_name ^ "("
            ^ String.concat ", "
                (List.map (fun (n, t) -> n ^ ": " ^ t) payload)
            ^ ")";
          s_params = payload;
          s_fields = [];
          s_exposed =
            module_exposed info.ctor_module info.ctor_short_name
            || module_exposed info.ctor_module
                 (short_of_qualified info.ctor_type);
          s_span = None;
          s_origin = module_path info.ctor_module;
          s_ctor_of =
            (if info.ctor_type = "exn" then None else Some info.ctor_type);
        }
        :: accumulated)
      registry.constructors []
  in
  let traits =
    Hashtbl.fold
      (fun qualified (info : Check_registry.trait_info) accumulated ->
        let trait_module =
          match rindex_double_colon qualified with
          | Some idx -> String.sub qualified 0 idx
          | None -> ""
        in
        {
          s_name = info.trait_short_name;
          s_qualified = qualified;
          s_module = trait_module;
          s_category = "trait";
          s_kind = 8;
          s_signature =
            "trait " ^ info.trait_short_name
            ^ type_params_suffix info.trait_type_params;
          s_params = [];
          s_fields = [];
          s_exposed =
            module_exposed
              (match rindex_double_colon qualified with
               | Some idx ->
                   String.sub qualified 0 idx
               | None -> "")
              info.trait_short_name;
          s_span = None;
          s_origin =
            module_path
              (match rindex_double_colon qualified with
               | Some idx -> String.sub qualified 0 idx
               | None -> "");
          s_ctor_of = None;
        }
        :: accumulated)
      registry.traits []
  in
  let methods =
    Hashtbl.fold
      (fun trait_key impls accumulated ->
        match Hashtbl.find_opt registry.traits trait_key with
        | None -> accumulated
        | Some trait ->
            List.filter_map
              (fun (impl : Check_registry.trait_impl_info) ->
                match
                  List.find_opt
                    (fun (method_ : Check_registry.trait_method_info) ->
                      method_.trait_method_name = impl.impl_method_name)
                    trait.trait_methods
                with
                | None -> None
                | Some method_ ->
                    let params =
                      List.map
                        (fun (n, t) -> (n, checked_type_name t))
                        method_.trait_method_params
                    in
                    Some
                      ( short_of_qualified impl.impl_type_key,
                        {
                          s_name = method_.trait_method_name;
                          s_qualified =
                            trait_key ^ "::" ^ method_.trait_method_name ^ "::<impl>";
                          s_module = "";
                          s_category = "method";
                          s_kind = 2;
                          s_signature =
                            func_signature method_.trait_method_name
                              (List.filter
                                 (fun p -> not (String.starts_with ~prefix:"'" p))
                                 method_.trait_method_type_params)
                              (List.map
                                 (fun (n, t) -> (n, t, false))
                                 params)
                              (checked_type_name method_.trait_method_return);
                          s_params = params;
                          s_fields = [];
                          s_exposed = true;
                          s_span = None;
                          s_origin = module_path (short_of_qualified trait_key);
                          s_ctor_of = None;
                        } ))
              impls
            @ accumulated)
      registry.trait_impls []
  in
  (functions @ values @ types @ constructors @ traits, methods)

let build_index uri text =
  let root_path = uri_to_path uri in
  let root_key =
    module_key_of (Loader.module_name_from_path root_path)
  in
  let current_ast = parse_ast_opt root_path text in
  let imports =
    match current_ast with
    | Some ast -> imports_of_ast ast
    | None -> imports_of_text text
  in
  let syntactic_of_current =
    match current_ast with
    | None -> []
    | Some ast ->
        let _all, all, names = demote_all_exposed () in
        symbols_of_items ~origin:root_path ~module_key:root_key
          ~exposed_all:all ~exposed_names:names ast.items
  in
  let dep_symbols_and_methods =
    let seen = Hashtbl.create 8 in
    List.concat_map
      (fun import ->
        if Hashtbl.mem seen import.imp_target then []
        else (
          Hashtbl.replace seen import.imp_target ();
          let dotted = display_module import.imp_target in
          match resolve_dep_path root_path dotted with
          | None -> []
          | Some dep_path -> (
              match read_file_opt dep_path with
              | None -> []
              | Some dep_text -> (
                  match parse_ast_opt dep_path dep_text with
                  | None -> []
                  | Some dep_ast ->
                      let _exposed, dep_all, dep_names =
                        exposure_of dep_ast.attributes import.imp_name
                      in
                      symbols_of_items ~origin:dep_path
                        ~module_key:import.imp_target ~exposed_all:dep_all
                        ~exposed_names:dep_names dep_ast.items))))
      imports
  in
  let syntactic_methods =
    let from_current =
      match current_ast with
      | None -> []
      | Some ast ->
          syntactic_methods_of_items ~origin:root_path ~module_key:root_key
            ast.items
    in
    let from_deps =
      List.concat_map
        (fun import ->
          let dotted = display_module import.imp_target in
          match resolve_dep_path root_path dotted with
          | None -> []
          | Some dep_path -> (
              match read_file_opt dep_path with
              | None -> []
              | Some dep_text -> (
                  match parse_ast_opt dep_path dep_text with
                  | None -> []
                  | Some dep_ast ->
                      syntactic_methods_of_items ~origin:dep_path
                        ~module_key:import.imp_target dep_ast.items)))
        imports
    in
    from_current @ from_deps
  in
  let syntactic =
    syntactic_of_current @ dep_symbols_and_methods
  in
  let symbols, methods =
    let checked =
      Pia.check_source_checked ~source_name:root_path ~contents:text
        ~options:Driver.default_options ()
    in
    match checked with
    | Ok checked_result ->
        let checker_syms, checker_methods =
          checker_symbols checked_result root_path
        in
        let by_qualified =
          List.fold_left
            (fun table sym ->
              Hashtbl.replace table sym.s_qualified sym;
              table)
            (Hashtbl.create 128) syntactic
        in
        let merged =
          List.map
            (fun sym ->
              match Hashtbl.find_opt by_qualified sym.s_qualified with
              | Some syntactic_sym ->
                  {
                    sym with
                    s_span = syntactic_sym.s_span;
                    s_origin =
                      (if syntactic_sym.s_origin <> "" then syntactic_sym.s_origin
                       else sym.s_origin);
                    s_fields =
                      (if sym.s_fields = [] then syntactic_sym.s_fields
                       else sym.s_fields);
                  }
              | None -> sym)
            checker_syms
        in
        let checker_qualified =
          List.fold_left
            (fun table sym ->
              Hashtbl.replace table sym.s_qualified ();
              table)
            (Hashtbl.create 128) merged
        in
        let extra =
          List.filter
            (fun sym ->
              not (Hashtbl.mem checker_qualified sym.s_qualified)
              && (sym.s_category = "module" || sym.s_module = root_key
                  || String.starts_with ~prefix:(root_key ^ "::") sym.s_module))
            syntactic
        in
        (merged @ extra, checker_methods @ syntactic_methods)
    | Error _ -> (syntactic, syntactic_methods)
  in
  let submodules =
    match current_ast with
    | None -> []
    | Some ast -> submodule_paths_of_items [] ast.items
  in
  {
    idx_root_key = root_key;
    idx_root_path = root_path;
    idx_symbols = symbols;
    idx_methods = methods;
    idx_imports = imports;
    idx_submodules = submodules;
  }

(* ----- scanning helpers over the current document --------------------- *)

let leading_indent line =
  let rec loop index =
    if index < String.length line && (line.[index] = ' ' || line.[index] = '\t')
    then loop (index + 1)
    else index
  in
  loop 0

let parse_module_header line =
  let trimmed = String.trim line in
  if String.starts_with ~prefix:"module " trimmed then
    let rest =
      String.sub trimmed 7 (String.length trimmed - 7) |> String.trim
    in
    let rec ident_end index =
      if index < String.length rest then
        let c = rest.[index] in
        if
          (c >= 'a' && c <= 'z')
          || (c >= 'A' && c <= 'Z')
          || (c >= '0' && c <= '9')
          || c = '_'
        then ident_end (index + 1)
        else index
      else index
    in
    let stop = ident_end 0 in
    if stop > 0 then
      let after = String.sub rest stop (String.length rest - stop) |> String.trim in
      if String.starts_with ~prefix:":" after then
        Some (String.sub rest 0 stop)
      else None
    else None
  else None

let enclosing_submodule lines cursor_line =
  let relevant =
    List.filteri (fun index _ -> index < cursor_line) lines
  in
  let find_block_close text =
    let length = String.length text in
    let rec scan index =
      if index + 1 >= length then None
      else if text.[index] = '*' && text.[index + 1] = '-' then Some index
      else scan (index + 1)
    in
    scan 0
  in
  let stack, _in_block_comment =
    List.fold_left
      (fun (stack, in_block_comment) line ->
        let trimmed = String.trim line in
        if in_block_comment then
          ( stack,
            Option.is_none (find_block_close trimmed) )
        else if String.starts_with ~prefix:"*-" trimmed then
          let rest =
            String.sub trimmed 2 (String.length trimmed - 2)
          in
          (stack, Option.is_none (find_block_close rest))
        else if
          trimmed = ""
          || String.starts_with ~prefix:"#[" trimmed
          || String.starts_with ~prefix:"--" trimmed
        then (stack, in_block_comment)
        else
          let indent = leading_indent line in
          let rec pop_to = function
            | [] -> []
            | (top_indent, _) :: rest when indent <= top_indent ->
                pop_to rest
            | remaining -> remaining
          in
          let base = pop_to stack in
          ( (match parse_module_header line with
             | Some name -> (indent, name) :: base
             | None -> base),
            in_block_comment ))
      ([], false) relevant
  in
  List.rev_map snd stack

let ancestor_keys index enclosing =
  let rec prefixes key = function
    | [] -> [ key ]
    | first :: rest ->
        let base = prefixes key rest in
        (key ^ "::" ^ module_key_of first) :: base
  in
  (* Root first, then each enclosing submodule prefix, innermost last;
     lookup walks this list in reverse so the innermost scope wins. *)
  prefixes index.idx_root_key enclosing

let is_ident_char c =
  (c >= 'a' && c <= 'z')
  || (c >= 'A' && c <= 'Z')
  || (c >= '0' && c <= '9')
  || c = '_'

let ident_before_cursor line byte_offset =
  let rec start_of index =
    if index > 0 && is_ident_char line.[index - 1] then start_of (index - 1)
    else index
  in
  if byte_offset <= 0 then ("", 0)
  else if byte_offset <= String.length line && is_ident_char line.[byte_offset - 1] then
    let start = start_of byte_offset in
    (String.sub line start (byte_offset - start), start)
  else ("", byte_offset)

let chain_before line byte_offset =
  (* Identifiers separated by '.' immediately before the offset. *)
  let rec segment_start index =
    if index > 0 && is_ident_char line.[index - 1] then segment_start (index - 1)
    else index
  in
  let rec collect index acc =
    let start = segment_start index in
    if start >= index then acc
    else
      let segment = String.sub line start (index - start) in
      if start > 0 && line.[start - 1] = '.' then
        collect (start - 1) (segment :: acc)
      else segment :: acc
  in
  collect byte_offset []

let locals_before_cursor lines cursor_line =
  let is_def_line line =
    let trimmed = String.trim line in
    String.starts_with ~prefix:"def " trimmed
    || String.starts_with ~prefix:"async def " trimmed
  in
  let header_index =
    let rec find index best =
      if index > cursor_line then best
      else if index >= 0 && index < List.length lines then
        let line = List.nth lines index in
        if leading_indent line = 0 && is_def_line line then find (index + 1) (Some index)
        else find (index + 1) best
      else find (index + 1) best
    in
    find 0 None
  in
  match header_index with
  | None -> []
  | Some header ->
      let upto = List.filteri (fun i _ -> i <= cursor_line) lines in
      let header_text =
        let from_header =
          List.filteri (fun i _ -> i >= header) upto
        in
        String.concat "\n" from_header
      in
      let param_locals =
        match String.index_opt header_text '(' with
        | None -> []
        | Some open_index ->
            let length = String.length header_text in
            let rec close_at index depth =
              if index >= length then length
              else
                match header_text.[index] with
                | '(' -> close_at (index + 1) (depth + 1)
                | ')' -> if depth <= 1 then index else close_at (index + 1) (depth - 1)
                | _ -> close_at (index + 1) depth
            in
            let close_index = close_at (open_index + 1) 1 in
            let inside =
              if close_index > open_index + 1 then
                String.sub header_text (open_index + 1)
                  (close_index - open_index - 1)
              else ""
            in
            let split_top text =
              let rec loop index depth start acc =
                if index >= String.length text then
                  List.rev
                    (String.sub text start (String.length text - start) :: acc)
                else
                  match text.[index] with
                  | '(' | '[' | '{' -> loop (index + 1) (depth + 1) start acc
                  | ')' | ']' | '}' -> loop (index + 1) (depth - 1) start acc
                  | ',' when depth = 0 ->
                      loop (index + 1) depth (index + 1)
                        (String.sub text start (index - start) :: acc)
                  | _ -> loop (index + 1) depth start acc
              in
              loop 0 0 0 []
            in
            List.filter_map
              (fun raw ->
                let trimmed = String.trim raw in
                let trimmed =
                  if String.starts_with ~prefix:"mut " trimmed then
                    String.trim (String.sub trimmed 4 (String.length trimmed - 4))
                  else trimmed
                in
                let rec name_end index =
                  if index < String.length trimmed && is_ident_char trimmed.[index]
                  then name_end (index + 1)
                  else index
                in
                let stop = name_end 0 in
                if stop = 0 then None
                else
                  let name = String.sub trimmed 0 stop in
                  let rest =
                    String.trim (String.sub trimmed stop (String.length trimmed - stop))
                  in
                  let type_string =
                    if String.starts_with ~prefix:":" rest then
                      let after_colon =
                        String.trim (String.sub rest 1 (String.length rest - 1))
                      in
                      let stop_eq =
                        match String.index_opt after_colon '=' with
                        | Some idx -> idx
                        | None -> String.length after_colon
                      in
                      let ty =
                        String.trim (String.sub after_colon 0 stop_eq)
                      in
                      if ty = "" then None else Some ty
                    else None
                  in
                  Some (name, type_string))
              (split_top inside)
      in
      let body_locals =
        List.filter_map
          (fun line ->
            let trimmed = String.trim line in
            let parse_let rest =
              let rest =
                if String.starts_with ~prefix:"mut " rest then
                  String.trim (String.sub rest 4 (String.length rest - 4))
                else rest
              in
              let rest =
                if String.starts_with ~prefix:"rec " rest then
                  String.trim (String.sub rest 4 (String.length rest - 4))
                else rest
              in
              let rec name_end index =
                if index < String.length rest && is_ident_char rest.[index]
                then name_end (index + 1)
                else index
              in
              let stop = name_end 0 in
              if stop = 0 then None
              else
                let name = String.sub rest 0 stop in
                let after =
                  String.trim
                    (String.sub rest stop (String.length rest - stop))
                in
                let annotation =
                  if String.starts_with ~prefix:":" after then
                    let body =
                      String.trim (String.sub after 1 (String.length after - 1))
                    in
                    match String.index_opt body '=' with
                    | Some eq -> Some (String.trim (String.sub body 0 eq))
                    | None -> None
                  else None
                in
                let ctor_type =
                  match String.index_opt after '=' with
                  | None -> None
                  | Some eq ->
                      let rhs =
                        String.trim
                          (String.sub after (eq + 1) (String.length after - eq - 1))
                      in
                      let rec chain_end index =
                        if index < String.length rhs then
                          let c = rhs.[index] in
                          if is_ident_char c || c = '.' || c = ':' then
                            chain_end (index + 1)
                          else index
                        else index
                      in
                      let stop_rhs = chain_end 0 in
                      if stop_rhs > 0 && stop_rhs < String.length rhs
                         && rhs.[stop_rhs] = '('
                      then
                        let chain = String.sub rhs 0 stop_rhs in
                        let segments =
                          String.split_on_char '.'
                            (String.concat "."
                               (split_on_double_colon chain))
                        in
                        Some (List.hd (List.rev segments))
                      else None
                in
                Some (name, match annotation with Some _ as a -> a | None -> ctor_type)
            in
            if String.starts_with ~prefix:"let " trimmed then
              parse_let (String.trim (String.sub trimmed 4 (String.length trimmed - 4)))
            else if String.starts_with ~prefix:"for " trimmed then
              let rest =
                String.trim (String.sub trimmed 4 (String.length trimmed - 4))
              in
              let rec name_end index =
                if index < String.length rest && is_ident_char rest.[index]
                then name_end (index + 1)
                else index
              in
              let stop = name_end 0 in
              if stop > 0 then Some (String.sub rest 0 stop, None) else None
            else None)
          (List.filteri (fun i _ -> i > header && i < cursor_line) lines)
      in
      param_locals @ body_locals

(* ----- resolution ----------------------------------------------------- *)

let find_symbol index qualified =
  List.find_opt (fun sym -> sym.s_qualified = qualified) index.idx_symbols

let local_symbol index ancestors name =
  let rec search = function
    | [] -> None
    | module_key :: rest -> (
        match
          List.find_opt
            (fun sym -> sym.s_module = module_key && sym.s_name = name)
            index.idx_symbols
        with
        | Some _ as found -> found
        | None -> search rest)
  in
  search (List.rev ancestors)

let imported_symbol index alias =
  match List.find_opt (fun imp -> imp.imp_alias = alias) index.idx_imports with
  | None -> None
  | Some imp -> find_symbol index (imp.imp_target ^ "::" ^ imp.imp_name)

let resolve_type_reference index ancestors segments =
  (* segments is a dotted/qualified type path; returns the type symbol. *)
  let clean segment =
    let segment =
      match String.index_opt segment '[' with
      | Some idx -> String.sub segment 0 idx
      | None -> segment
    in
    String.trim segment
  in
  let segments = List.map clean segments in
  let segments = List.filter (fun s -> s <> "") segments in
  match segments with
  | [] -> None
  | [ single ] -> (
      match local_symbol index ancestors single with
      | Some sym when sym.s_category = "type" -> Some sym
      | _ -> (
          match imported_symbol index single with
          | Some sym -> Some sym
          | None ->
              List.find_opt
                (fun sym ->
                  sym.s_category = "type" && sym.s_name = single && sym.s_exposed)
                index.idx_symbols))
  | _ ->
      let prefix_segments, type_name =
        (List.filteri (fun i _ -> i < List.length segments - 1) segments,
         List.nth segments (List.length segments - 1))
      in
      (* Local submodule-qualified type, e.g. Math.Public. *)
      let local_path =
        List.exists (fun path -> path = prefix_segments) index.idx_submodules
      in
      if local_path then
        let module_key =
          index.idx_root_key ^ "::"
          ^ String.concat "::" (List.map module_key_of prefix_segments)
        in
        List.find_opt
          (fun sym -> sym.s_module = module_key && sym.s_name = type_name)
          index.idx_symbols
      else
        (* Imported type reached through its alias, or a module path
           naming an imported submodule's type. *)
        (match imported_symbol index (List.hd segments) with
        | Some sym when sym.s_category = "type" && List.length segments = 2 ->
            Some sym
        | _ ->
            let first = List.hd segments in
            match List.find_opt (fun imp -> imp.imp_alias = first) index.idx_imports with
            | Some imp ->
                let module_key =
                  imp.imp_target ^ "::" ^ imp.imp_name
                  ^ (if List.length prefix_segments > 1 then
                       "::"
                       ^ String.concat "::"
                           (List.map module_key_of
                              (List.filteri
                                 (fun i _ -> i > 0) prefix_segments))
                     else "")
                in
                List.find_opt
                  (fun sym -> sym.s_module = module_key && sym.s_name = type_name)
                  index.idx_symbols
            | None -> None)

let type_reference_of_string index ancestors type_string =
  let cleaned =
    match String.index_opt type_string '[' with
    | Some idx -> String.sub type_string 0 idx
    | None -> type_string
  in
  let segments =
    List.concat_map
      (fun part -> String.split_on_char '.' part)
      (split_on_double_colon cleaned)
    |> List.filter (fun s -> s <> "")
  in
  resolve_type_reference index ancestors segments

let builtin_symbols =
  let make name signature params kind category =
    {
      s_name = name;
      s_qualified = "builtin::" ^ name;
      s_module = "";
      s_category = category;
      s_kind = kind;
      s_signature = signature;
      s_params = params;
      s_fields = [];
      s_exposed = true;
      s_span = None;
      s_origin = "";
      s_ctor_of = None;
    }
  in
  [
    make "len" "def len(value: list[T] | str | bytes) -> int"
      [ ("value", "list[T] | str | bytes") ] 3 "function";
    make "clone" "def clone(value: T) -> T" [ ("value", "T") ] 3 "function";
    make "to_str" "def to_str(value: T) -> str" [ ("value", "T") ] 3 "function";
    make "to_int" "def to_int(value: str) -> int" [ ("value", "str") ] 3 "function";
    make "to_float" "def to_float(value: str) -> float" [ ("value", "str") ] 3
      "function";
    make "panic" "def panic(message: str) -> never" [ ("message", "str") ] 3
      "function";
    make "assert" "def assert(value: bool) -> unit" [ ("value", "bool") ] 3
      "function";
    make "declassify" "def declassify(value: Secret[T]) -> T" [ ("value", "Secret[T]") ]
      3 "function";
    make "Some" "Some(value: T) -> option[T]" [ ("value", "T") ] 9 "constructor";
    make "None" "None -> option[T]" [] 9 "constructor";
    make "Ok" "Ok(value: T) -> result[T, E]" [ ("value", "T") ] 9 "constructor";
    make "Err" "Err(value: E) -> result[T, E]" [ ("value", "E") ] 9 "constructor";
  ]

let keyword_list =
  [
    "def"; "return"; "let"; "mut"; "rec"; "if"; "elif"; "else"; "while"; "for";
    "in"; "match"; "case"; "raise"; "try"; "finally"; "errdefer"; "fn"; "record";
    "enum"; "exception"; "module"; "from"; "import"; "as"; "and"; "or"; "not";
    "with"; "assert"; "true"; "false"; "unit"; "type"; "opaque"; "trait"; "impl";
    "where";
  ]

let resolve_plain index ancestors name =
  match local_symbol index ancestors name with
  | Some _ as found -> found
  | None -> (
      match imported_symbol index name with
      | Some _ as found -> found
      | None ->
          List.find_opt (fun sym -> sym.s_name = name) builtin_symbols)

let member_symbols index ancestors receiver_segments =
  match receiver_segments with
  | [] -> []
  | [ single ] -> (
      (* Local submodule, imported submodule, imported type, or a
         variable whose record type is known syntactically. *)
      if List.exists (fun path -> path = [ single ]) index.idx_submodules then
        let module_key = index.idx_root_key ^ "::" ^ module_key_of single in
        List.filter
          (fun sym -> sym.s_module = module_key && sym.s_exposed)
          index.idx_symbols
      else
        match List.find_opt (fun imp -> imp.imp_alias = single) index.idx_imports with
        | Some imp -> (
            let qualified = imp.imp_target ^ "::" ^ imp.imp_name in
            (match find_symbol index qualified with
             | Some sym when sym.s_category = "type" ->
                 List.filter
                   (fun ctor -> ctor.s_ctor_of = Some qualified)
                   index.idx_symbols
             | _ ->
                 let module_key = qualified in
                 let members =
                   List.filter
                     (fun sym -> sym.s_module = module_key && sym.s_exposed)
                     index.idx_symbols
                 in
                 if members <> [] then members
                 else
                   List.filter
                     (fun sym -> sym.s_module = module_key)
                     index.idx_symbols))
        | None ->
            (* Variable receiver: handled by the caller, which knows
               the locals; here we can only try a type of the same
               name (enum constructor access). *)
            (match resolve_type_reference index ancestors [ single ] with
             | Some type_sym when type_sym.s_category = "type" ->
                 List.filter
                   (fun ctor -> ctor.s_ctor_of = Some type_sym.s_qualified)
                   index.idx_symbols
             | _ -> []))
  | _ ->
      (* Longest local submodule prefix, else a type in a submodule,
         else an imported submodule chain. *)
      let rec prefixes segments =
        match segments with
        | [] -> []
        | [ _ ] -> []
        | _ :: rest -> segments :: prefixes rest
      in
      let sub_symbol path =
        let module_key =
          index.idx_root_key ^ "::"
          ^ String.concat "::" (List.map module_key_of path)
        in
        List.filter
          (fun sym -> sym.s_module = module_key && sym.s_exposed)
          index.idx_symbols
      in
      match
        List.find_map
          (fun prefix ->
            if List.exists (fun path -> path = prefix) index.idx_submodules
               && List.length prefix = List.length receiver_segments
            then Some (sub_symbol prefix)
            else None)
          (prefixes receiver_segments)
      with
      | Some _ as found -> Option.value ~default:[] found
      | None -> (
          let prefix_segments =
            List.filteri (fun i _ -> i < List.length receiver_segments - 1)
              receiver_segments
          in
          let last = List.nth receiver_segments (List.length receiver_segments - 1) in
          match resolve_type_reference index ancestors receiver_segments with
          | Some type_sym when type_sym.s_category = "type" ->
              List.filter
                (fun ctor -> ctor.s_ctor_of = Some type_sym.s_qualified)
                index.idx_symbols
          | _ ->
              if
                List.exists (fun path -> path = prefix_segments)
                  index.idx_submodules
              then
                match
                  resolve_type_reference index ancestors receiver_segments
                with
                | Some type_sym ->
                    List.filter
                      (fun ctor -> ctor.s_ctor_of = Some type_sym.s_qualified)
                      index.idx_symbols
                | None -> []
              else
                let _ = last in
                [])

let variable_type index ancestors locals segments =
  (* segments: variable field path, e.g. [config] or [config; address].
     The variable's type is recovered syntactically from its
     parameter/let annotation or constructor call, then fields are
     walked through the index's record types. *)
  match segments with
  | [] -> None
  | var :: fields ->
      let type_string =
        match List.find_opt (fun (name, _) -> name = var) locals with
        | Some (_, ty) -> ty
        | None -> None
      in
      (match type_string with
      | None -> None
      | Some type_string ->
          let rec walk current_type rest =
            match rest with
            | [] -> current_type
            | field :: remaining -> (
                match current_type with
                | None -> None
                | Some type_sym -> (
                    match List.assoc_opt field type_sym.s_fields with
                    | None -> None
                    | Some field_type ->
                        walk
                          (type_reference_of_string index ancestors field_type)
                          remaining))
          in
          walk (type_reference_of_string index ancestors type_string) fields)

let variable_members index ancestors locals segments =
  match variable_type index ancestors locals segments with
  | None -> []
  | Some type_sym ->
      let field_symbols =
        List.map
          (fun (fname, ftype) ->
            {
              s_name = fname;
              s_qualified = type_sym.s_qualified ^ "::" ^ fname;
              s_module = type_sym.s_module;
              s_category = "field";
              s_kind = 5;
              s_signature = fname ^ ": " ^ ftype;
              s_params = [];
              s_fields = [];
              s_exposed = true;
              s_span = type_sym.s_span;
              s_origin = type_sym.s_origin;
              s_ctor_of = None;
            })
          type_sym.s_fields
      in
      let method_symbols =
        List.filter_map
          (fun (target, sym) ->
            if target = type_sym.s_name || target = type_sym.s_qualified then
              Some sym
            else None)
          index.idx_methods
      in
      field_symbols @ method_symbols

let all_member_symbols index ancestors locals segments =
  let from_variable = variable_members index ancestors locals segments in
  let head_is_local =
    match segments with
    | var :: _ -> List.exists (fun (name, _) -> name = var) locals
    | [] -> false
  in
  let from_receiver = member_symbols index ancestors segments in
  if head_is_local && from_variable <> [] then from_variable
  else if from_receiver <> [] then from_receiver
  else from_variable

let completion_item ~label ~kind ~detail =
  Json.Obj
    [
      ("label", Json.Str label);
      ("kind", Json.Int kind);
      ("detail", Json.Str detail);
      ("filterText", Json.Str label);
      ( "documentation",
        Json.Obj [ ("kind", Json.Str "markdown"); ("value", Json.Str detail) ] );
    ]

let symbol_item ~label sym =
  let detail =
    if sym.s_origin = "" || sym.s_module = "" then sym.s_signature
    else
      sym.s_signature ^ "\n\nfrom `" ^ display_module sym.s_module ^ "`"
  in
  completion_item ~label ~kind:sym.s_kind ~detail

let prefix_matches prefix label =
  prefix = ""
  || (String.length label >= String.length prefix
      && String.sub label 0 (String.length prefix) = prefix)

let ident_at_cursor line byte_offset =
  let length = String.length line in
  let around index =
    if index < 0 || index >= length || not (is_ident_char line.[index]) then
      ("", index, index)
    else
      let rec left i =
        if i > 0 && is_ident_char line.[i - 1] then left (i - 1) else i
      in
      let start = left index in
      let rec right i =
        if i < length && is_ident_char line.[i] then right (i + 1) else i
      in
      let stop = right start in
      (String.sub line start (stop - start), start, stop)
  in
  if byte_offset < length && is_ident_char line.[byte_offset] then
    around byte_offset
  else if byte_offset > 0 then around (byte_offset - 1)
  else ("", 0, 0)

let utf16_of_byte_offset line byte_count =
  let rec loop index total remaining =
    if remaining <= 0 || index >= String.length line then total
    else
      let codepoint, size = utf8_at line index in
      if size = 0 then total
      else loop (index + size) (total + utf16_units codepoint) (remaining - size)
  in
  loop 0 0 byte_count

(* Whole-word occurrences of [name] in [text] as (line, start_utf16,
   end_utf16), skipping strings, `--` line comments and `*- ... *-`
   block comments (attribute brackets are not comments). F-string
   interpolations are treated as string content and not scanned. *)
let word_occurrences text name =
  let occurrences = ref [] in
  let in_block_comment = ref false in
  List.iteri
    (fun line_no line ->
      let length = String.length line in
      let in_string = ref false in
      let escaped = ref false in
      let index = ref 0 in
      while !index < length do
        let c = line.[!index] in
        if !in_string then (
          if !escaped then escaped := false
          else if c = '\\' then escaped := true
          else if c = '"' then in_string := false;
          incr index)
        else if !in_block_comment then (
          if
            c = '*' && !index + 1 < length && line.[!index + 1] = '-'
          then (
            in_block_comment := false;
            index := !index + 2)
          else incr index)
        else if c = '"' then (
          in_string := true;
          incr index)
        else if
          c = '-' && !index + 1 < length && line.[!index + 1] = '-'
        then index := length
        else if
          c = '*' && !index + 1 < length && line.[!index + 1] = '-'
        then (
          in_block_comment := true;
          index := !index + 2)
        else if is_ident_char c then (
          let start = !index in
          while !index < length && is_ident_char line.[!index] do
            incr index
          done;
          if String.sub line start (!index - start) = name then
            occurrences :=
              ( line_no,
                utf16_of_byte_offset line start,
                utf16_of_byte_offset line !index )
              :: !occurrences)
        else incr index
      done)
    (String.split_on_char '\n' text);
  List.rev !occurrences

let resolve_at_cursor index ancestors locals line byte_offset =
  let name, _start, stop = ident_at_cursor line byte_offset in
  if name = "" then None
  else
    let segments = chain_before line stop in
    match segments with
    | _ :: _ :: _ as _chain ->
        let receiver =
          List.filteri (fun i _ -> i < List.length segments - 1) segments
        in
        List.find_opt
          (fun sym -> sym.s_name = name)
          (all_member_symbols index ancestors locals receiver)
    | _ ->
        (match List.find_opt (fun (n, _) -> n = name) locals with
        | Some (_, ty) ->
            Some
              {
                s_name = name;
                s_qualified = "";
                s_module = "";
                s_category = "local";
                s_kind = 6;
                s_signature =
                  "let " ^ name
                  ^ (match ty with Some t -> ": " ^ t | None -> "");
                s_params = [];
                s_fields = [];
                s_exposed = true;
                s_span = None;
                s_origin = "";
                s_ctor_of = None;
              }
        | None -> resolve_plain index ancestors name)

let run_lsp () =
  let documents : (string, string * int option) Hashtbl.t =
    Hashtbl.create 16
  in
  let index_cache : (string, string * index) Hashtbl.t = Hashtbl.create 8 in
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
  let document_text uri =
    match Hashtbl.find_opt documents uri with
    | Some (text, _) -> Some text
    | None -> None
  in
  let get_index uri text =
    let key = Pia__Sha256.hex text in
    match Hashtbl.find_opt index_cache uri with
    | Some (cached_key, idx) when cached_key = key -> idx
    | _ ->
        let idx = build_index uri text in
        Hashtbl.replace index_cache uri (key, idx);
        idx
  in
  let cursor params =
    match obj_get "position" params with
    | Some pos ->
        ( Option.value ~default:0 (Option.bind (obj_get "line" pos) as_int),
          Option.value ~default:0
            (Option.bind (obj_get "character" pos) as_int) )
    | None -> (0, 0)
  in
  let context_for params =
    match document_uri params with
    | None -> None
    | Some uri -> (
        match document_text uri with
        | None -> None
        | Some text ->
            let line_number, character = cursor params in
            let lines = String.split_on_char '\n' text in
            let line =
              Option.value ~default:"" (List.nth_opt lines line_number)
            in
            let byte_offset =
              offset_at_position line ~line:0 ~character
            in
            let index = get_index uri text in
            let enclosing = enclosing_submodule lines line_number in
            let ancestors = ancestor_keys index enclosing in
            let locals = locals_before_cursor lines line_number in
            Some (uri, text, lines, line_number, byte_offset, index, ancestors, locals))
  in
  let range_json sl sc el ec =
    Json.Obj
      [
        ("start", Json.Obj [ ("line", Json.Int sl); ("character", Json.Int sc) ]);
        ("end", Json.Obj [ ("line", Json.Int el); ("character", Json.Int ec) ]);
      ]
  in
  let span_position_in lines (pos : Span.pos) =
    let line = max 0 (pos.line - 1) in
    let line_text = Option.value ~default:"" (List.nth_opt lines line) in
    (line, utf16_of_byte_offset line_text (max 0 (pos.column - 1)))
  in
  (* Resolution for references/rename: the cursor resolver often
     misses call sites, so fall back to the word at the cursor
     matched against this document's top-level symbols. *)
  let resolve_or_word index ancestors locals line byte_offset =
    match resolve_at_cursor index ancestors locals line byte_offset with
    | Some _ as found -> found
    | None ->
        let word, _, _ = ident_at_cursor line byte_offset in
        if word = "" then None
        else
          let candidates =
            List.filter
              (fun sym -> sym.s_name = word)
              index.idx_symbols
          in
          (match
             List.find_opt
               (fun sym -> sym.s_module = index.idx_root_key)
               candidates
           with
           | Some _ as found -> found
           | None -> List.find_opt (fun _ -> true) candidates)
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
                         ( "textDocumentSync",
                           Json.Obj
                             [
                               ("openClose", Json.Bool true);
                               ("change", Json.Int 2);
                               ( "save",
                                 Json.Obj [ ("includeText", Json.Bool true) ] );
                             ] );
                         ("hoverProvider", Json.Bool true);
                         ( "completionProvider",
                           Json.Obj
                             [
                               ( "triggerCharacters",
                                 Json.Arr [ Json.Str "." ] );
                               ("resolveProvider", Json.Bool false);
                             ] );
                         ( "signatureHelpProvider",
                           Json.Obj
                             [
                               ( "triggerCharacters",
                                 Json.Arr [ Json.Str "("; Json.Str "," ] );
                               ( "retriggerCharacters",
                                 Json.Arr [ Json.Str "," ] );
                             ] );
                         ("definitionProvider", Json.Bool true);
                          ("documentFormattingProvider", Json.Bool true);
                          ("documentSymbolProvider", Json.Bool true);
                          ("referencesProvider", Json.Bool true);
                          ( "renameProvider",
                            Json.Obj [ ("prepareProvider", Json.Bool false) ] );
                          ( "codeActionProvider",
                            Json.Obj
                              [
                                ( "codeActionKinds",
                                  Json.Arr
                                    [ Json.Str "quickfix"; Json.Str "source.format" ] );
                              ] );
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
        let result =
          match context_for params with
          | None -> Json.Null
          | Some (_uri, text, _lines, _line_number, byte_offset, index, ancestors, locals) ->
              let line = Option.value ~default:""
                  (List.nth_opt (String.split_on_char '\n' text)
                     (fst (cursor params))) in
              (match resolve_at_cursor index ancestors locals line byte_offset with
              | None -> Json.Null
              | Some sym ->
                  let comment =
                    match List.assoc_opt sym.s_name (doc_comments text) with
                    | Some found -> "\n\n" ^ String.concat "\n" found
                    | None -> ""
                  in
                  let origin =
                    if sym.s_module = "" || sym.s_origin = index.idx_root_path then ""
                    else "\n\nfrom `" ^ display_module sym.s_module ^ "`"
                  in
                  Json.Obj
                    [
                      ( "contents",
                        Json.Obj
                          [
                            ("kind", Json.Str "markdown");
                            ( "value",
                              Json.Str
                                ("```pia\n" ^ sym.s_signature ^ "\n```"
                                 ^ comment ^ origin) );
                          ] );
                    ])
        in
        match id with Some id -> respond id result | None -> ())
    | Some "textDocument/definition" -> (
        let result =
          match context_for params with
          | None -> Json.Null
          | Some (_uri, text, _lines, _line_number, byte_offset, index, ancestors, locals) ->
              let line = Option.value ~default:""
                  (List.nth_opt (String.split_on_char '\n' text)
                     (fst (cursor params))) in
              (match resolve_at_cursor index ancestors locals line byte_offset with
              | None -> Json.Null
              | Some sym -> (
                  match sym.s_span with
                  | None -> Json.Null
                  | Some span ->
                      let origin_path =
                        if sym.s_origin = "" then span.file else sym.s_origin
                      in
                      let origin_path =
                        if origin_path = "" then index.idx_root_path
                        else origin_path
                      in
                      let origin_text =
                        if origin_path = index.idx_root_path then text
                        else Option.value ~default:text (read_file_opt origin_path)
                      in
                      (* Span line/column are authoritative here: a
                         declaration span's byte offset can point at
                         the newline ending the declaration line. *)
                      let span_position (pos : Span.pos) =
                        let line = max 0 (pos.line - 1) in
                        let line_text =
                          Option.value ~default:""
                            (List.nth_opt
                               (String.split_on_char '\n' origin_text)
                               line)
                        in
                        let rec units index total remaining =
                          if remaining <= 0 || index >= String.length line_text
                          then total
                          else
                            let codepoint, size = utf8_at line_text index in
                            if size = 0 then total
                            else
                              units (index + size)
                                (total + utf16_units codepoint)
                                (remaining - size)
                        in
                        (line, units 0 0 (max 0 (pos.column - 1)))
                      in
                      let start_line, start_character =
                        span_position span.start_pos
                      in
                      let end_line, end_character =
                        span_position span.end_pos
                      in
                      let end_line, end_character =
                        if (end_line, end_character) = (start_line, start_character)
                        then
                          (end_line, end_character + String.length sym.s_name)
                        else (end_line, end_character)
                      in
                      Json.Obj
                        [
                          ("uri", Json.Str (path_to_uri origin_path));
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
                                    [
                                      ("line", Json.Int end_line);
                                      ("character", Json.Int end_character);
                                    ] );
                              ] );
                        ]))
        in
        match id with Some id -> respond id result | None -> ())
    | Some "textDocument/signatureHelp" -> (
        let result =
          match context_for params with
          | None -> Json.Null
          | Some (_uri, text, _lines, line_number, _byte_offset, index, ancestors, locals) ->
              let _ = locals in
              let character = snd (cursor params) in
              let cursor_offset =
                offset_at_position text ~line:line_number ~character
              in
              let length = String.length text in
              let stack : (char * int * int) list ref = ref [] in
              let index_pos = ref 0 in
              let in_string = ref false in
              let escaped = ref false in
              let in_block_comment = ref false in
              while !index_pos < min cursor_offset length do
                let c = text.[!index_pos] in
                if !in_string then (
                  if !escaped then escaped := false
                  else if c = '\\' then escaped := true
                  else if c = '"' then in_string := false)
                else if !in_block_comment then (
                  if
                    c = '*'
                    && !index_pos + 1 < length
                    && text.[!index_pos + 1] = '-'
                  then (
                    in_block_comment := false;
                    incr index_pos))
                else if
                  c = '-'
                  && !index_pos + 1 < length
                  && text.[!index_pos + 1] = '-'
                then (
                  while !index_pos < min cursor_offset length
                        && text.[!index_pos] <> '\n'
                  do
                    incr index_pos
                  done;
                  decr index_pos)
                else if
                  c = '*'
                  && !index_pos + 1 < length
                  && text.[!index_pos + 1] = '-'
                then (
                  in_block_comment := true;
                  incr index_pos)
                else if c = '"' then in_string := true
                else if c = '(' || c = '[' || c = '{' then
                  stack := (c, !index_pos, 0) :: !stack
                else if c = ')' || c = ']' || c = '}' then
                  (match !stack with _ :: rest -> stack := rest | [] -> ())
                else if c = ',' then
                  (match !stack with
                  | (kind, open_offset, commas) :: rest ->
                      stack := (kind, open_offset, commas + 1) :: rest
                  | [] -> ());
                incr index_pos
              done;
              (match !stack with
              | ('(', open_offset, commas) :: _ ->
                  let line_start =
                    match String.rindex_opt (String.sub text 0 open_offset) '\n' with
                    | Some idx -> idx + 1
                    | None -> 0
                  in
                  let segment =
                    String.sub text line_start (open_offset - line_start)
                  in
                  let trimmed_segment =
                    let rec rtrim i =
                      if i <= line_start then line_start
                      else if text.[i - 1] = ' ' || text.[i - 1] = '\t' then
                        rtrim (i - 1)
                      else i
                    in
                    let stop = rtrim open_offset in
                    String.sub text line_start (stop - line_start)
                  in
                  let _ = segment in
                  let segments = chain_before trimmed_segment
                      (String.length trimmed_segment) in
                  let sym =
                    match segments with
                    | [] -> None
                    | [ callee ] -> resolve_plain index ancestors callee
                    | _ ->
                        let receiver =
                          List.filteri (fun i _ -> i < List.length segments - 1)
                            segments
                        in
                        let callee = List.nth segments (List.length segments - 1) in
                        (match
                           List.find_opt (fun s -> s.s_name = callee)
                             (all_member_symbols index ancestors locals receiver)
                         with
                        | Some _ as found -> found
                        | None -> resolve_plain index ancestors callee)
                  in
                  (match sym with
                  | None -> Json.Null
                  | Some sym ->
                      Json.Obj
                        [
                          ( "signatures",
                            Json.Arr
                              [
                                Json.Obj
                                  [
                                    ("label", Json.Str sym.s_signature);
                                    ( "parameters",
                                      Json.Arr
                                        (List.map
                                           (fun (n, t) ->
                                             Json.Obj
                                               [ ("label", Json.Str (n ^ ": " ^ t)) ])
                                           sym.s_params) );
                                  ];
                              ] );
                          ("activeSignature", Json.Int 0);
                          ("activeParameter", Json.Int commas);
                        ])
              | _ -> Json.Null)
        in
        match id with Some id -> respond id result | None -> ())
    | Some "textDocument/completion" -> (
        let result =
          match context_for params with
          | None -> Json.Arr []
          | Some (_uri, _text, _lines, _line_number, byte_offset, index, ancestors, locals) ->
              let line = Option.value ~default:""
                  (List.nth_opt _lines _line_number) in
              let typed_word, typed_start = ident_before_cursor line byte_offset in
              let after_dot =
                (typed_start > 0 && typed_start <= String.length line
                 && line.[typed_start - 1] = '.')
                || (byte_offset > 0 && byte_offset <= String.length line
                    && line.[byte_offset - 1] = '.')
              in
              let items =
                if after_dot then
                  let receiver =
                    if typed_word <> "" && typed_start > 0 then
                      chain_before line (typed_start - 1)
                    else chain_before line (byte_offset - 1)
                  in
                  List.filter
                    (fun sym -> prefix_matches typed_word sym.s_name)
                    (all_member_symbols index ancestors locals receiver)
                  |> List.map (fun sym -> symbol_item ~label:sym.s_name sym)
                else
                  let local_items =
                    List.filter_map
                      (fun (name, ty) ->
                        if prefix_matches typed_word name then
                          Some
                            (completion_item ~label:name ~kind:6
                               ~detail:
                                 ("let " ^ name
                                  ^ (match ty with Some t -> ": " ^ t | None -> "")))
                        else None)
                      locals
                  in
                  let ancestor_symbols =
                    List.concat_map
                      (fun module_key ->
                        List.filter_map
                          (fun sym ->
                            if sym.s_module = module_key && sym.s_category <> "method"
                            then Some sym
                            else None)
                          index.idx_symbols)
                      (List.rev ancestors)
                  in
                  let local_sym_items =
                    List.filter_map
                      (fun sym ->
                        if prefix_matches typed_word sym.s_name then
                          Some (symbol_item ~label:sym.s_name sym)
                        else None)
                      ancestor_symbols
                  in
                  let imported_items =
                    List.concat_map
                      (fun imp ->
                        match find_symbol index (imp.imp_target ^ "::" ^ imp.imp_name) with
                        | None -> []
                        | Some sym when not sym.s_exposed -> []
                        | Some sym ->
                            let main =
                              if prefix_matches typed_word imp.imp_alias then
                                [ symbol_item ~label:imp.imp_alias sym ]
                              else []
                            in
                            let ctors =
                              if sym.s_category = "type" then
                                List.filter_map
                                  (fun ctor ->
                                    if ctor.s_ctor_of = Some sym.s_qualified
                                       && prefix_matches typed_word ctor.s_name
                                    then Some (symbol_item ~label:ctor.s_name ctor)
                                    else None)
                                  index.idx_symbols
                              else []
                            in
                            main @ ctors)
                      index.idx_imports
                  in
                  let builtin_items =
                    List.filter_map
                      (fun sym ->
                        if prefix_matches typed_word sym.s_name then
                          Some (symbol_item ~label:sym.s_name sym)
                        else None)
                      builtin_symbols
                  in
                  let keyword_items =
                    List.filter_map
                      (fun word ->
                        if prefix_matches typed_word word then
                          Some
                            (completion_item ~label:word ~kind:14 ~detail:"keyword")
                        else None)
                      keyword_list
                  in
                  let all =
                    local_items @ local_sym_items @ imported_items @ builtin_items
                    @ keyword_items
                  in
                  let seen = Hashtbl.create 64 in
                  List.filter
                    (fun item ->
                      match obj_get "label" item with
                      | Some (Json.Str label) when not (Hashtbl.mem seen label) ->
                          Hashtbl.replace seen label ();
                          true
                      | _ -> false)
                    all
              in
              Json.Arr items
        in
        match id with Some id -> respond id result | None -> ())
    | Some "textDocument/didOpen" -> (
        match (document_uri params, Option.bind (obj_get "text" (text_document params)) as_string) with
        | Some uri, Some text ->
            let version =
              Option.bind (obj_get "version" (text_document params)) as_int
            in
            Hashtbl.replace documents uri (text, version);
            publish uri text
        | _ -> ())
    | Some "textDocument/didChange" -> (
        let version =
          Option.bind (obj_get "version" (text_document params)) as_int
        in
        (match document_uri params with
        | None -> ()
        | Some uri -> (
            let current = Hashtbl.find_opt documents uri in
            let stale =
              match (current, version) with
              | Some (_, Some current_version), Some incoming ->
                  incoming < current_version
              | _ -> false
            in
            if not stale then
              let base =
                match current with Some (text, _) -> text | None -> ""
              in
              let new_text =
                match obj_get "contentChanges" params with
                | Some (Json.Arr changes) ->
                    List.fold_left apply_change base changes
                | _ -> base
              in
              Hashtbl.replace documents uri (new_text, version);
              publish uri new_text)))
    | Some "textDocument/didSave" -> (
        match document_uri params with
        | Some uri -> (
            (match Option.bind (obj_get "text" params) as_string with
            | Some text ->
                let version =
                  match Hashtbl.find_opt documents uri with
                  | Some (_, v) -> v
                  | None -> None
                in
                Hashtbl.replace documents uri (text, version)
            | None -> ());
            match document_text uri with
            | Some text -> publish uri text
            | None -> ())
        | None -> ())
    | Some "textDocument/didClose" -> (
        match document_uri params with
        | Some uri ->
            Hashtbl.remove documents uri;
            publish_empty uri
        | None -> ())
    | Some "textDocument/formatting" -> (
        let result =
          match document_uri params with
          | None -> Json.Null
          | Some uri -> (
              match document_text uri with
              | None -> Json.Null
              | Some text ->
                  let formatted = Pia.Pia_format.format_source text in
                  if String.equal formatted text then Json.Arr []
                  else
                    let lines = String.split_on_char '\n' text in
                    let last_line = max 0 (List.length lines - 1) in
                    let last_text =
                      Option.value ~default:"" (List.nth_opt lines last_line)
                    in
                    Json.Arr
                      [
                        Json.Obj
                          [
                            ( "range",
                              range_json 0 0 last_line
                                (utf16_of_byte_offset last_text
                                   (String.length last_text)) );
                            ("newText", Json.Str formatted);
                          ];
                      ])
        in
        match id with Some id -> respond id result | None -> ())
    | Some "textDocument/documentSymbol" -> (
        let result =
          match document_uri params with
          | None -> Json.Arr []
          | Some uri -> (
              match document_text uri with
              | None -> Json.Arr []
              | Some text ->
                  let index = get_index uri text in
                  let lines = String.split_on_char '\n' text in
                  let kind_of category =
                    match category with
                    | "function" -> 12
                    | "method" -> 6
                    | "constructor" -> 9
                    | "trait" -> 11
                    | "type" -> 23
                    | "module" -> 2
                    | _ -> 13
                  in
                  let symbols =
                    index.idx_symbols
                    |> List.filter (fun sym ->
                           sym.s_span <> None
                           && (sym.s_origin = ""
                               || sym.s_origin = index.idx_root_path))
                    |> List.sort (fun a b ->
                           let span_of sym = Option.get sym.s_span in
                           compare
                             (span_of a).start_pos.line
                             (span_of b).start_pos.line)
                  in
                  Json.Arr
                    (List.map
                       (fun sym ->
                         let span = Option.get sym.s_span in
                         let sl, sc =
                           span_position_in lines span.start_pos
                         in
                         let el, ec =
                           span_position_in lines span.end_pos
                         in
                         let el, ec =
                           if (el, ec) = (sl, sc) then
                             (el, ec + String.length sym.s_name)
                           else (el, ec)
                         in
                         Json.Obj
                           [
                             ("name", Json.Str sym.s_name);
                             ("kind", Json.Int (kind_of sym.s_category));
                             ("range", range_json sl sc el ec);
                             ( "selectionRange",
                               range_json sl sc sl
                                 (sc
                                  + utf16_of_byte_offset sym.s_name
                                      (String.length sym.s_name)) );
                             ("children", Json.Arr []);
                           ])
                       symbols))
        in
        match id with Some id -> respond id result | None -> ())
    | Some "textDocument/references" -> (
        let result =
          match context_for params with
          | None -> Json.Null
          | Some (_uri, text, lines, line_number, byte_offset, index, ancestors, locals) ->
              let line =
                Option.value ~default:""
                  (List.nth_opt lines line_number)
              in
              (match resolve_or_word index ancestors locals line byte_offset with
               | None -> Json.Null
               | Some sym ->
                   let include_declaration =
                     match obj_get "context" params with
                     | Some ctx -> (
                         match obj_get "includeDeclaration" ctx with
                         | Some (Json.Bool value) -> value
                         | _ -> true)
                     | None -> true
                   in
                   let occurrences = word_occurrences text sym.s_name in
                   let occurrences =
                     if include_declaration then occurrences
                     else
                       (match sym.s_span with
                        | None -> occurrences
                        | Some span ->
                            (* Declaration spans start at the `def`
                               keyword, before the name; exclude the
                               occurrence on the declaration line
                               whose name starts at or after it. *)
                            let dl, dc =
                              span_position_in lines span.start_pos
                            in
                            let removed = ref false in
                            List.filter
                              (fun (l, s, _) ->
                                if (not !removed) && l = dl && s >= dc then (
                                  removed := true;
                                  false)
                                else true)
                              occurrences)
                   in
                   Json.Arr
                     (List.map
                        (fun (l, s, e) ->
                          Json.Obj
                            [
                              ("uri", Json.Str _uri);
                              ("range", range_json l s l e);
                            ])
                        occurrences))
        in
        match id with Some id -> respond id result | None -> ())
    | Some "textDocument/rename" -> (
        let result =
          match context_for params with
          | None -> Json.Null
          | Some (uri, text, lines, line_number, byte_offset, index, ancestors, locals) ->
              let valid_new_name name =
                let length = String.length name in
                let first_ok =
                  length > 0
                  && (match name.[0] with
                      | 'a' .. 'z' | 'A' .. 'Z' | '_' -> true
                      | _ -> false)
                in
                let rest_ok =
                  let rec loop i =
                    i >= length
                    || (is_ident_char name.[i] && loop (i + 1))
                  in
                  loop 1
                in
                first_ok && rest_ok && not (Pia__Token.is_keyword name)
              in
              let line =
                Option.value ~default:""
                  (List.nth_opt lines line_number)
              in
              (match
                 ( Option.bind (obj_get "newName" params) as_string,
                   resolve_or_word index ancestors locals line byte_offset )
               with
               | Some new_name, Some sym when valid_new_name new_name ->
                   Json.Obj
                     [
                       ( "changes",
                         Json.Obj
                           [
                             ( uri,
                               Json.Arr
                                 (List.map
                                    (fun (l, s, e) ->
                                      Json.Obj
                                        [
                                          ("range", range_json l s l e);
                                          ("newText", Json.Str new_name);
                                        ])
                                    (word_occurrences text sym.s_name)) );
                           ] );
                     ]
               | _ -> Json.Null)
        in
        match id with Some id -> respond id result | None -> ())
    | Some "textDocument/codeAction" -> (
        let result =
          match document_uri params with
          | None -> Json.Null
          | Some uri -> (
              match document_text uri with
              | None -> Json.Null
              | Some text ->
                  let lines = String.split_on_char '\n' text in
                  let pos_of json =
                    match json with
                    | Some point ->
                        ( Option.value ~default:0
                            (Option.bind (obj_get "line" point) as_int),
                          Option.value ~default:0
                            (Option.bind (obj_get "character" point) as_int) )
                    | None -> (0, 0)
                  in
                  let range_of json =
                    match json with
                    | Some range ->
                        let sl, sc = pos_of (obj_get "start" range) in
                        let el, ec = pos_of (obj_get "end" range) in
                        Some (sl, sc, el, ec)
                    | None -> None
                  in
                  let context =
                    match obj_get "context" params with
                    | Some ctx -> ctx
                    | None -> Json.Obj []
                  in
                  let diagnostic_ranges =
                    match obj_get "diagnostics" context with
                    | Some (Json.Arr diagnostics) ->
                        List.filter_map
                          (fun d -> range_of (obj_get "range" d))
                          diagnostics
                    | _ -> []
                  in
                  let ranges =
                    (match range_of (obj_get "range" params) with
                     | Some range -> [ range ]
                     | None -> [])
                    @ diagnostic_ranges
                  in
                  let only_kinds =
                    match obj_get "only" context with
                    | Some (Json.Arr kinds) ->
                        List.filter_map as_string kinds
                    | _ -> []
                  in
                  let kind_offered kind =
                    only_kinds = []
                    || List.exists
                         (fun wanted ->
                           String.equal wanted kind
                           || String.starts_with ~prefix:(wanted ^ ".") kind)
                         only_kinds
                  in
                  let overlaps (line, start_c, end_c) (sl, sc, el, ec) =
                    (line, start_c) < (el, ec) && (line, end_c) > (sl, sc)
                  in
                  let intersects occurrence =
                    List.exists (overlaps occurrence) ranges
                  in
                  let edit_json range new_text =
                    Json.Obj
                      [ ("range", range); ("newText", Json.Str new_text) ]
                  in
                  let action_json title kind edits =
                    Json.Obj
                      [
                        ("title", Json.Str title);
                        ("kind", Json.Str kind);
                        ( "edit",
                          Json.Obj
                            [
                              ( "changes",
                                Json.Obj [ (uri, Json.Arr edits) ] );
                            ] );
                      ]
                  in
                  (* --- quickfix: remove unused import --- *)
                  let binding_of item =
                    match
                      List.filter (( <> ) "")
                        (String.split_on_char ' ' item)
                    with
                    | [] -> item
                    | tokens -> List.hd (List.rev tokens)
                  in
                  let parse_import line =
                    let trimmed = String.trim line in
                    if String.starts_with ~prefix:"from " trimmed then
                      match
                        List.filter (( <> ) "")
                          (String.split_on_char ' ' trimmed)
                      with
                      | "from" :: module_name :: "import" :: rest ->
                          let rest_text = String.concat " " rest in
                          let rest_text =
                            let rec find_comment index =
                              if index + 1 >= String.length rest_text then
                                None
                              else if
                                rest_text.[index] = '-'
                                && rest_text.[index + 1] = '-'
                              then Some index
                              else find_comment (index + 1)
                            in
                            match find_comment 0 with
                            | Some cut -> String.sub rest_text 0 cut
                            | None -> rest_text
                          in
                          let items =
                            List.filter (( <> ) "")
                              (List.map String.trim
                                 (String.split_on_char ',' rest_text))
                          in
                          Some (module_name, items)
                      | _ -> None
                    else None
                  in
                  let unused_actions =
                    List.fold_left
                      (fun actions (line_no, line) ->
                        match parse_import line with
                        | None -> actions
                        | Some (module_name, items) ->
                            let indent_len =
                              let rec scan index =
                                if
                                  index < String.length line
                                  && (line.[index] = ' '
                                      || line.[index] = '\t')
                                then scan (index + 1)
                                else index
                              in
                              scan 0
                            in
                            let indent = String.sub line 0 indent_len in
                            List.fold_left
                              (fun actions item ->
                                let binding = binding_of item in
                                let occurrences =
                                  word_occurrences text binding
                                in
                                if List.length occurrences > 1 then actions
                                else
                                  match
                                    List.find_opt
                                      (fun (l, _, _) -> l = line_no)
                                      occurrences
                                  with
                                  | None -> actions
                                  | Some occurrence ->
                                      if not (intersects occurrence) then
                                        actions
                                      else
                                        let remaining =
                                          let rec drop_first = function
                                            | [] -> []
                                            | x :: rest when x = item ->
                                                rest
                                            | x :: rest ->
                                                x :: drop_first rest
                                          in
                                          drop_first items
                                        in
                                        let edit =
                                          if remaining = [] then begin
                                            let end_line, end_char =
                                              if
                                                line_no + 1
                                                < List.length lines
                                              then (line_no + 1, 0)
                                              else
                                                ( line_no,
                                                  utf16_of_byte_offset
                                                    line
                                                    (String.length line) )
                                            in
                                            edit_json
                                              (range_json line_no 0
                                                 end_line end_char)
                                              ""
                                          end
                                          else
                                            edit_json
                                              (range_json line_no 0
                                                 line_no
                                                 (utf16_of_byte_offset
                                                    line
                                                    (String.length line)))
                                              (indent ^ "from " ^ module_name
                                             ^ " import "
                                             ^ String.concat ", " remaining)
                                        in
                                        action_json
                                          ("Remove unused import `" ^ binding
                                         ^ "`")
                                          "quickfix" [ edit ]
                                        :: actions)
                              actions items)
                      [] (List.mapi (fun i l -> (i, l)) lines)
                  in
                  let unused_actions =
                    if kind_offered "quickfix" then List.rev unused_actions
                    else []
                  in
                  (* --- source action: format document --- *)
                  let formatted = Pia.Pia_format.format_source text in
                  let format_actions =
                    if kind_offered "source.format" && formatted <> text then
                      let last_line = max 0 (List.length lines - 1) in
                      let last_text =
                        Option.value ~default:""
                          (List.nth_opt lines last_line)
                      in
                      [
                        action_json "Format document" "source.format"
                          [
                            edit_json
                              (range_json 0 0 last_line
                                 (utf16_of_byte_offset last_text
                                    (String.length last_text)))
                              formatted;
                          ];
                      ]
                    else []
                  in
                  Json.Arr (unused_actions @ format_actions))
        in
        match id with Some id -> respond id result | None -> ())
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
