(* Reconstruct a synthetic Ast.module_ from a generated .piai contract so
   the checker can typecheck importers against the contract alone
   (separate compilation, check-only). Schema 0.1 limitations: exceptions
   and traits are not rendered as exposed items and cannot be reconstructed;
   default *values* are not rendered (only has_default flags), so synthetic
   defaults are generated for primitive types and omitted otherwise;
   function bodies are absent, so the driver rejects builds that would need
   contract-only modules. *)

exception Load_error of string

let fail message = raise (Load_error message)

let get_string_opt obj key =
  Option.bind (Json.get key obj) Json.as_string

let get_list_opt obj key =
  match Json.get key obj with Some (Json.Arr items) -> Some items | _ -> None

let get_bool_opt obj key =
  match Json.get key obj with Some (Json.Bool value) -> Some value | _ -> None

let string_list obj key =
  match get_list_opt obj key with
  | Some items -> List.filter_map Json.as_string items
  | None -> []

(* ---- rendered type parser ------------------------------------------- *)

type type_parser = { source : string; mutable index : int }

let parser_peek parser =
  if parser.index < String.length parser.source then
    Some parser.source.[parser.index]
  else None

let rec parser_skip_ws parser =
  match parser_peek parser with
  | Some (' ' | '\t') ->
      parser.index <- parser.index + 1;
      parser_skip_ws parser
  | _ -> ()

let parser_is_ident_char c =
  (c >= 'a' && c <= 'z')
  || (c >= 'A' && c <= 'Z')
  || (c >= '0' && c <= '9')
  || c = '_'

let parser_ident parser =
  parser_skip_ws parser;
  let start = parser.index in
  let rec scan () =
    match parser_peek parser with
    | Some c when parser_is_ident_char c ->
        parser.index <- parser.index + 1;
        scan ()
    | _ -> ()
  in
  scan ();
  if parser.index = start then fail "expected type name in contract type";
  String.sub parser.source start (parser.index - start)

let normalize_named ~module_name segments =
  let joined = String.concat "::" segments in
  let prefix = module_name ^ "::" in
  if String.starts_with ~prefix:prefix joined then
    String.sub joined (String.length prefix)
      (String.length joined - String.length prefix)
  else String.concat "." segments

let rec parse_rendered_type ~module_name parser =
  parser_skip_ws parser;
  match parser_peek parser with
  | Some '(' ->
      parser.index <- parser.index + 1;
      parser_skip_ws parser;
      let elements =
        match parser_peek parser with
        | Some ')' ->
            parser.index <- parser.index + 1;
            []
        | _ ->
            let rec elements acc =
              let element = parse_rendered_type ~module_name parser in
              parser_skip_ws parser;
              match parser_peek parser with
              | Some ',' ->
                  parser.index <- parser.index + 1;
                  elements (element :: acc)
              | Some ')' ->
                  parser.index <- parser.index + 1;
                  List.rev (element :: acc)
              | _ -> fail "expected `,` or `)` in contract type"
            in
            elements []
      in
      parser_skip_ws parser;
      if parser_peek parser = Some '-' then (
        (* function type: `(params) -> ret` *)
        if
          parser.index + 1 >= String.length parser.source
          || parser.source.[parser.index + 1] <> '>'
        then fail "malformed arrow in contract type";
        parser.index <- parser.index + 2;
        let return_type = parse_rendered_type ~module_name parser in
        Ast.FunctionOf (elements, return_type))
      else (
        match elements with
        | [] -> Ast.Unit
        | [ single ] -> single
        | _ -> Ast.TupleOf elements)
  | Some _ ->
      let segments =
        let first = parser_ident parser in
        let rec more acc =
          parser_skip_ws parser;
          if
            parser.index + 1 < String.length parser.source
            && parser.source.[parser.index] = ':'
            && parser.source.[parser.index + 1] = ':'
          then (
            parser.index <- parser.index + 2;
            more (parser_ident parser :: acc))
          else if parser_peek parser = Some '.' then (
            parser.index <- parser.index + 1;
            more (parser_ident parser :: acc))
          else List.rev acc
        in
        more [ first ]
      in
      parser_skip_ws parser;
      let type_args =
        match parser_peek parser with
        | Some '[' ->
            parser.index <- parser.index + 1;
            let rec args acc =
              let arg = parse_rendered_type ~module_name parser in
              parser_skip_ws parser;
              match parser_peek parser with
              | Some ',' ->
                  parser.index <- parser.index + 1;
                  args (arg :: acc)
              | Some ']' ->
                  parser.index <- parser.index + 1;
                  List.rev (arg :: acc)
              | _ -> fail "expected `,` or `]` in contract type"
            in
            Some (args [])
        | _ -> None
      in
      let base = normalize_named ~module_name segments in
      let plain =
        match (segments, type_args) with
        | [ "unit" ], None -> Ast.Unit
        | [ "bool" ], None -> Ast.Bool
        | [ "int" ], None -> Ast.Int
        | [ "float" ], None -> Ast.Float
        | [ "str" ], None -> Ast.Str
        | [ "bytes" ], None -> Ast.Bytes
        | [ "list" ], Some [ element ] -> Ast.ListOf element
        | [ "option" ], Some [ element ] -> Ast.OptionOf element
        | [ "result" ], Some [ ok; error ] -> Ast.ResultOf (ok, error)
        | _, Some arguments -> Ast.Apply (base, arguments)
        | _, None -> Ast.Named base
      in
      parser_skip_ws parser;
      if parser_peek parser = Some '-' then (
        if
          parser.index + 1 >= String.length parser.source
          || parser.source.[parser.index + 1] <> '>'
        then fail "malformed arrow in contract type";
        parser.index <- parser.index + 2;
        Ast.FunctionOf ([ plain ], parse_rendered_type ~module_name parser))
      else plain
  | None -> fail "unexpected end of contract type"

let parse_type_string ~module_name source =
  let parser = { source; index = 0 } in
  let parsed = parse_rendered_type ~module_name parser in
  parser_skip_ws parser;
  if parser.index <> String.length source then
    fail ("trailing characters in contract type `" ^ source ^ "`");
  parsed

let parse_return_type ~module_name signature =
  match parse_type_string ~module_name signature with
  | Ast.FunctionOf (_, return_type) -> return_type
  | _ ->
      fail
        ("unsupported function signature in contract: `" ^ signature ^ "`")

(* ---- synthetic defaults for primitive types -------------------------- *)

let rec default_for_type = function
  | Ast.Unit -> Some (Ast.Literal Ast.UnitLiteral)
  | Ast.Bool -> Some (Ast.Literal (Ast.BoolLiteral false))
  | Ast.Int -> Some (Ast.Literal (Ast.IntLiteral "0"))
  | Ast.Float -> Some (Ast.Literal (Ast.FloatLiteral "0.0"))
  | Ast.Str -> Some (Ast.Literal (Ast.StringLiteral ""))
  | Ast.Bytes -> Some (Ast.Literal (Ast.BytesLiteral ""))
  | Ast.ListOf _ -> Some (Ast.List [])
  | Ast.OptionOf _ -> Some (Ast.Variable "None")
  | Ast.TupleOf elements ->
      let defaults = List.map default_for_type elements in
      if List.for_all Option.is_some defaults then
        Some (Ast.Tuple (List.map Option.get defaults))
      else None
  | Ast.ResultOf (ok, _) -> (
      match default_for_type ok with
      | Some value ->
          Some
            (Ast.Call
               ( Ast.Constructor "Ok",
                 [ { Ast.name = None; value } ] ))
      | None -> None)
  | _ -> None

(* ---- item synthesis --------------------------------------------------- *)

let attribute ~name ~payload = { Ast.name; payload; span = None }

let list_attribute kind payload =
  match payload with [] -> [] | _ -> [ attribute ~name:kind ~payload ]

let parse_constraints ~module_name obj =
  match get_list_opt obj "type_param_constraints" with
  | None -> ([], [])
  | Some entries ->
      let simple = ref [] in
      let with_args = ref [] in
      List.iter
        (fun entry ->
          match
            ( get_string_opt entry "name",
              get_list_opt entry "constraints" )
          with
          | Some param, Some constraints ->
              List.iter
                (fun constraint_json ->
                  match Json.as_string constraint_json with
                  | Some text ->
                      if String.contains text '[' then
                        match parse_type_string ~module_name text with
                        | Ast.Apply (trait_name, args) ->
                            with_args :=
                              (param, trait_name, args) :: !with_args
                        | Ast.Named trait_name ->
                            simple :=
                              (param, [ trait_name ]) :: !simple
                        | _ -> ()
                      else simple := (param, [ text ]) :: !simple
                  | None -> ())
                constraints
          | _ -> ())
        entries;
      (List.rev !simple, List.rev !with_args)

let field_of_json ~module_name ~with_default obj =
  match (get_string_opt obj "name", get_string_opt obj "type") with
  | Some name, Some type_text ->
      let type_expr = parse_type_string ~module_name type_text in
      let has_default =
        match get_bool_opt obj "has_default" with
        | Some value -> value
        | None -> false
      in
      Some
        ({
           Ast.name;
           type_expr;
           default =
             (if with_default && has_default then
                default_for_type type_expr
              else None);
           span = None;
         }
          : Ast.field)
  | _ -> None

let is_positional_name name =
  String.starts_with ~prefix:"arg" name
  && String.length name > 3
  && String.for_all
       (fun c -> c >= '0' && c <= '9')
       (String.sub name 3 (String.length name - 3))

let item_of_json ~module_name obj =
  match get_string_opt obj "kind" with
  | Some "record" -> (
      match get_string_opt obj "name" with
      | Some name ->
          let fields =
            match get_list_opt obj "fields" with
            | Some fields ->
                List.filter_map
                  (field_of_json ~module_name ~with_default:true)
                  fields
            | None -> []
          in
          Some
            (Ast.Record
               {
                 Ast.name;
                 type_params = string_list obj "type_params";
                 attributes = [];
                 fields;
                 span = None;
               })
      | None -> None)
  | Some "enum" -> (
      match get_string_opt obj "name" with
      | Some name ->
          let cases =
            match get_list_opt obj "constructors" with
            | Some constructors ->
                List.filter_map
                  (fun constructor ->
                    match get_string_opt constructor "name" with
                    | None -> None
                    | Some case_name ->
                        let params =
                          match get_list_opt constructor "params" with
                          | Some params -> params
                          | None -> []
                        in
                        let payload =
                          List.filter_map
                            (fun param ->
                              match get_string_opt param "type" with
                              | Some type_text ->
                                  Some
                                    (parse_type_string ~module_name type_text)
                              | None -> None)
                            params
                        in
                        let names =
                          List.filter_map
                            (fun param -> get_string_opt param "name")
                            params
                        in
                        let payload_names =
                          if
                            names <> []
                            && List.for_all is_positional_name names
                          then []
                          else if List.length names = List.length payload then
                            names
                          else []
                        in
                        Some
                          {
                            Ast.name = case_name;
                            payload;
                            payload_names;
                            span = None;
                          })
                  constructors
            | None -> []
          in
          Some
            (Ast.Enum
               {
                 Ast.name;
                 type_params = string_list obj "type_params";
                 attributes = [];
                 cases;
                 span = None;
               })
      | None -> None)
  | Some "opaque" -> (
      match get_string_opt obj "name" with
      | Some name ->
          Some
            (Ast.Opaque
               {
                 Ast.name;
                 type_params = string_list obj "type_params";
                 attributes = [];
                 fields = [];
                 span = None;
               })
      | None -> None)
  | Some "function" -> (
      match
        ( get_string_opt obj "name",
          get_string_opt obj "type_signature" )
      with
      | Some name, Some signature ->
          let simple_constraints, constraint_args =
            parse_constraints ~module_name obj
          in
          let params =
            match get_list_opt obj "params" with
            | Some params ->
                List.filter_map
                  (fun param ->
                    match
                      ( get_string_opt param "name",
                        get_string_opt param "type" )
                    with
                    | Some param_name, Some type_text ->
                        let type_expr =
                          parse_type_string ~module_name type_text
                        in
                        let has_default =
                          match get_bool_opt param "has_default" with
                          | Some value -> value
                          | None -> false
                        in
                        Some
                          ({
                             Ast.name = param_name;
                             type_expr;
                             default =
                               (if has_default then
                                  default_for_type type_expr
                                else None);
                             span = None;
                           }
                            : Ast.parameter)
                    | _ -> None)
                  params
            | None -> []
          in
          let data_attributes =
            match Json.get "data" obj with
            | Some data
              when List.mem "secret" (string_list data "output") ->
                list_attribute "data" [ "secret" ]
            | _ -> []
          in
          Some
            (Ast.Function
               {
                 Ast.name;
                 type_params = string_list obj "type_params";
                 type_param_constraints = simple_constraints;
                 type_param_constraint_args = constraint_args;
                 params;
                 return_type =
                   Some (parse_return_type ~module_name signature);
                 attributes =
                   list_attribute "cap"
                     (string_list obj "required_cap")
                   @ list_attribute "effect"
                       (string_list obj "effects")
                   @ data_attributes;
                 body = [];
                 span = None;
               })
      | _ -> None)
  | Some "value" -> (
      match
        ( get_string_opt obj "name",
          get_string_opt obj "type_signature" )
      with
      | Some name, Some signature -> (
          let type_expr = parse_type_string ~module_name signature in
          match default_for_type type_expr with
          | Some value ->
              Some
                (Ast.Value
                   {
                     Ast.name;
                     type_expr = Some type_expr;
                     value;
                     attributes = [];
                     span = None;
                   })
          | None -> None)
      | _ -> None)
  | _ -> None

let load ~contents =
  let contract =
    try Json.parse contents with Json.Parse_error message ->
      fail ("invalid .piai contract: " ^ message)
  in
  (match get_string_opt contract "schema_version" with
  | Some "0.1" -> ()
  | Some other ->
      fail ("unsupported .piai schema_version `" ^ other ^ "` (expected 0.1)")
   | None -> fail "missing schema_version in .piai contract");
  let module_object =
    match Json.get "module" contract with
    | Some module_object -> module_object
    | None -> fail "missing module object in .piai contract"
  in
  let module_name =
    match get_string_opt module_object "name" with
    | Some name -> name
    | None -> fail "missing module name in .piai contract"
  in
  let items =
    match get_list_opt contract "exposed_items" with
    | Some items ->
        List.filter_map (item_of_json ~module_name) items
    | None -> fail "missing exposed_items in .piai contract"
  in
  let expose_payload = string_list contract "expose_list" in
  let module_ =
    {
      Ast.name = Some module_name;
      attributes =
        (match expose_payload with
        | [] -> []
        | _ -> [ attribute ~name:"expose" ~payload:expose_payload ])
        @ list_attribute "cap" (string_list contract "module_cap_ceiling")
        @ list_attribute "effect" (string_list contract "module_effects");
      items;
      span = None;
    }
  in
  (module_name, module_)

let load_file path =
  let contents =
    try
      let channel = open_in_bin path in
      Fun.protect
        ~finally:(fun () -> close_in_noerr channel)
        (fun () ->
          let length = in_channel_length channel in
          really_input_string channel length)
    with Sys_error message -> fail message
  in
  let module_name, module_ = load ~contents in
  (module_name, contents, module_)
