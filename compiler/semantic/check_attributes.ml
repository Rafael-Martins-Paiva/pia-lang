type trust_clause =
  | TSigned of string
  | THash of string
  | TRequireSigned of string option
  | TRejectIfUnsigned
  | TRoot of string
  | TAllow of string

let trust_clause_name = function
  | TSigned _ -> "signed"
  | THash _ -> "hash"
  | TRequireSigned _ -> "require_signed"
  | TRejectIfUnsigned -> "reject_if_unsigned"
  | TRoot _ -> "root"
  | TAllow _ -> "allow"

let known_caps =
  [
    "fs";
    "net";
    "rng";
    "db";
    "env";
    "stdio";
    "time";
    "plugin";
    "crypto";
    "process";
    "unsafe";
    "root_capability";
  ]

let known_effects =
  [
    "pure";
    "io";
    "fs";
    "net";
    "crypto";
    "process";
    "rng";
    "env";
    "stdio";
    "time";
    "fail";
    "async";
    "spawn";
    "unsafe";
  ]

let known_policies =
  [
    "no_expose_all";
    "no_expose_all_in_release";
    "require_trusted_imports";
    "no_ambient_capabilities";
    "no_dynamic_eval";
    "no_unchecked_deserialization";
    "no_public_secret";
    "no_tenant_leak";
    "explicit_declassify";
    "explicit_unsafe";
    "explicit_migration";
  ]

let known_confirmations = [ "dev_only"; "legacy"; "migration" ]

let attribute name (attributes : Ast.attribute list) =
  List.find_opt
    (fun (attribute : Ast.attribute) -> attribute.name = name)
    attributes

let attribute_payload name attributes =
  match attribute name attributes with
  | None -> []
  | Some (attribute : Ast.attribute) -> attribute.payload

let has_attribute name attributes = Option.is_some (attribute name attributes)

let check_duplicate_attributes (attributes : Ast.attribute list) =
  let rec scan seen = function
    | [] -> ()
    | (attribute : Ast.attribute) :: rest ->
        if List.mem attribute.name seen then
          Check_error.fail ~code:"E_PARSE_DUPLICATE_ATTRIBUTE"
            ~message:("duplicate attribute `" ^ attribute.name ^ "`")
            ?span:attribute.span ();
        scan (attribute.name :: seen) rest
  in
  scan [] attributes

let check_unknown_attributes ~item_attributes (attributes : Ast.attribute list)
    =
  let allowed_module =
    [
      "expose"; "cap"; "effect"; "trust"; "policy"; "confirm"; "data"; "derive";
    ]
  in
  let allowed_item =
    [
      "cap"; "effect"; "trust"; "data"; "confirm"; "derive"; "extern";
      "linear"; "async";
    ]
  in
  let allowed = if item_attributes then allowed_item else allowed_module in
  check_duplicate_attributes attributes;
  List.iter
    (fun (attribute : Ast.attribute) ->
      if not (List.mem attribute.name allowed) then
        Check_error.fail ~code:"E_PARSE_UNKNOWN_ATTRIBUTE"
          ~message:("unknown attribute `" ^ attribute.name ^ "`")
          ?span:attribute.span ())
    attributes

let check_values allowed value kind ?span () =
  match List.find_opt (fun item -> not (List.mem item allowed)) value with
  | None -> ()
  | Some item ->
      Check_error.fail ~code:"E_PARSE_UNKNOWN_ATTRIBUTE"
        ~message:
          ("unknown " ^ kind ^ " `" ^ item ^ "`; known: "
         ^ String.concat ", " allowed)
        ?span ()

let caps_of attributes name =
  match attribute name attributes with
  | None -> None
  | Some attribute ->
      check_values known_caps attribute.payload "capability"
        ?span:attribute.span ();
      Some attribute.payload

let effects_of attributes name =
  match attribute name attributes with
  | None -> None
  | Some attribute ->
      check_values known_effects attribute.payload "effect" ?span:attribute.span
        ();
      if List.mem "pure" attribute.payload && List.length attribute.payload > 1
      then
        Check_error.fail ~code:"E_EFFECT_COMBINATION_INVALID"
          ~message:"`pure` cannot be combined with other effects"
          ?span:attribute.span ();
      if attribute.payload = [ "pure" ] then Some [] else Some attribute.payload

let quoted_after keyword raw =
  let keyword_length = String.length keyword in
  if
    String.length raw < keyword_length + 1
    || String.sub raw 0 keyword_length <> keyword
  then None
  else
    let rest =
      String.trim
        (String.sub raw keyword_length (String.length raw - keyword_length))
    in
    if String.length rest >= 2 && rest.[0] = '"' then
      match String.index_from_opt rest 1 '"' with
      | None ->
          Check_error.fail ~code:"E_PARSE_BAD_TRUST_CLAUSE"
            ~message:"unterminated quoted string in trust clause" ()
      | Some close ->
          let value = String.sub rest 1 (close - 1) in
          let remainder =
            String.trim
              (String.sub rest (close + 1) (String.length rest - close - 1))
          in
          Some (value, remainder)
    else None

let valid_hash_value value =
  (* A declared hash pin must at least *look* like a sha256 digest; a
     malformed pin would silently never match a real source hash. *)
  let hex =
    if String.starts_with ~prefix:"sha256:" value then
      String.sub value 7 (String.length value - 7)
    else value
  in
  String.length hex = 64
  && String.for_all
       (fun c -> (c >= '0' && c <= '9') || (c >= 'a' && c <= 'f'))
       hex

let quoted_required keyword raw =
  match quoted_after keyword raw with
  | Some (value, remainder) ->
      if remainder <> "" then
        Check_error.fail ~code:"E_PARSE_BAD_TRUST_CLAUSE"
          ~message:("unexpected trailing trust clause `" ^ remainder ^ "`")
          ();
      if value = "" then
        Check_error.fail ~code:"E_PARSE_BAD_TRUST_CLAUSE"
          ~message:("empty value in trust clause `" ^ keyword ^ "`") ();
      if keyword = "hash" && not (valid_hash_value value) then
        Check_error.fail ~code:"E_PARSE_BAD_TRUST_CLAUSE"
          ~message:
            "hash clause must be a sha256 digest (`sha256:<64 hex>` or \
             `<64 hex>`)"
          ();
      value
  | None ->
      Check_error.fail ~code:"E_PARSE_BAD_TRUST_CLAUSE"
        ~message:("expected `" ^ keyword ^ " \"...\"`, got `" ^ raw ^ "`")
        ()

let parse_trust_clause raw =
  let raw = String.trim raw in
  if raw = "require signed" then [ TRequireSigned None ]
  else if String.starts_with ~prefix:"require signed by " raw then
    let rest = String.trim (String.sub raw 17 (String.length raw - 17)) in
    if String.length rest >= 2 && rest.[0] = '"' then (
      match String.index_from_opt rest 1 '"' with
      | None ->
          Check_error.fail ~code:"E_PARSE_BAD_TRUST_CLAUSE"
            ~message:"unterminated quoted key" ()
      | Some close ->
          let remainder =
            String.trim
              (String.sub rest (close + 1) (String.length rest - close - 1))
          in
          if remainder <> "" then
            Check_error.fail ~code:"E_PARSE_BAD_TRUST_CLAUSE"
              ~message:"unexpected trailing trust clause" ();
          let key = String.sub rest 1 (close - 1) in
          if key = "" then
            Check_error.fail ~code:"E_PARSE_BAD_TRUST_CLAUSE"
              ~message:"empty key in `require signed by` clause" ();
          [ TRequireSigned (Some key) ])
    else
      Check_error.fail ~code:"E_PARSE_BAD_TRUST_CLAUSE"
        ~message:"expected `require signed by \"key\"`" ()
  else if raw = "reject if unsigned" then [ TRejectIfUnsigned ]
  else if String.starts_with ~prefix:"signed " raw then
    [ TSigned (quoted_required "signed" raw) ]
  else if String.starts_with ~prefix:"hash " raw then
    [ THash (quoted_required "hash" raw) ]
  else if String.starts_with ~prefix:"root " raw then
    [ TRoot (quoted_required "root" raw) ]
  else if String.starts_with ~prefix:"allow " raw then
    [ TAllow (quoted_required "allow" raw) ]
  else
    Check_error.fail ~code:"E_PARSE_BAD_TRUST_CLAUSE"
      ~message:("unknown trust clause `" ^ raw ^ "`")
      ()

let trust_of attributes name =
  match attribute name attributes with
  | None -> []
  | Some attribute -> List.concat_map parse_trust_clause attribute.payload

let secret_of attributes name =
  match attribute name attributes with
  | None -> false
  | Some attribute ->
      check_values
        [ "secret"; "public"; "trusted"; "untrusted"; "tenant" ]
        attribute.payload "data label" ?span:attribute.span ();
      List.mem "secret" attribute.payload

let validate_confirm attributes =
  match attribute "confirm" attributes with
  | None -> []
  | Some attribute ->
      check_values known_confirmations attribute.payload "confirmation"
        ?span:attribute.span ();
      attribute.payload

let validate_policy attributes =
  match attribute "policy" attributes with
  | None -> []
  | Some attribute ->
      check_values known_policies attribute.payload "policy"
        ?span:attribute.span ();
      attribute.payload

let validate_derive attributes =
  match attribute "derive" attributes with
  | None -> ()
  | Some attribute ->
      check_values [ "eq"; "show" ] attribute.payload "derive"
        ?span:attribute.span ();
      ()
