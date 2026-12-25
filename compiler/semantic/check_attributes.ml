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
    "spawn";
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
    "db";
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
    "allow_spawn_shared_mut";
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
      "expose";
      "cap";
      "effect";
      "privileges";
      "trust";
      "policy";
      "confirm";
      "data";
      "derive";
    ]
  in
  let allowed_item =
    [
      "cap";
      "effect";
      "privileges";
      "trust";
      "data";
      "confirm";
      "derive";
      "extern";
      "linear";
      "async";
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

(* ---- Granular privileges ----------------------------------------------
   `#[privileges(...)]` refines the flat `#[cap]`/`#[effect]` dimensions
   into named operations with bounded parameters, e.g.
   `filesystem.write(max_bytes=4096)`. Every catalog entry maps to at
   least one gated primitive (see the single primitive table in
   `security_checks.ml`), so a declared privilege is never inert
   decoration: it is checked against inferred usage, module ceilings,
   callers and contracts, and its bounds propagate transitively
   through declared callees. *)

type privilege_param_value =
  | PInt of int
  | PIntList of int list
  | PStrList of string list

type privilege = {
  priv_name : string;
  priv_params : (string * privilege_param_value) list;
}

type privilege_param_kind =
  | PrivIntParam of int (* inclusive minimum; [min_int] means any int *)
  | PrivIntListParam
  | PrivStrListParam

type privilege_spec = {
  spec_name : string;
  spec_cap : string;
  spec_effect : string;
  spec_params : (string * privilege_param_kind) list;
}

let spec name cap effect params =
  {
    spec_name = name;
    spec_cap = cap;
    spec_effect = effect;
    spec_params = params;
  }

let positive_int = PrivIntParam 1
let any_int = PrivIntParam min_int

let privilege_catalog =
  [
    spec "filesystem.read" "fs" "fs"
      [ ("max_bytes", positive_int); ("paths", PrivStrListParam) ];
    spec "filesystem.write" "fs" "fs"
      [ ("max_bytes", positive_int); ("paths", PrivStrListParam) ];
    spec "net.connect" "net" "net" [ ("hosts", PrivStrListParam) ];
    spec "net.listen" "net" "net"
      [ ("hosts", PrivStrListParam); ("ports", PrivIntListParam) ];
    spec "net.accept" "net" "net" [];
    spec "net.send" "net" "net" [ ("max_bytes", positive_int) ];
    spec "net.recv" "net" "net" [ ("max_bytes", positive_int) ];
    spec "net.close" "net" "net" [];
    spec "net.local_port" "net" "net" [];
    spec "net.udp" "net" "net"
      [ ("hosts", PrivStrListParam); ("max_bytes", positive_int) ];
    spec "net.timeout" "net" "net" [];
    spec "net.tls" "net" "net" [ ("max_bytes", positive_int) ];
    spec "env.read" "env" "env" [ ("names", PrivStrListParam) ];
    spec "stdio.print" "stdio" "stdio" [ ("max_bytes", positive_int) ];
    spec "stdio.read" "stdio" "stdio" [ ("max_bytes", positive_int) ];
    spec "time.read" "time" "time" [];
    spec "time.sleep" "time" "time" [];
    spec "rng.int" "rng" "rng" [ ("min", any_int); ("max", any_int) ];
    spec "rng.bytes" "rng" "rng" [ ("max_bytes", positive_int) ];
    spec "crypto.hash" "crypto" "crypto" [];
    spec "crypto.mac" "crypto" "crypto" [];
    spec "crypto.kdf" "crypto" "crypto" [ ("max_iterations", positive_int) ];
    spec "crypto.encrypt" "crypto" "crypto" [ ("max_bytes", positive_int) ];
    spec "crypto.decrypt" "crypto" "crypto" [ ("max_bytes", positive_int) ];
    spec "crypto.sign" "crypto" "crypto" [];
    spec "crypto.verify" "crypto" "crypto" [];
    spec "crypto.key_exchange" "crypto" "crypto" [];
    spec "process.exec" "process" "process" [ ("commands", PrivStrListParam) ];
    spec "db.execute" "db" "db" [];
    (* Native calls and external memory live only behind this privilege:
       `extern def` declarations must sit in a module declaring it, and
       the language exposes no raw pointer type — external memory is
       reachable solely through opaque handles owned by that module. *)
    spec "ffi.native" "unsafe" "unsafe" [];
  ]

let known_privileges = List.map (fun s -> s.spec_name) privilege_catalog

let privilege_spec_of name =
  List.find_opt (fun s -> s.spec_name = name) privilege_catalog

let privilege_domain name =
  match String.split_on_char '.' name with domain :: _ -> domain | [] -> ""

let domain_privileges domain =
  List.filter (fun s -> privilege_domain s.spec_name = domain) privilege_catalog

let privileges_for_cap cap =
  List.filter (fun s -> s.spec_cap = cap) privilege_catalog
  |> List.map (fun s -> { priv_name = s.spec_name; priv_params = [] })

exception Privilege_error of string * string

let priv_fail code message = raise (Privilege_error (code, message))

let escape_privilege_string value =
  let buffer = Buffer.create (String.length value + 2) in
  Buffer.add_char buffer '"';
  String.iter
    (fun c ->
      match c with
      | '"' -> Buffer.add_string buffer "\\\""
      | '\\' -> Buffer.add_string buffer "\\\\"
      | '\n' -> Buffer.add_string buffer "\\n"
      | '\t' -> Buffer.add_string buffer "\\t"
      | '\r' -> Buffer.add_string buffer "\\r"
      | c -> Buffer.add_char buffer c)
    value;
  Buffer.add_char buffer '"';
  Buffer.contents buffer

let privilege_param_value_string = function
  | PInt value -> string_of_int value
  | PIntList values ->
      "[" ^ String.concat ", " (List.map string_of_int values) ^ "]"
  | PStrList values ->
      "[" ^ String.concat ", " (List.map escape_privilege_string values) ^ "]"

let privilege_string privilege =
  match privilege.priv_params with
  | [] -> privilege.priv_name
  | params ->
      privilege.priv_name ^ "("
      ^ String.concat ", "
          (List.map
             (fun (name, value) ->
               name ^ "=" ^ privilege_param_value_string value)
             params)
      ^ ")"

let split_privilege_args raw =
  let length = String.length raw in
  let rec scan index in_string escape depth accumulated start =
    if index >= length then
      let last = String.trim (String.sub raw start (index - start)) in
      List.rev (if last = "" then accumulated else last :: accumulated)
    else
      let current = raw.[index] in
      if in_string then
        if escape then scan (index + 1) true false depth accumulated start
        else if current = '\\' then
          scan (index + 1) true true depth accumulated start
        else if current = '"' then
          scan (index + 1) false false depth accumulated start
        else scan (index + 1) true false depth accumulated start
      else if current = '"' then
        scan (index + 1) true false depth accumulated start
      else if current = '(' || current = '[' then
        scan (index + 1) false false (depth + 1) accumulated start
      else if current = ')' || current = ']' then
        scan (index + 1) false false (max 0 (depth - 1)) accumulated start
      else if current = ',' && depth = 0 then
        let piece = String.trim (String.sub raw start (index - start)) in
        scan (index + 1) false false depth
          (if piece = "" then accumulated else piece :: accumulated)
          (index + 1)
      else scan (index + 1) false false depth accumulated start
  in
  scan 0 false false 0 [] 0

let parse_privilege_quoted raw context =
  let raw = String.trim raw in
  if String.length raw < 2 || raw.[0] <> '"' then
    priv_fail "E_PRIVILEGE_PARAM"
      ("expected a quoted string for " ^ context ^ ", got `" ^ raw ^ "`");
  let buffer = Buffer.create (String.length raw) in
  let rec scan index =
    if index >= String.length raw then
      priv_fail "E_PRIVILEGE_PARAM" ("unterminated string in " ^ context);
    match raw.[index] with
    | '"' ->
        if index <> String.length raw - 1 then
          priv_fail "E_PRIVILEGE_PARAM"
            ("unexpected trailing characters in " ^ context);
        Buffer.contents buffer
    | '\\' ->
        if index + 1 >= String.length raw then
          priv_fail "E_PRIVILEGE_PARAM" ("unterminated escape in " ^ context);
        (match raw.[index + 1] with
        | 'n' -> Buffer.add_char buffer '\n'
        | 't' -> Buffer.add_char buffer '\t'
        | 'r' -> Buffer.add_char buffer '\r'
        | '0' -> Buffer.add_char buffer '\000'
        | c -> Buffer.add_char buffer c);
        scan (index + 2)
    | c ->
        Buffer.add_char buffer c;
        scan (index + 1)
  in
  scan 1

let parse_privilege_int raw context =
  let cleaned =
    String.trim raw |> String.split_on_char '_' |> String.concat ""
  in
  let digits =
    if String.length cleaned > 0 && cleaned.[0] = '-' then
      String.sub cleaned 1 (String.length cleaned - 1)
    else cleaned
  in
  if digits = "" || not (String.for_all (fun c -> c >= '0' && c <= '9') digits)
  then
    priv_fail "E_PRIVILEGE_PARAM"
      ("expected an integer for " ^ context ^ ", got `" ^ String.trim raw ^ "`");
  match int_of_string_opt cleaned with
  | Some value -> value
  | None ->
      priv_fail "E_PRIVILEGE_VALUE"
        ("integer out of range for " ^ context ^ ": `" ^ String.trim raw ^ "`")

let parse_privilege_value kind raw context =
  match kind with
  | PrivIntParam minimum ->
      let value = parse_privilege_int raw context in
      if value < minimum then
        priv_fail "E_PRIVILEGE_VALUE"
          (context ^ " must be >= " ^ string_of_int minimum ^ ", got "
         ^ string_of_int value);
      PInt value
  | PrivIntListParam ->
      let raw = String.trim raw in
      if
        String.length raw < 2
        || raw.[0] <> '['
        || raw.[String.length raw - 1] <> ']'
      then
        priv_fail "E_PRIVILEGE_PARAM"
          ("expected an int list for " ^ context ^ ", got `" ^ raw ^ "`");
      let inner = String.sub raw 1 (String.length raw - 2) in
      PIntList
        (List.map
           (fun item -> parse_privilege_int item context)
           (split_privilege_args inner))
  | PrivStrListParam ->
      let raw = String.trim raw in
      if
        String.length raw < 2
        || raw.[0] <> '['
        || raw.[String.length raw - 1] <> ']'
      then
        priv_fail "E_PRIVILEGE_PARAM"
          ("expected a string list for " ^ context ^ ", got `" ^ raw ^ "`");
      let inner = String.sub raw 1 (String.length raw - 2) in
      PStrList
        (List.map
           (fun item -> parse_privilege_quoted item context)
           (split_privilege_args inner))

let top_level_equals raw =
  let length = String.length raw in
  let rec scan index in_string escape depth =
    if index >= length then None
    else
      let current = raw.[index] in
      if in_string then
        if escape then scan (index + 1) true false depth
        else if current = '\\' then scan (index + 1) true true depth
        else if current = '"' then scan (index + 1) false false depth
        else scan (index + 1) true false depth
      else if current = '"' then scan (index + 1) true false depth
      else if current = '(' || current = '[' then
        scan (index + 1) false false (depth + 1)
      else if current = ')' || current = ']' then
        scan (index + 1) false false (max 0 (depth - 1))
      else if current = '=' && depth = 0 then Some index
      else scan (index + 1) false false depth
  in
  scan 0 false false 0

(* Path scopes for filesystem privileges: a scope is an exact relative
   path (`data/in.csv`) or a prefix scope (`data/**`, `**` alone). No
   absolute paths, no `..`/`.`/empty components, no wildcards other
   than a trailing `**` component — every scope is decidable. *)
let valid_path_scope scope =
  if scope = "" || String.starts_with ~prefix:"/" scope then false
  else
    let components = String.split_on_char '/' scope in
    let last = List.length components - 1 in
    let rec check_all index = function
      | [] -> true
      | component :: rest ->
          component <> "" && component <> "." && component <> ".."
          && ((not (String.contains component '*'))
             || (component = "**" && index = last))
          && check_all (index + 1) rest
    in
    check_all 0 components

let path_scope_is_prefix scope =
  scope = "**" || String.ends_with ~suffix:"/**" scope

let path_scope_base_components scope =
  let components = String.split_on_char '/' scope in
  let rec drop_last = function
    | [] -> []
    | [ _ ] -> []
    | head :: tail -> head :: drop_last tail
  in
  if scope = "**" then []
  else if path_scope_is_prefix scope then drop_last components
  else components

(* Lexically normalize a concrete path's components: `.` and empty
   components vanish, `..` pops the previous component. Returns
   [None] when the path is absolute or escapes the relative root
   (`..` with nothing to pop) — such a path is contained in no
   relative scope, not even `**`. This normalization is applied to
   the *required* side (literal arguments, scopes being narrowed),
   so `data/../secret` is compared as `secret`, never as `data/…`. *)
let normalize_path_components components =
  let pop = function [] -> None | _ :: rest -> Some rest in
  let rec fold accumulated = function
    | [] -> Some (List.rev accumulated)
    | "" :: rest | "." :: rest -> fold accumulated rest
    | ".." :: rest -> (
        match pop accumulated with
        | None -> None
        | Some popped -> fold popped rest)
    | component :: rest -> fold (component :: accumulated) rest
  in
  fold [] components

let normalize_relative_path path =
  if String.starts_with ~prefix:"/" path then None
  else normalize_path_components (String.split_on_char '/' path)

let path_scope_contains granted required =
  let required_components =
    if path_scope_is_prefix required then
      normalize_path_components (path_scope_base_components required)
    else normalize_relative_path required
  in
  match required_components with
  | None -> false
  | Some required_components -> (
      if path_scope_is_prefix granted then
        let prefix =
          match
            normalize_path_components (path_scope_base_components granted)
          with
          | Some components -> components
          | None -> path_scope_base_components granted
        in
        let rec matches prefix_components required_components =
          match prefix_components with
          | [] -> true
          | head :: rest -> (
              match required_components with
              | head' :: rest' when head = head' -> matches rest rest'
              | _ -> false)
        in
        matches prefix required_components
      else
        match normalize_relative_path granted with
        | Some granted_components -> granted_components = required_components
        | None -> false)

let path_in_scopes scopes path =
  List.exists (fun scope -> path_scope_contains scope path) scopes

let parse_privilege_entry raw =
  let raw = String.trim raw in
  if raw = "" then priv_fail "E_PRIVILEGE_PARAM" "empty privilege entry";
  let name, args_raw =
    match String.index_opt raw '(' with
    | None -> (raw, None)
    | Some open_paren ->
        if String.length raw = 0 || raw.[String.length raw - 1] <> ')' then
          priv_fail "E_PRIVILEGE_PARAM"
            ("malformed privilege `" ^ raw
           ^ "` (expected `name`, `name(value)` or `name(param=value)`)");
        ( String.trim (String.sub raw 0 open_paren),
          Some
            (String.sub raw (open_paren + 1)
               (String.length raw - open_paren - 2)) )
  in
  (* Legacy spelling of the native-call privilege; canonical name is
     `ffi.native`. *)
  let name = if name = "unsafe.ffi" then "ffi.native" else name in
  let has_suffix suffix =
    String.length name >= String.length suffix
    && String.sub name
         (String.length name - String.length suffix)
         (String.length suffix)
       = suffix
  in
  if has_suffix ".*" then (
    let domain = String.sub name 0 (String.length name - 2) in
    (match args_raw with
    | Some _ ->
        priv_fail "E_PRIVILEGE_PARAM"
          ("wildcard privilege `" ^ name ^ "` takes no parameters")
    | None -> ());
    let specs = domain_privileges domain in
    if specs = [] then
      priv_fail "E_PRIVILEGE_UNKNOWN"
        ("unknown privilege domain `" ^ domain ^ "`; known domains: "
        ^ String.concat ", "
            (List.sort_uniq String.compare
               (List.map
                  (fun s -> privilege_domain s.spec_name)
                  privilege_catalog)));
    List.map (fun s -> { priv_name = s.spec_name; priv_params = [] }) specs)
  else if not (String.contains name '.') then (
    let specs = domain_privileges name in
    if specs = [] then
      priv_fail "E_PRIVILEGE_UNKNOWN"
        ("unknown privilege `" ^ name ^ "`; known: "
        ^ String.concat ", " known_privileges
        ^ " (or a domain such as `filesystem.*`)");
    (match args_raw with
    | Some _ ->
        priv_fail "E_PRIVILEGE_PARAM"
          ("domain privilege `" ^ name ^ "` takes no parameters")
    | None -> ());
    List.map (fun s -> { priv_name = s.spec_name; priv_params = [] }) specs)
  else
    let spec =
      match privilege_spec_of name with
      | Some spec -> spec
      | None ->
          priv_fail "E_PRIVILEGE_UNKNOWN"
            ("unknown privilege `" ^ name ^ "`; known: "
            ^ String.concat ", " known_privileges
            ^ " (or a domain such as `filesystem.*`)")
    in
    let args =
      match args_raw with
      | None -> []
      | Some inner -> split_privilege_args inner
    in
    if args <> [] && spec.spec_params = [] then
      priv_fail "E_PRIVILEGE_PARAM"
        ("privilege `" ^ name ^ "` takes no parameters");
    let params = ref [] in
    let add_param param_name value_raw =
      if List.mem_assoc param_name !params then
        priv_fail "E_PRIVILEGE_PARAM"
          ("duplicate parameter `" ^ param_name ^ "` in privilege `" ^ name
         ^ "`");
      let kind =
        match List.assoc_opt param_name spec.spec_params with
        | Some kind -> kind
        | None ->
            priv_fail "E_PRIVILEGE_PARAM"
              (("unknown parameter `" ^ param_name ^ "` for privilege `" ^ name
              ^ "`; known: ")
              ^ String.concat ", " (List.map fst spec.spec_params))
      in
      params :=
        ( param_name,
          parse_privilege_value kind value_raw
            ("`" ^ name ^ "(" ^ param_name ^ ")`") )
        :: !params
    in
    List.iter
      (fun arg ->
        match top_level_equals arg with
        | Some equals ->
            let param_name = String.trim (String.sub arg 0 equals) in
            let value_raw =
              String.sub arg (equals + 1) (String.length arg - equals - 1)
            in
            add_param param_name value_raw
        | None ->
            priv_fail "E_PRIVILEGE_PARAM"
              ("privilege `" ^ name ^ "` parameters are named; use `" ^ name
             ^ "("
              ^ String.concat ", " (List.map fst spec.spec_params)
              ^ "=...)`"))
      args;
    let params = List.rev !params in
    (if name = "rng.int" then
       let lo =
         match List.assoc_opt "min" params with
         | Some (PInt v) -> Some v
         | _ -> None
       in
       let hi =
         match List.assoc_opt "max" params with
         | Some (PInt v) -> Some v
         | _ -> None
       in
       match (lo, hi) with
       | Some lo, Some hi when lo > hi ->
           priv_fail "E_PRIVILEGE_VALUE" "`rng.int(min=...)` must be <= `max`"
       | _ -> ());
    (if name = "filesystem.read" || name = "filesystem.write" then
       match List.assoc_opt "paths" params with
       | Some (PStrList scopes) ->
           List.iter
             (fun scope ->
               if not (valid_path_scope scope) then
                 priv_fail "E_PRIVILEGE_VALUE"
                   ("invalid path scope `" ^ scope ^ "` in `" ^ name
                  ^ "(paths=[...])`; scopes are exact relative paths or \
                     `prefix/**`, without `..`, absolute prefixes or wildcards \
                     other than a trailing `**`"))
             scopes
       | _ -> ());
    [ { priv_name = name; priv_params = params } ]

let privileges_of attributes =
  match attribute "privileges" attributes with
  | None -> None
  | Some attribute -> (
      try
        let entries = List.concat_map parse_privilege_entry attribute.payload in
        let rec check_duplicates seen = function
          | [] -> ()
          | privilege :: rest ->
              if List.mem privilege.priv_name seen then
                priv_fail "E_PRIVILEGE_DUPLICATE"
                  ("duplicate privilege `" ^ privilege.priv_name
                 ^ "`; merge its parameters into one entry");
              check_duplicates (privilege.priv_name :: seen) rest
        in
        check_duplicates [] entries;
        Some entries
      with Privilege_error (code, message) ->
        Check_error.fail ~code ~message ?span:attribute.span ())

let privileges_of_string_opt raw =
  try Some (parse_privilege_entry raw) with Privilege_error _ -> None

let sort_privileges privileges =
  List.sort (fun a b -> String.compare a.priv_name b.priv_name) privileges

let privilege_param_covers ~priv_name ~param_name granted required =
  match (granted, required) with
  | PInt g, PInt r -> r <= g
  | PIntList g, PIntList r -> List.for_all (fun v -> List.mem v g) r
  | PStrList g, PStrList r
    when param_name = "paths"
         && (priv_name = "filesystem.read" || priv_name = "filesystem.write") ->
      List.for_all
        (fun req -> List.exists (fun scope -> path_scope_contains scope req) g)
        r
  | PStrList g, PStrList r -> List.for_all (fun v -> List.mem v g) r
  | _ -> false

(* Caller check: every parameter the callee requires must be covered by
   the caller; a parameter absent from the granted entry is unbounded
   and covers any required bound, and extra granted parameters (the
   caller's own tighter declaration) do not constrain the call. *)
let call_missing required granted =
  List.filter
    (fun req ->
      match List.find_opt (fun p -> p.priv_name = req.priv_name) granted with
      | None -> true
      | Some g ->
          List.exists
            (fun (param_name, required_value) ->
              match List.assoc_opt param_name g.priv_params with
              | None -> false
              | Some granted_value ->
                  not
                    (privilege_param_covers ~priv_name:req.priv_name ~param_name
                       granted_value required_value))
            req.priv_params)
    required

(* Narrowing check for declarations: [required] must fit inside
   [granted] (module ceiling, ancestor module, or contract grant).
   Unlike the caller check, a bound present in the ceiling but absent
   in the declaration makes the declaration less restrictive, so the
   declaration is rejected. Entries the declaration omits entirely
   simply inherit the ceiling. *)
let narrowing_ok required granted =
  List.for_all
    (fun req ->
      match List.find_opt (fun p -> p.priv_name = req.priv_name) granted with
      | None -> false
      | Some g ->
          List.for_all
            (fun (param_name, granted_value) ->
              match List.assoc_opt param_name req.priv_params with
              | None -> false
              | Some required_value ->
                  privilege_param_covers ~priv_name:req.priv_name ~param_name
                    granted_value required_value)
            g.priv_params
          && List.for_all
               (fun (param_name, required_value) ->
                 match List.assoc_opt param_name g.priv_params with
                 | None -> true
                 | Some granted_value ->
                     privilege_param_covers ~priv_name:req.priv_name ~param_name
                       granted_value required_value)
               req.priv_params)
    required

let privilege_names_subset required granted =
  List.for_all
    (fun req -> List.exists (fun p -> p.priv_name = req.priv_name) granted)
    required

let merge_privilege_param_values left right =
  match (left, right) with
  | PInt a, PInt b -> Some (PInt (max a b))
  | PIntList a, PIntList b -> Some (PIntList (List.sort_uniq compare (a @ b)))
  | PStrList a, PStrList b ->
      Some (PStrList (List.sort_uniq String.compare (a @ b)))
  | _ -> None

(* Grant merge (declared caller privileges ∪ `with` caps): a parameter
   present on only one side is dropped, i.e. the unbounded side wins.
   This is the documented `with` escape hatch; it must NOT be used to
   accumulate inferred requirements — see below. *)
let merge_privileges left right =
  let merged =
    List.fold_left
      (fun accumulated privilege ->
        match
          List.find_opt (fun p -> p.priv_name = privilege.priv_name) accumulated
        with
        | None -> accumulated @ [ privilege ]
        | Some _ ->
            List.map
              (fun p ->
                if p.priv_name <> privilege.priv_name then p
                else
                  {
                    p with
                    priv_params =
                      List.filter_map
                        (fun (param_name, value) ->
                          match
                            List.assoc_opt param_name privilege.priv_params
                          with
                          | None -> None
                          | Some other ->
                              Option.map
                                (fun merged_value -> (param_name, merged_value))
                                (merge_privilege_param_values value other))
                        p.priv_params;
                  })
              accumulated)
      left right
  in
  sort_privileges merged

(* Requirement merge (union of what call sites actually need):
   a parameter present on either side is kept — for [PInt] the larger
   bound (a caller must cover every callee), for lists the union.
   Used by transitive inference so bounds declared by a callee
   propagate to its callers instead of being intersected away. *)
let merge_privilege_requirements left right =
  let merged_params existing incoming =
    let names =
      List.sort_uniq String.compare
        (List.map fst existing @ List.map fst incoming)
    in
    List.filter_map
      (fun param_name ->
        match
          ( List.assoc_opt param_name existing,
            List.assoc_opt param_name incoming )
        with
        | Some value, None | None, Some value -> Some (param_name, value)
        | Some a, Some b ->
            Option.map
              (fun value -> (param_name, value))
              (merge_privilege_param_values a b)
        | None, None -> None)
      names
  in
  let merged =
    List.fold_left
      (fun accumulated privilege ->
        match
          List.find_opt (fun p -> p.priv_name = privilege.priv_name) accumulated
        with
        | None -> accumulated @ [ privilege ]
        | Some _ ->
            List.map
              (fun p ->
                if p.priv_name <> privilege.priv_name then p
                else
                  {
                    p with
                    priv_params =
                      merged_params p.priv_params privilege.priv_params;
                  })
              accumulated)
      left right
  in
  sort_privileges merged

let check_privilege_consistency ?span ~caps ~effects privs =
  let check kind needed_of allowed =
    match allowed with
    | None -> ()
    | Some [] ->
        if privs <> [] then
          Check_error.fail ~code:"E_PRIVILEGE_CONFLICT"
            ~message:
              ("privileges require " ^ kind ^ " but the declared " ^ kind
             ^ " set is empty")
            ?span ()
    | Some allowed ->
        List.iter
          (fun privilege ->
            let needed =
              match privilege_spec_of privilege.priv_name with
              | Some spec -> needed_of spec
              | None -> ""
            in
            if needed <> "" && not (List.mem needed allowed) then
              Check_error.fail ~code:"E_PRIVILEGE_CONFLICT"
                ~message:
                  ("privilege `" ^ privilege_string privilege ^ "` requires "
                 ^ kind ^ " `" ^ needed ^ "`, which is not in the declared "
                 ^ kind ^ " set (" ^ String.concat ", " allowed ^ ")")
                ?span ())
          privs
  in
  check "capability" (fun s -> s.spec_cap) caps;
  check "effect" (fun s -> s.spec_effect) effects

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
          ~message:("empty value in trust clause `" ^ keyword ^ "`")
          ();
      if keyword = "hash" && not (valid_hash_value value) then
        Check_error.fail ~code:"E_PARSE_BAD_TRUST_CLAUSE"
          ~message:
            "hash clause must be a sha256 digest (`sha256:<64 hex>` or `<64 \
             hex>`)"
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
