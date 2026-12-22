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
      "expose"; "cap"; "effect"; "privileges"; "trust"; "policy"; "confirm";
      "data"; "derive";
    ]
  in
  let allowed_item =
    [
      "cap"; "effect"; "privileges"; "trust"; "data"; "confirm"; "derive";
      "extern"; "linear"; "async";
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
   `filesystem.write(max_bytes=4096)` or `filesystem.max_open_files(10)`.
   Every catalog entry maps to a gated primitive (or, for domain limits
   such as `max_open_files`, to a narrowing bound on that domain), so a
   declared privilege is never inert decoration: it is checked against
   inferred usage, module ceilings, callers and contracts. *)

type privilege_param_value =
  | PInt of int
  | PStr of string
  | PIntList of int list
  | PStrList of string list

type privilege = { priv_name : string; priv_params : (string * privilege_param_value) list }

type privilege_param_kind =
  | PrivIntParam of int (* inclusive minimum; [min_int] means any int *)
  | PrivIntListParam
  | PrivStrListParam

type privilege_spec = {
  spec_name : string;
  spec_cap : string;
  spec_effect : string;
  spec_positional : string option;
  spec_params : (string * privilege_param_kind) list;
}

let spec name cap effect positional params =
  { spec_name = name; spec_cap = cap; spec_effect = effect; spec_positional = positional; spec_params = params }

let positive_int = PrivIntParam 1
let any_int = PrivIntParam min_int

let privilege_catalog =
  [
    spec "filesystem.read" "fs" "fs" None
      [ ("max_bytes", positive_int); ("paths", PrivStrListParam) ];
    spec "filesystem.write" "fs" "fs" None
      [ ("max_bytes", positive_int); ("paths", PrivStrListParam) ];
    spec "filesystem.max_open_files" "fs" "fs" (Some "limit") [ ("limit", positive_int) ];
    spec "net.connect" "net" "net" None [ ("hosts", PrivStrListParam) ];
    spec "net.listen" "net" "net" None
      [ ("hosts", PrivStrListParam); ("ports", PrivIntListParam) ];
    spec "net.accept" "net" "net" None [];
    spec "net.send" "net" "net" None [ ("max_bytes", positive_int) ];
    spec "net.recv" "net" "net" None [ ("max_bytes", positive_int) ];
    spec "net.close" "net" "net" None [];
    spec "net.local_port" "net" "net" None [];
    spec "net.udp" "net" "net" None [];
    spec "net.timeout" "net" "net" None [];
    spec "net.tls" "net" "net" None [];
    spec "env.read" "env" "env" None [ ("names", PrivStrListParam) ];
    spec "stdio.print" "stdio" "stdio" None [ ("max_bytes", positive_int) ];
    spec "stdio.read" "stdio" "stdio" None [ ("max_bytes", positive_int) ];
    spec "time.read" "time" "time" None [];
    spec "time.sleep" "time" "time" None [];
    spec "rng.int" "rng" "rng" None [ ("min", any_int); ("max", any_int) ];
    spec "rng.bytes" "rng" "rng" None [ ("max_bytes", positive_int) ];
    spec "crypto.hash" "crypto" "crypto" None [];
    spec "crypto.mac" "crypto" "crypto" None [];
    spec "crypto.kdf" "crypto" "crypto" None [ ("max_iterations", positive_int) ];
    spec "crypto.encrypt" "crypto" "crypto" None [ ("max_bytes", positive_int) ];
    spec "crypto.decrypt" "crypto" "crypto" None [ ("max_bytes", positive_int) ];
    spec "crypto.sign" "crypto" "crypto" None [];
    spec "process.exec" "process" "process" None [ ("commands", PrivStrListParam) ];
    spec "db.execute" "db" "db" None [];
    (* Native calls and external memory live only behind this privilege:
       `extern def` declarations must sit in a module declaring it, and
       the language exposes no raw pointer type — external memory is
       reachable solely through opaque handles owned by that module. *)
    spec "ffi.native" "unsafe" "unsafe" None [];
  ]

let known_privileges = List.map (fun s -> s.spec_name) privilege_catalog
let privilege_spec_of name = List.find_opt (fun s -> s.spec_name = name) privilege_catalog

let privilege_domain name =
  match String.split_on_char '.' name with
  | domain :: _ -> domain
  | [] -> ""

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
  | PStr value -> escape_privilege_string value
  | PIntList values -> "[" ^ String.concat ", " (List.map string_of_int values) ^ "]"
  | PStrList values ->
      "[" ^ String.concat ", " (List.map escape_privilege_string values) ^ "]"

let privilege_string privilege =
  let positional =
    match privilege_spec_of privilege.priv_name with
    | Some spec -> spec.spec_positional
    | None -> None
  in
  match (positional, privilege.priv_params) with
  | Some positional_name, [ (name, value) ] when name = positional_name ->
      privilege.priv_name ^ "(" ^ privilege_param_value_string value ^ ")"
  | _, [] -> privilege.priv_name
  | _, params ->
      privilege.priv_name ^ "("
      ^ String.concat ", "
          (List.map
             (fun (name, value) -> name ^ "=" ^ privilege_param_value_string value)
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
      else if current = '"' then scan (index + 1) true false depth accumulated start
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
  if digits = "" || not (String.for_all (fun c -> c >= '0' && c <= '9') digits) then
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
          (context ^ " must be >= " ^ string_of_int minimum ^ ", got " ^ string_of_int value);
      PInt value
  | PrivIntListParam ->
      let raw = String.trim raw in
      if String.length raw < 2 || raw.[0] <> '[' || raw.[String.length raw - 1] <> ']' then
        priv_fail "E_PRIVILEGE_PARAM"
          ("expected an int list for " ^ context ^ ", got `" ^ raw ^ "`");
      let inner = String.sub raw 1 (String.length raw - 2) in
      PIntList
        (List.map (fun item -> parse_privilege_int item context) (split_privilege_args inner))
  | PrivStrListParam ->
      let raw = String.trim raw in
      if String.length raw < 2 || raw.[0] <> '[' || raw.[String.length raw - 1] <> ']' then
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
      else if current = '(' || current = '[' then scan (index + 1) false false (depth + 1)
      else if current = ')' || current = ']' then scan (index + 1) false false (max 0 (depth - 1))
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
          component <> ""
          && component <> "."
          && component <> ".."
          && (not (String.contains component '*')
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
  if scope = "**" then [] else if path_scope_is_prefix scope then drop_last components else components

let path_scope_contains granted required =
  if path_scope_is_prefix granted then
    let prefix = path_scope_base_components granted in
    let required_base =
      if path_scope_is_prefix required then path_scope_base_components required
      else String.split_on_char '/' required
    in
    let rec matches prefix_components required_components =
      match prefix_components with
      | [] -> true
      | head :: rest -> (
          match required_components with
          | head' :: rest' when head = head' -> matches rest rest'
          | _ -> false)
    in
    matches prefix required_base
  else granted = required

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
            ("malformed privilege `" ^ raw ^ "` (expected `name`, `name(value)` or `name(param=value)`)");
        ( String.trim (String.sub raw 0 open_paren),
          Some (String.sub raw (open_paren + 1) (String.length raw - open_paren - 2)) )
  in
  (* Legacy spelling of the native-call privilege; canonical name is
     `ffi.native`. *)
  let name = if name = "unsafe.ffi" then "ffi.native" else name in
  let has_suffix suffix =
    String.length name >= String.length suffix
    && String.sub name (String.length name - String.length suffix)
         (String.length suffix)
       = suffix
  in
  if has_suffix ".*" then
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
            (List.sort_uniq String.compare (List.map (fun s -> privilege_domain s.spec_name) privilege_catalog)));
    List.map (fun s -> { priv_name = s.spec_name; priv_params = [] }) specs
  else if not (String.contains name '.') then
    let specs = domain_privileges name in
    if specs = [] then
      priv_fail "E_PRIVILEGE_UNKNOWN"
        ("unknown privilege `" ^ name ^ "`; known: "
        ^ String.concat ", " known_privileges ^ " (or a domain such as `filesystem.*`)");
    (match args_raw with
    | Some _ ->
        priv_fail "E_PRIVILEGE_PARAM" ("domain privilege `" ^ name ^ "` takes no parameters")
    | None -> ());
    List.map (fun s -> { priv_name = s.spec_name; priv_params = [] }) specs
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
    let args = match args_raw with None -> [] | Some inner -> split_privilege_args inner in
    if args <> [] && spec.spec_params = [] then
      priv_fail "E_PRIVILEGE_PARAM"
        ("privilege `" ^ name ^ "` takes no parameters");
    let params = ref [] in
    let add_param param_name value_raw =
      if List.mem_assoc param_name !params then
        priv_fail "E_PRIVILEGE_PARAM"
          ("duplicate parameter `" ^ param_name ^ "` in privilege `" ^ name ^ "`");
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
        (param_name, parse_privilege_value kind value_raw ("`" ^ name ^ "(" ^ param_name ^ ")`"))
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
        | None -> (
            match spec.spec_positional with
            | None ->
                priv_fail "E_PRIVILEGE_PARAM"
                  ("privilege `" ^ name ^ "` has no positional parameter; use `"
                  ^ name ^ "("
                  ^ String.concat ", " (List.map fst spec.spec_params)
                  ^ "=...)`")
            | Some positional_name -> add_param positional_name arg))
      args;
    (match spec.spec_positional with
    | Some positional_name when not (List.mem_assoc positional_name !params) ->
        priv_fail "E_PRIVILEGE_PARAM"
          ("privilege `" ^ name ^ "` requires a `" ^ positional_name ^ "` parameter")
    | _ -> ());
    let params = List.rev !params in
    if name = "rng.int" then begin
      let lo = match List.assoc_opt "min" params with Some (PInt v) -> Some v | _ -> None in
      let hi = match List.assoc_opt "max" params with Some (PInt v) -> Some v | _ -> None in
      match (lo, hi) with
      | Some lo, Some hi when lo > hi ->
          priv_fail "E_PRIVILEGE_VALUE" "`rng.int(min=...)` must be <= `max`"
      | _ -> ()
    end;
    if name = "filesystem.read" || name = "filesystem.write" then begin
      match List.assoc_opt "paths" params with
      | Some (PStrList scopes) ->
          List.iter
            (fun scope ->
              if not (valid_path_scope scope) then
                priv_fail "E_PRIVILEGE_VALUE"
                  (("invalid path scope `" ^ scope ^ "` in `" ^ name
                  ^ "(paths=[...])`; scopes are exact relative paths or \
                     `prefix/**`, without `..`, absolute prefixes or \
                     wildcards other than a trailing `**`")))
            scopes
      | _ -> ()
    end;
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
  | PStr g, PStr r -> g = r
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
                    (privilege_param_covers ~priv_name:req.priv_name
                       ~param_name granted_value required_value))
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
                  privilege_param_covers ~priv_name:req.priv_name
                    ~param_name granted_value required_value)
            g.priv_params
          && List.for_all
               (fun (param_name, required_value) ->
                 match List.assoc_opt param_name g.priv_params with
                 | None -> true
                 | Some granted_value ->
                     privilege_param_covers ~priv_name:req.priv_name
                       ~param_name granted_value required_value)
               req.priv_params)
    required

let privilege_names_subset required granted =
  List.for_all
    (fun req -> List.exists (fun p -> p.priv_name = req.priv_name) granted)
    required

let merge_privilege_param_values left right =
  match (left, right) with
  | PInt a, PInt b -> Some (PInt (max a b))
  | PStr a, PStr b -> if a = b then Some left else None
  | PIntList a, PIntList b ->
      Some (PIntList (List.sort_uniq compare (a @ b)))
  | PStrList a, PStrList b ->
      Some (PStrList (List.sort_uniq String.compare (a @ b)))
  | _ -> None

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
                          match List.assoc_opt param_name privilege.priv_params with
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
