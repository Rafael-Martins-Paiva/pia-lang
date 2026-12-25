let has_signed ?(key = None) clauses =
  List.exists
    (fun clause ->
      match clause with
      | Check_attributes.TSigned signed_key -> (
          match key with None -> true | Some key -> key = signed_key)
      | _ -> false)
    clauses

let has_hash clauses =
  List.exists
    (fun clause ->
      match clause with Check_attributes.THash _ -> true | _ -> false)
    clauses

let strip_sha256_prefix text =
  if String.starts_with ~prefix:"sha256:" text then
    String.sub text 7 (String.length text - 7)
  else text

(* A module cannot embed the hash of its own source verbatim (inserting
   the pin changes the hash), so pin verification hashes a normalized
   source in which every `hash "…"` trust literal is replaced by the
   all-zeros digest. Authors compute the pin over that normalized form
   (starting from a zeros placeholder); any later edit to the source —
   other than the pin value itself — breaks the pin. *)
let normalize_hash_pin_literals source =
  let len = String.length source in
  let zeros = String.make 64 '0' in
  let buffer = Buffer.create (len + 64) in
  let rec find_quote i =
    if i >= len then len else if source.[i] = '"' then i else find_quote (i + 1)
  in
  let rec loop i =
    if i >= len then Buffer.contents buffer
    else if i + 6 <= len && String.sub source i 6 = "hash \"" then (
      Buffer.add_string buffer "hash \"";
      let close = find_quote (i + 6) in
      if close >= len then (
        Buffer.add_substring buffer source (i + 6) (len - (i + 6));
        Buffer.contents buffer)
      else (
        let inner = String.sub source (i + 6) (close - (i + 6)) in
        Buffer.add_string buffer
          (if String.starts_with ~prefix:"sha256:" inner then
             "sha256:" ^ zeros
           else zeros);
        Buffer.add_char buffer '"';
        loop (close + 1)))
    else (
      Buffer.add_char buffer source.[i];
      loop (i + 1))
  in
  loop 0

let has_root clauses =
  List.exists
    (fun clause ->
      match clause with Check_attributes.TRoot _ -> true | _ -> false)
    clauses

let has_root_key ~key clauses =
  List.exists
    (fun clause ->
      match clause with
      | Check_attributes.TRoot candidate -> candidate = key
      | Check_attributes.TSigned candidate -> candidate = key
      | _ -> false)
    clauses

let allow_pattern_matches pattern module_name =
  (* `allow "pattern"` names the *callee* module: an exact name, or a
     trailing-`*` prefix glob (`allow "vendor*"`). Any allow clause
     anywhere must not satisfy an arbitrary pattern. *)
  if String.ends_with ~suffix:"*" pattern then
    let prefix = String.sub pattern 0 (String.length pattern - 1) in
    String.starts_with ~prefix module_name
  else pattern = module_name

let has_allow clauses =
  List.exists
    (fun clause ->
      match clause with Check_attributes.TAllow _ -> true | _ -> false)
    clauses

let check_caller_requirements ~caller_trust ~callee_trust ~callee_module
    ~called_name =
  List.iter
    (fun clause ->
      match clause with
      | Check_attributes.TRequireSigned key ->
          if not (has_signed ~key callee_trust) then
            Check_error.fail ~code:"E_TRUST_REQUIRE_SIGNED"
              ~message:
                ("caller requires signed source; `" ^ called_name
               ^ "` comes from `" ^ callee_module
               ^ "` without matching `signed` trust")
              ~hints:
                [
                  "sign the package; add a matching #[trust(signed ...)]; use \
                   an allowlisted exception";
                ]
              ()
      | Check_attributes.TRejectIfUnsigned ->
          if not (has_signed callee_trust) then
            Check_error.fail ~code:"E_TRUST_REJECT_UNSIGNED"
              ~message:("unsigned dependency `" ^ called_name ^ "` rejected")
              ()
      | Check_attributes.TRoot key ->
          (* The required root key must be the callee's own root (or the
             key that signed it); a root declared by the caller, or for
             an unrelated key, does not anchor trust in the callee. *)
          if not (has_root_key ~key callee_trust) then
            Check_error.fail ~code:"E_TRUST_ROOT"
              ~message:
                ("trust root `" ^ key ^ "` is not configured for `"
               ^ called_name ^ "`")
              ()
      | Check_attributes.TAllow pattern ->
          if not (allow_pattern_matches pattern callee_module) then
            Check_error.fail ~code:"E_TRUST_ALLOWLIST"
              ~message:
                ("source `" ^ called_name ^ "` from `" ^ callee_module
               ^ "` is not covered by trust allowlist `" ^ pattern ^ "`")
              ()
      | Check_attributes.TSigned key ->
          if not (has_signed ~key:(Some key) callee_trust) then
            Check_error.fail ~code:"E_TRUST_UNSIGNED"
              ~message:("`" ^ called_name ^ "` is not signed by `" ^ key ^ "`")
              ()
      | Check_attributes.THash _ -> ())
    caller_trust

let rec scan_expression registry checked_module checked_function expression =
  match expression with
  | Ast.Literal _ | Ast.Variable _ | Ast.Constructor _ | Ast.ConstructorValue _
    ->
      ()
  | Ast.List items
  | Ast.Tuple items
  | Ast.SetLiteral items
  | Ast.ArrayLiteral items ->
      List.iter (scan_expression registry checked_module checked_function) items
  | Ast.MapLiteral entries ->
      List.iter
        (fun (k, v) ->
          scan_expression registry checked_module checked_function k;
          scan_expression registry checked_module checked_function v)
        entries
  | Ast.Call (callee, arguments) ->
      check_call registry checked_module checked_function callee;
      List.iter
        (fun (argument : Ast.argument) ->
          scan_expression registry checked_module checked_function
            argument.value)
        arguments
  | Ast.CallIndirect (callee, arguments) ->
      scan_expression registry checked_module checked_function callee;
      List.iter
        (fun (argument : Ast.argument) ->
          scan_expression registry checked_module checked_function
            argument.value)
        arguments
  | Ast.Closure closure ->
      scan_block registry checked_module checked_function closure.closure_body
  | Ast.Field (record, _) ->
      scan_expression registry checked_module checked_function record
  | Ast.Binary (_, left, right) ->
      scan_expression registry checked_module checked_function left;
      scan_expression registry checked_module checked_function right
  | Ast.Unary (_, operand) ->
      scan_expression registry checked_module checked_function operand
  | Ast.Conditional (condition, then_value, else_value) ->
      scan_expression registry checked_module checked_function condition;
      scan_expression registry checked_module checked_function then_value;
      scan_expression registry checked_module checked_function else_value
  | Ast.Match (scrutinee, cases) ->
      scan_expression registry checked_module checked_function scrutinee;
      List.iter
        (fun (case : Ast.case) ->
          (match case.guard with
          | None -> ()
          | Some guard ->
              scan_expression registry checked_module checked_function guard);
          scan_block registry checked_module checked_function case.body)
        cases
  | Ast.Raise exception_ ->
      scan_expression registry checked_module checked_function exception_
  | Ast.Try (body, cases) ->
      scan_block registry checked_module checked_function body;
      List.iter
        (fun (case : Ast.case) ->
          (match case.guard with
          | None -> ()
          | Some guard ->
              scan_expression registry checked_module checked_function guard);
          scan_block registry checked_module checked_function case.body)
        cases
  | Ast.TryFinally (body, cases, finalizer) ->
      scan_block registry checked_module checked_function body;
      List.iter
        (fun (case : Ast.case) ->
          (match case.guard with
          | None -> ()
          | Some guard ->
              scan_expression registry checked_module checked_function guard);
          scan_block registry checked_module checked_function case.body)
        cases;
      scan_block registry checked_module checked_function finalizer
  | Ast.FString parts ->
      List.iter
        (fun part ->
          match part with
          | Ast.FLiteral _ -> ()
          | Ast.FExpression expression ->
              scan_expression registry checked_module checked_function
                expression)
        parts
  | Ast.Index (collection, index) ->
      scan_expression registry checked_module checked_function collection;
      scan_expression registry checked_module checked_function index
  | Ast.Propagate expr ->
      scan_expression registry checked_module checked_function expr

and check_call registry (checked_module : Checker.checked_module)
    (checked_function : Checker.checked_function) callee =
  match callee with
  | Ast.Variable name -> (
      match Hashtbl.find_opt registry.Check_registry.functions name with
      | None -> ()
      | Some called ->
          if called.func_module <> checked_module.checked_module_name then (
            let caller_trust =
              checked_function.Checker.checked_function_info.func_trust
              @ checked_module.checked_module_trust
            in
            let callee_trust = module_trust registry called.func_module in
            check_caller_requirements ~caller_trust ~callee_trust
              ~callee_module:called.func_module ~called_name:name;
            if
              List.mem "require_trusted_imports"
                checked_module.checked_module_policy
              && not (has_signed callee_trust)
            then
              Check_error.fail ~code:"E_REQUIRE_TRUSTED_IMPORTS"
                ~message:
                  ("untrusted import `" ^ name
                 ^ "` under `#[policy(require_trusted_imports)]`")
                ()))
  | _ -> ()

and module_trust registry module_name =
  match Hashtbl.find_opt registry.Check_registry.modules module_name with
  | Some module_info -> module_info.module_trust
  | None -> []

and scan_block registry (checked_module : Checker.checked_module)
    (checked_function : Checker.checked_function) statements =
  List.iter
    (fun statement ->
      match statement with
      | Ast.Expr expression ->
          scan_expression registry checked_module checked_function expression
      | Ast.Let let_decl ->
          scan_expression registry checked_module checked_function
            let_decl.let_value
      | Ast.Assign (_, value, _) ->
          scan_expression registry checked_module checked_function value
      | Ast.FieldAssign (_, _, value, _) ->
          scan_expression registry checked_module checked_function value
      | Ast.NestedFieldAssign (_, _, value, _) ->
          scan_expression registry checked_module checked_function value
      | Ast.IndexAssign (_, index, value, _) ->
          scan_expression registry checked_module checked_function index;
          scan_expression registry checked_module checked_function value
      | Ast.Return (value, _) -> (
          match value with
          | None -> ()
          | Some value ->
              scan_expression registry checked_module checked_function value)
      | Ast.If if_stmt -> (
          scan_expression registry checked_module checked_function
            if_stmt.condition;
          scan_block registry checked_module checked_function if_stmt.then_body;
          List.iter
            (fun (condition, body) ->
              scan_expression registry checked_module checked_function condition;
              scan_block registry checked_module checked_function body)
            if_stmt.elifs;
          match if_stmt.else_body with
          | None -> ()
          | Some body ->
              scan_block registry checked_module checked_function body)
      | Ast.While (condition, body, _) ->
          scan_expression registry checked_module checked_function condition;
          scan_block registry checked_module checked_function body
      | Ast.For (_, iterable, body, _) ->
          scan_expression registry checked_module checked_function iterable;
          scan_block registry checked_module checked_function body
      | Ast.With (_, body, _)
      | Ast.Borrow (_, _, _, body, _)
      | Ast.SpawnScope (body, _) ->
          scan_block registry checked_module checked_function body
      | Ast.Select (cases, _) ->
          List.iter
            (fun (case : Ast.select_case) ->
              Option.iter
                (scan_expression registry checked_module checked_function)
                case.Ast.select_expr;
              scan_block registry checked_module checked_function
                case.Ast.select_body)
            cases
      | Ast.Errdefer body ->
          scan_block registry checked_module checked_function body
      | Ast.Break | Ast.Continue -> ())
    statements

let check ~registry checked_modules =
  List.iter
    (fun (checked_module : Checker.checked_module) ->
      let module_trust =
        module_trust registry checked_module.checked_module_name
      in
      (* SECURITY: a declared `hash` pin must actually match the module
         source (over the normalized form — see
         normalize_hash_pin_literals). Previously the clause was only
         format-checked, so any module could claim any digest.
         Contract-loaded modules (.piai) are skipped: their integrity
         comes from the lock checksum / provenance signature instead. *)
      (if Filename.check_suffix checked_module.checked_module_path ".pia" then
         let actual =
           Sha256.sha256_hex
             (normalize_hash_pin_literals
                checked_module.checked_module_source)
         in
         List.iter
           (fun clause ->
             match clause with
             | Check_attributes.THash pin ->
                 if strip_sha256_prefix pin <> actual then
                   Check_error.fail ~code:"E_TRUST_HASH_MISMATCH"
                     ~message:
                       ("`hash` pin for module `"
                      ^ checked_module.checked_module_name
                      ^ "` does not match the module source hash (sha256:"
                      ^ actual
                      ^ "); recompute the pin over the normalized source or \
                         remove the clause")
                     ()
             | _ -> ())
           module_trust);
      List.iter
        (fun (checked_function : Checker.checked_function) ->
          List.iter
            (fun clause ->
              match clause with
              | Check_attributes.TSigned key ->
                  if
                    not
                      (List.exists
                         (fun c ->
                           match c with
                           | Check_attributes.TSigned k when k = key -> true
                           | _ -> false)
                         module_trust)
                  then
                    Check_error.fail ~code:"E_TRUST_INJECTED"
                      ~message:"function trust cannot invent `signed` clause" ()
              | Check_attributes.THash hash ->
                  if
                    not
                      (List.exists
                         (fun c ->
                           match c with
                           | Check_attributes.THash h when h = hash -> true
                           | _ -> false)
                         module_trust)
                  then
                    Check_error.fail ~code:"E_TRUST_INJECTED"
                      ~message:"function trust cannot invent `hash` clause" ()
              | Check_attributes.TRoot key ->
                  if
                    not
                      (List.exists
                         (fun c ->
                           match c with
                           | Check_attributes.TRoot k when k = key -> true
                           | _ -> false)
                         module_trust)
                  then
                    Check_error.fail ~code:"E_TRUST_INJECTED"
                      ~message:"function trust cannot invent `root` clause" ()
              | Check_attributes.TAllow pattern ->
                  if
                    not
                      (List.exists
                         (fun c ->
                           match c with
                           | Check_attributes.TAllow p when p = pattern -> true
                           | _ -> false)
                         module_trust)
                  then
                    Check_error.fail ~code:"E_TRUST_INJECTED"
                      ~message:"function trust cannot invent `allow` clause" ()
              | _ -> ())
            checked_function.checked_function_info.func_trust;
          scan_block registry checked_module checked_function
            checked_function.checked_function_body)
        checked_module.checked_functions)
    checked_modules
