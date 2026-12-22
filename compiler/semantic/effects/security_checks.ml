type requirements = {
  caps : string list;
  effects : string list;
  privs : Check_attributes.privilege list;
}

let empty = { caps = []; effects = []; privs = [] }

let add_privilege requirements name =
  {
    requirements with
    privs =
      Check_attributes.merge_privileges requirements.privs
        [ { Check_attributes.priv_name = name; priv_params = [] } ];
  }
let merge_unique left right = List.sort_uniq String.compare (left @ right)

let add_cap requirements cap =
  { requirements with caps = merge_unique requirements.caps [ cap ] }

let add_effect requirements effect =
  { requirements with effects = merge_unique requirements.effects [ effect ] }

let subset required allowed =
  List.for_all (fun item -> List.mem item allowed) required

(* A `with cap: Cap:` block grants the matching effect as well as the
   capability, so callers inside the block are checked against both. *)
let effect_of_cap = function
  | "fs" -> Some "fs"
  | "net" -> Some "net"
  | "crypto" -> Some "crypto"
  | "process" -> Some "process"
  | "rng" -> Some "rng"
  | "env" -> Some "env"
  | "stdio" -> Some "stdio"
  | "time" -> Some "time"
  | "unsafe" -> Some "unsafe"
  | "spawn" -> Some "spawn"
  | _ -> None

let rec scan_expression requirements expression =
  match expression with
  | Ast.Literal _ | Ast.Variable _ | Ast.Constructor _ | Ast.ConstructorValue _
    ->
      requirements
  | Ast.List items | Ast.Tuple items | Ast.SetLiteral items
  | Ast.ArrayLiteral items ->
      List.fold_left scan_expression requirements items
  | Ast.MapLiteral entries ->
      List.fold_left
        (fun requirements (k, v) ->
          scan_expression (scan_expression requirements k) v)
        requirements entries
  | Ast.Call (callee, arguments) ->
      let requirements = scan_call requirements callee in
      List.fold_left
        (fun requirements (argument : Ast.argument) ->
          scan_expression requirements argument.value)
        requirements arguments
  | Ast.CallIndirect (callee, arguments) ->
      let requirements = scan_expression requirements callee in
      List.fold_left
        (fun requirements (argument : Ast.argument) ->
          scan_expression requirements argument.value)
        requirements arguments
  | Ast.Closure closure -> scan_block requirements closure.closure_body
  | Ast.Field (record, _) -> scan_expression requirements record
  | Ast.Binary (_, left, right) ->
      let requirements = scan_expression requirements left in
      scan_expression requirements right
  | Ast.Unary (_, operand) -> scan_expression requirements operand
  | Ast.Conditional (condition, then_value, else_value) ->
      let requirements = scan_expression requirements condition in
      let requirements = scan_expression requirements then_value in
      scan_expression requirements else_value
  | Ast.Match (scrutinee, cases) ->
      let requirements = scan_expression requirements scrutinee in
      List.fold_left
        (fun requirements (case : Ast.case) ->
          let requirements =
            match case.guard with
            | None -> requirements
            | Some guard -> scan_expression requirements guard
          in
          scan_block requirements case.body)
        requirements cases
  | Ast.Raise exception_ ->
      let requirements = scan_expression requirements exception_ in
      add_effect requirements "fail"
  | Ast.Try (body, cases) ->
      let requirements = scan_block requirements body in
      List.fold_left
        (fun requirements (case : Ast.case) ->
          let requirements =
            match case.guard with
            | None -> requirements
            | Some guard -> scan_expression requirements guard
          in
          scan_block requirements case.body)
        requirements cases
  | Ast.TryFinally (body, cases, finalizer) ->
      let requirements = scan_block requirements body in
      let requirements =
        List.fold_left
          (fun requirements (case : Ast.case) ->
            let requirements =
              match case.guard with
              | None -> requirements
              | Some guard -> scan_expression requirements guard
            in
            scan_block requirements case.body)
          requirements cases
      in
      scan_block requirements finalizer
  | Ast.FString parts ->
      List.fold_left
        (fun requirements part ->
          match part with
          | Ast.FLiteral _ -> requirements
          | Ast.FExpression expression ->
              scan_expression requirements expression)
        requirements parts
  | Ast.Index (collection, index) ->
      let requirements = scan_expression requirements collection in
      scan_expression requirements index
  | Ast.Propagate expr -> scan_expression requirements expr

and scan_call requirements callee =
  match callee with
  | Ast.Variable name | Ast.Constructor name -> (
      match name with
      | "__print" | "__secure_log" | "__eprint" ->
          add_effect requirements "stdio" |> fun requirements ->
          add_cap requirements "stdio" |> fun requirements ->
          add_privilege requirements "stdio.print"
      | "__read_line" | "__read_all" ->
          add_effect requirements "stdio" |> fun requirements ->
          add_cap requirements "stdio" |> fun requirements ->
          add_privilege requirements "stdio.read"
      | "__read_file" | "__read_file_chunks" | "__file_exists" | "__is_dir"
      | "__list_dir" | "__read_file_bytes" | "__file_stat" ->
          add_effect requirements "fs" |> fun requirements ->
          add_cap requirements "fs" |> fun requirements ->
          add_privilege requirements "filesystem.read"
      | "__write_file" | "__make_dir" | "__remove_path" | "__rename_path"
      | "__append_file" ->
          add_effect requirements "fs" |> fun requirements ->
          add_cap requirements "fs" |> fun requirements ->
          add_privilege requirements "filesystem.write"
      | "__get_env" ->
          add_effect requirements "env" |> fun requirements ->
          add_cap requirements "env" |> fun requirements ->
          add_privilege requirements "env.read"
      | "__now" | "__now_monotonic_ms" ->
          add_effect requirements "time" |> fun requirements ->
          add_cap requirements "time" |> fun requirements ->
          add_privilege requirements "time.read"
      | "__sleep_ms" ->
          add_effect requirements "time" |> fun requirements ->
          add_cap requirements "time" |> fun requirements ->
          add_privilege requirements "time.sleep"
      | "__random_int" ->
          add_effect requirements "rng" |> fun requirements ->
          add_cap requirements "rng" |> fun requirements ->
          add_privilege requirements "rng.int"
      | "__tcp_connect" ->
          add_effect requirements "net" |> fun requirements ->
          add_cap requirements "net" |> fun requirements ->
          add_privilege requirements "net.connect"
      | "__tcp_listen" ->
          add_effect requirements "net" |> fun requirements ->
          add_cap requirements "net" |> fun requirements ->
          add_privilege requirements "net.listen"
      | "__tcp_accept" ->
          add_effect requirements "net" |> fun requirements ->
          add_cap requirements "net" |> fun requirements ->
          add_privilege requirements "net.accept"
      | "__tcp_send" ->
          add_effect requirements "net" |> fun requirements ->
          add_cap requirements "net" |> fun requirements ->
          add_privilege requirements "net.send"
      | "__tcp_recv" ->
          add_effect requirements "net" |> fun requirements ->
          add_cap requirements "net" |> fun requirements ->
          add_privilege requirements "net.recv"
      | "__tcp_close" ->
          add_effect requirements "net" |> fun requirements ->
          add_cap requirements "net" |> fun requirements ->
          add_privilege requirements "net.close"
      | "__tcp_local_port" ->
          add_effect requirements "net" |> fun requirements ->
          add_cap requirements "net" |> fun requirements ->
          add_privilege requirements "net.local_port"
      | "__udp_bind" | "__udp_send_to" | "__udp_recv_from" | "__udp_close" ->
          add_effect requirements "net" |> fun requirements ->
          add_cap requirements "net" |> fun requirements ->
          add_privilege requirements "net.udp"
      | "__set_sock_timeout" | "__poll_readable" ->
          add_effect requirements "net" |> fun requirements ->
          add_cap requirements "net" |> fun requirements ->
          add_privilege requirements "net.timeout"
      | "__tls_connect" | "__tls_connect_verified" | "__tls_send" | "__tls_recv" | "__tls_close"
      | "__tls_listen" | "__tls_accept" ->
          add_effect requirements "net" |> fun requirements ->
          add_cap requirements "net" |> fun requirements ->
          add_privilege requirements "net.tls"
      | "__sha256" | "__sha256_new" | "__sha256_update" | "__sha256_final" ->
          add_effect requirements "crypto" |> fun requirements ->
          add_cap requirements "crypto" |> fun requirements ->
          add_privilege requirements "crypto.hash"
      | "__hmac_sha256" ->
          add_effect requirements "crypto" |> fun requirements ->
          add_cap requirements "crypto" |> fun requirements ->
          add_privilege requirements "crypto.mac"
      | "__pbkdf2_sha256" | "__argon2id" ->
          add_effect requirements "crypto" |> fun requirements ->
          add_cap requirements "crypto" |> fun requirements ->
          add_privilege requirements "crypto.kdf"
      | "__chacha20_poly1305_encrypt" | "__aead_enc_new"
      | "__aead_stream_update" | "__aead_enc_final" ->
          add_effect requirements "crypto" |> fun requirements ->
          add_cap requirements "crypto" |> fun requirements ->
          add_privilege requirements "crypto.encrypt"
      | "__chacha20_poly1305_decrypt" | "__aead_dec_new" | "__aead_dec_final" ->
          add_effect requirements "crypto" |> fun requirements ->
          add_cap requirements "crypto" |> fun requirements ->
          add_privilege requirements "crypto.decrypt"
      | "__ed25519_public" | "__ed25519_sign" | "__ed25519_verify"
      | "__x25519_public" | "__x25519_shared" ->
          add_effect requirements "crypto" |> fun requirements ->
          add_cap requirements "crypto" |> fun requirements ->
          add_privilege requirements "crypto.sign"
      | "__random_bytes" ->
          add_effect requirements "rng" |> fun requirements ->
          add_cap requirements "rng" |> fun requirements ->
          add_privilege requirements "rng.bytes"
      | "__exec_argv" | "__exec_argv_ex" | "__exec_argv_capture" ->
          add_effect requirements "process" |> fun requirements ->
          add_cap requirements "process" |> fun requirements ->
          add_privilege requirements "process.exec"
      | "__sql_exec" | "__sql_exec_typed" | "__sql_query" | "__sql_query_typed" ->
          add_effect requirements "db" |> fun requirements ->
          add_cap requirements "db" |> fun requirements ->
          add_privilege requirements "db.execute"
      | "spawn" | "block_on" | "spawn_value" | "await" | "channel"
      | "thread_pool" | "pool_submit" | "pool_shutdown"
      | "channel_with_capacity" | "send" | "recv" | "recv_blocking" | "close"
      | "cancel" ->
          add_effect requirements "spawn" |> fun requirements ->
          add_cap requirements "spawn"
      | "panic" -> add_effect requirements "fail"
      | "assert" -> add_effect requirements "fail"
      | _ -> if String.contains name ':' then requirements else requirements)
  | _ -> scan_expression requirements callee

and scan_block requirements statements =
  List.fold_left scan_statement requirements statements

and scan_statement requirements statement =
  match statement with
  | Ast.Expr expression -> scan_expression requirements expression
  | Ast.Let let_decl -> scan_expression requirements let_decl.let_value
  | Ast.Assign (_, value, _) -> scan_expression requirements value
  | Ast.FieldAssign (_, _, value, _) -> scan_expression requirements value
  | Ast.NestedFieldAssign (_, _, value, _) -> scan_expression requirements value
  | Ast.IndexAssign (_, index, value, _) ->
      let requirements = scan_expression requirements index in
      scan_expression requirements value
  | Ast.Return (value, _) -> (
      match value with
      | None -> requirements
      | Some value -> scan_expression requirements value)
  | Ast.If if_stmt -> (
      let requirements = scan_expression requirements if_stmt.condition in
      let requirements = scan_block requirements if_stmt.then_body in
      let requirements =
        List.fold_left
          (fun requirements (condition, body) ->
            scan_block (scan_expression requirements condition) body)
          requirements if_stmt.elifs
      in
      match if_stmt.else_body with
      | None -> requirements
      | Some body -> scan_block requirements body)
  | Ast.While (condition, body, _) ->
      let requirements = scan_expression requirements condition in
      scan_block requirements body
  | Ast.For (_, iterable, body, _) ->
      let requirements = scan_expression requirements iterable in
      scan_block requirements body
  | Ast.With (_, body, _) | Ast.Borrow (_, _, _, body, _)
  | Ast.SpawnScope (body, _) ->
      scan_block requirements body
  | Ast.Select (cases, _) ->
      List.fold_left
        (fun requirements (case : Ast.select_case) ->
          let requirements =
            match case.Ast.select_expr with
            | Some expr -> scan_expression requirements expr
            | None -> requirements
          in
          scan_block requirements case.Ast.select_body)
        requirements cases
  | Ast.Errdefer body -> scan_block requirements body
  | Ast.Break | Ast.Continue -> requirements

let called_functions_in_block statements =
  (* Alias tracking: `let f = mod::inner` (or an assignment of a
     qualified function value) makes later indirect calls `f()`
     direct calls to `mod::inner` for requirement purposes, so
     routing a call through a local alias cannot hide its
     caps/effects from inference or caller checks. *)
  let qualified_or_alias aliases name =
    if String.contains name ':' then Some name
    else List.assoc_opt name aliases
  in
  let bind_alias aliases name value =
    match value with
    | Ast.Variable target when String.contains target ':' ->
        (name, target)
        :: List.remove_assoc name aliases
    | _ -> List.remove_assoc name aliases
  in
  let rec scan_expression aliases accumulated expression =
    match expression with
    | Ast.Literal _ | Ast.Variable _ | Ast.Constructor _
    | Ast.ConstructorValue _ ->
        accumulated
    | Ast.List items | Ast.Tuple items | Ast.SetLiteral items
    | Ast.ArrayLiteral items ->
        List.fold_left (scan_expression aliases) accumulated items
    | Ast.MapLiteral entries ->
        List.fold_left
          (fun accumulated (k, v) ->
            scan_expression aliases
              (scan_expression aliases accumulated k)
              v)
          accumulated entries
    | Ast.Call (Ast.Variable name, arguments) ->
        let accumulated =
          match qualified_or_alias aliases name with
          | Some target -> target :: accumulated
          | None -> accumulated
        in
        List.fold_left
          (fun accumulated (argument : Ast.argument) ->
            scan_expression aliases accumulated argument.value)
          accumulated arguments
    | Ast.Call (callee, arguments) ->
        let accumulated = scan_expression aliases accumulated callee in
        List.fold_left
          (fun accumulated (argument : Ast.argument) ->
            scan_expression aliases accumulated argument.value)
          accumulated arguments
    | Ast.CallIndirect (Ast.Variable name, arguments) ->
        let accumulated =
          match qualified_or_alias aliases name with
          | Some target -> target :: accumulated
          | None ->
              scan_expression aliases accumulated (Ast.Variable name)
        in
        List.fold_left
          (fun accumulated (argument : Ast.argument) ->
            scan_expression aliases accumulated argument.value)
          accumulated arguments
    | Ast.CallIndirect (callee, arguments) ->
        let accumulated = scan_expression aliases accumulated callee in
        List.fold_left
          (fun accumulated (argument : Ast.argument) ->
            scan_expression aliases accumulated argument.value)
          accumulated arguments
    | Ast.Closure closure ->
        fst (scan_block accumulated aliases closure.closure_body)
    | Ast.Field (record, _) -> scan_expression aliases accumulated record
    | Ast.Binary (_, left, right) ->
        let accumulated = scan_expression aliases accumulated left in
        scan_expression aliases accumulated right
    | Ast.Unary (_, operand) -> scan_expression aliases accumulated operand
    | Ast.Conditional (condition, then_value, else_value) ->
        let accumulated = scan_expression aliases accumulated condition in
        let accumulated = scan_expression aliases accumulated then_value in
        scan_expression aliases accumulated else_value
    | Ast.Match (scrutinee, cases) ->
        let accumulated = scan_expression aliases accumulated scrutinee in
        List.fold_left
          (fun accumulated (case : Ast.case) ->
            let accumulated =
              match case.guard with
              | None -> accumulated
              | Some guard -> scan_expression aliases accumulated guard
            in
            fst (scan_block accumulated aliases case.body))
          accumulated cases
    | Ast.Raise exception_ -> scan_expression aliases accumulated exception_
    | Ast.Try (body, cases) ->
        let accumulated = fst (scan_block accumulated aliases body) in
        List.fold_left
          (fun accumulated (case : Ast.case) ->
            let accumulated =
              match case.guard with
              | None -> accumulated
              | Some guard -> scan_expression aliases accumulated guard
            in
            fst (scan_block accumulated aliases case.body))
          accumulated cases
    | Ast.TryFinally (body, cases, finalizer) ->
        let accumulated = fst (scan_block accumulated aliases body) in
        let accumulated =
          List.fold_left
            (fun accumulated (case : Ast.case) ->
              let accumulated =
                match case.guard with
                | None -> accumulated
                | Some guard -> scan_expression aliases accumulated guard
              in
              fst (scan_block accumulated aliases case.body))
            accumulated cases
        in
        fst (scan_block accumulated aliases finalizer)
    | Ast.FString parts ->
        List.fold_left
          (fun accumulated part ->
            match part with
            | Ast.FExpression expression ->
                scan_expression aliases accumulated expression
            | Ast.FLiteral _ -> accumulated)
          accumulated parts
    | Ast.Index (collection, index) ->
        let accumulated = scan_expression aliases accumulated collection in
        scan_expression aliases accumulated index
    | Ast.Propagate expr -> scan_expression aliases accumulated expr
  and scan_block accumulated aliases statements =
    List.fold_left scan_statement (accumulated, aliases) statements
  and scan_statement (accumulated, aliases) statement =
    match statement with
    | Ast.Expr expression ->
        (scan_expression aliases accumulated expression, aliases)
    | Ast.Let let_decl ->
        ( scan_expression aliases accumulated let_decl.let_value,
          bind_alias aliases let_decl.let_name let_decl.let_value )
    | Ast.Assign (name, value, _) ->
        ( scan_expression aliases accumulated value,
          bind_alias aliases name value )
    | Ast.FieldAssign (_, _, value, _) ->
        (scan_expression aliases accumulated value, aliases)
    | Ast.NestedFieldAssign (_, _, value, _) ->
        (scan_expression aliases accumulated value, aliases)
    | Ast.IndexAssign (_, index, value, _) ->
        let accumulated = scan_expression aliases accumulated index in
        (scan_expression aliases accumulated value, aliases)
    | Ast.Return (value, _) -> (
        match value with
        | None -> (accumulated, aliases)
        | Some value -> (scan_expression aliases accumulated value, aliases))
    | Ast.If if_stmt -> (
        let accumulated =
          scan_expression aliases accumulated if_stmt.condition
        in
        let accumulated = fst (scan_block accumulated aliases if_stmt.then_body) in
        let accumulated =
          List.fold_left
            (fun accumulated (condition, body) ->
              fst
                (scan_block
                   (scan_expression aliases accumulated condition)
                   aliases body))
            accumulated if_stmt.elifs
        in
        let accumulated =
          match if_stmt.else_body with
          | None -> accumulated
          | Some body -> fst (scan_block accumulated aliases body)
        in
        (accumulated, aliases))
    | Ast.While (condition, body, _) ->
        let accumulated = scan_expression aliases accumulated condition in
        (fst (scan_block accumulated aliases body), aliases)
    | Ast.For (_, iterable, body, _) ->
        let accumulated = scan_expression aliases accumulated iterable in
        (fst (scan_block accumulated aliases body), aliases)
    | Ast.With (_, body, _) | Ast.Borrow (_, _, _, body, _)
    | Ast.SpawnScope (body, _) ->
        (fst (scan_block accumulated aliases body), aliases)
    | Ast.Select (cases, _) ->
        ( List.fold_left
            (fun accumulated (case : Ast.select_case) ->
              let accumulated =
                match case.Ast.select_expr with
                | Some expr -> scan_expression aliases accumulated expr
                | None -> accumulated
              in
              fst (scan_block accumulated aliases case.Ast.select_body))
            accumulated cases,
          aliases )
    | Ast.Errdefer body ->
        (fst (scan_block accumulated aliases body), aliases)
    | Ast.Break | Ast.Continue -> (accumulated, aliases)
  in
  fst (scan_block [] [] statements)

(* ---- Data-flow (taint) pass -------------------------------------------

   The inference-time secret check covers direct flows into `print`.
   This pass makes the guarantee flow-sensitive: taint through local
   bindings, assignments (including assignments inside match/try
   bodies, collected conservatively), branches, loops, closures and
   function-value aliases, plus the declaration discipline that a
   function returning secret-derived data must say so with
   #[data(secret)]. It also enforces the module policies that gate
   the extra labels and declarations: no_tenant_leak,
   no_public_secret, explicit_declassify, explicit_unsafe and
   explicit_migration. `secure_log` is the authorized secret sink
   and is never flagged here. *)

type alias_target =
  | Named_function of string
  | Closure_sink_params of (string * int) list

type flow_state = {
  registry : Check_registry.registry;
  module_name : string;
  policies : string list;
  module_caps : string list;
  module_effects : string list;
  func_name : string;
  return_labels : string list ref;
  raise_labels : string list ref;
  assigned_labels : (string * string list) list ref;
  closure_depth : int ref;
  recorders : (string list * string list ref) list ref;
}

let data_payload_labels attributes =
  match
    List.find_opt
      (fun (attribute : Ast.attribute) -> attribute.name = "data")
      attributes
  with
  | None -> []
  | Some attribute ->
      List.filter
        (fun label -> label = "secret" || label = "tenant")
        attribute.payload

let confirmations_of attributes =
  match
    List.find_opt
      (fun (attribute : Ast.attribute) -> attribute.name = "confirm")
      attributes
  with
  | None -> []
  | Some attribute -> attribute.payload

let without_param_labels labels =
  List.filter
    (fun label -> not (String.starts_with ~prefix:"param:" label))
    labels

let find_info_by_short find_all short_name module_name get_short get_module =
  let found = ref None in
  Hashtbl.iter
    (fun _ info ->
      if get_short info = short_name && get_module info = module_name then
        found := Some info)
    find_all;
  !found

let find_function_info registry current_module name =
  let by_key key =
    Hashtbl.find_opt registry.Check_registry.functions key
  in
  (match by_key name with
  | Some _ as found -> found
  | None -> (
      match by_key (current_module ^ "::" ^ name) with
      | Some _ as found -> found
      | None -> (
          match by_key "std_io::print" with
          | Some _ when name = "print" -> by_key "std_io::print"
          | _ ->
              find_info_by_short registry.Check_registry.functions name
                current_module
                (fun info -> info.Check_registry.func_short_name)
                (fun info -> info.Check_registry.func_module))))

let find_value_info registry current_module name =
  let by_key key = Hashtbl.find_opt registry.Check_registry.values key in
  (match by_key name with
  | Some _ as found -> found
  | None -> (
      match by_key (current_module ^ "::" ^ name) with
      | Some _ as found -> found
      | None ->
          find_info_by_short registry.Check_registry.values name current_module
            (fun info -> info.Check_registry.value_short_name)
            (fun info -> info.Check_registry.value_module)))

let function_data_labels registry current_module name =
  match find_function_info registry current_module name with
  | None -> []
  | Some info ->
      let labels = data_payload_labels info.Check_registry.func_attributes in
      if info.Check_registry.func_secret_return then
        merge_unique labels [ "secret" ]
      else labels

let value_data_labels registry current_module name =
  match find_value_info registry current_module name with
  | None -> []
  | Some info ->
      let labels = data_payload_labels info.Check_registry.value_attributes in
      if info.Check_registry.value_secret then merge_unique labels [ "secret" ]
      else labels

let resolve_function_name state name =
  match find_function_info state.registry state.module_name name with
  | Some info -> Some info.Check_registry.func_qualified_name
  | None -> None

let check_sink_argument state labels =
  List.iter
    (fun label ->
      if label = "secret" then
        Check_error.fail ~code:"E_SECRET_PUBLIC"
          ~message:"secret data cannot flow to public sink `print`"
          ~hints:
            [
              "use `secure_log` if authorized; `declassify` is explicit";
            ]
          ()
      else if label = "tenant" && List.mem "no_tenant_leak" state.policies then
        Check_error.fail ~code:"E_TENANT_LEAK"
          ~message:
            "tenant data cannot flow to public sink `print` under \
             #[policy(no_tenant_leak)]"
          ~hints:[ "scope the value to its tenant; do not print it" ]
          ()
      else if String.starts_with ~prefix:"param:" label then
        (match !(state.recorders) with
        | (params, hits) :: _ ->
            let param =
              String.sub label 6 (String.length label - 6)
            in
            if List.mem param params then
              hits := merge_unique !hits [ param ]
        | [] -> ())
      else ())
    labels

let check_declassify_call state (arguments : Ast.argument list) =
  if List.mem "explicit_declassify" state.policies then
    let argument_value name index =
      match
        List.find_opt (fun (a : Ast.argument) -> a.name = Some name) arguments
      with
      | Some argument -> Some argument.value
      | None ->
          Option.map
            (fun (a : Ast.argument) -> a.value)
            (List.nth_opt arguments index)
    in
    let satisfied = function
      | Some (Ast.Literal (Ast.StringLiteral text)) -> text <> ""
      | _ -> false
    in
    if
      not
        (satisfied (argument_value "reason" 1)
        && satisfied (argument_value "authority" 2))
    then
      Check_error.fail ~code:"E_DECLASSIFY_EXPLICIT"
        ~message:
          "declassify under #[policy(explicit_declassify)] requires \
           literal `reason=` and `authority=` arguments"
        ~hints:
          [
            "declassify(value, reason=\"...\", authority=\"...\")";
          ]
        ()

let pattern_bindings labels pattern =
  let rec go = function
    | Ast.AnyPattern | Ast.LiteralPattern _ -> []
    | Ast.VariablePattern name | Ast.RestPattern name -> [ (name, labels) ]
    | Ast.ConstructorPattern (_, patterns) -> List.concat_map go patterns
    | Ast.ConstructorNamedPattern (_, named) ->
        List.concat_map (fun (_, pattern) -> go pattern) named
    | Ast.TuplePattern patterns | Ast.ListPattern patterns ->
        List.concat_map go patterns
    | Ast.OrPattern (left, right) -> go left @ go right
  in
  go pattern

let update_env env name labels =
  (name, labels) :: List.remove_assoc name env

let update_alias aliases name = function
  | None -> List.remove_assoc name aliases
  | Some target -> (name, target) :: List.remove_assoc name aliases

let restore_env entry_env out_env =
  List.map
    (fun (name, labels) ->
      (name, Option.value ~default:labels (List.assoc_opt name out_env)))
    entry_env

let join_envs entry_env paths =
  List.map
    (fun (name, labels) ->
      let joined =
        List.fold_left
          (fun acc path ->
            match List.assoc_opt name path with
            | Some path_labels -> merge_unique acc path_labels
            | None -> acc)
          labels paths
      in
      (name, joined))
    entry_env

(* Assignments can occur inside match/try bodies nested in an
   expression, where the enclosing statement environment cannot be
   threaded through expression evaluation. They are recorded here
   (latest assignment per name wins) and merged into the environment
   after every statement, which conservatively reflects them into
   the enclosing scope. *)
let apply_assigned state env =
  List.fold_left
    (fun env (name, labels) ->
      let current = Option.value ~default:[] (List.assoc_opt name env) in
      update_env env name (merge_unique current labels))
    env !(state.assigned_labels)

let record_assignment state name labels =
  state.assigned_labels :=
    (name, labels) :: List.remove_assoc name !(state.assigned_labels)

let rec flow_expression state env aliases expression =
  match expression with
  | Ast.Literal _ | Ast.Constructor _ | Ast.ConstructorValue _ -> ([], None)
  | Ast.Variable name -> (
      match List.assoc_opt name env with
      | Some labels -> (labels, List.assoc_opt name aliases)
      | None ->
          let labels =
            value_data_labels state.registry state.module_name name
          in
          let alias =
            match resolve_function_name state name with
            | Some qualified -> Some (Named_function qualified)
            | None -> None
          in
          (labels, alias))
  | Ast.List items | Ast.Tuple items | Ast.SetLiteral items
  | Ast.ArrayLiteral items ->
      ( List.fold_left
          (fun acc item ->
            merge_unique acc (fst (flow_expression state env aliases item)))
          [] items,
        None )
  | Ast.MapLiteral entries ->
      ( List.fold_left
          (fun acc (key, value) ->
            merge_unique
              (merge_unique acc
                 (fst (flow_expression state env aliases key)))
              (fst (flow_expression state env aliases value)))
          [] entries,
        None )
  | Ast.Call (callee, arguments) | Ast.CallIndirect (callee, arguments) ->
      flow_call state env aliases callee arguments
  | Ast.Closure closure -> flow_closure state env aliases closure
  | Ast.Field (record, _) -> (fst (flow_expression state env aliases record), None)
  | Ast.Binary (_, left, right) ->
      ( merge_unique
          (fst (flow_expression state env aliases left))
          (fst (flow_expression state env aliases right)),
        None )
  | Ast.Unary (_, operand) -> (fst (flow_expression state env aliases operand), None)
  | Ast.Conditional (condition, then_value, else_value) ->
      ( List.fold_left merge_unique []
          [
            fst (flow_expression state env aliases condition);
            fst (flow_expression state env aliases then_value);
            fst (flow_expression state env aliases else_value);
          ],
        None )
  | Ast.Match (scrutinee, cases) ->
      let scrutinee_labels =
        fst (flow_expression state env aliases scrutinee)
      in
      let result = ref [] in
      List.iter
        (fun (case : Ast.case) ->
          let case_env =
            pattern_bindings scrutinee_labels case.pattern @ env
          in
          (match case.guard with
          | None -> ()
          | Some guard -> ignore (flow_expression state case_env aliases guard));
          let _, _, value_labels =
            flow_block state case_env aliases case.body
          in
          result := merge_unique !result value_labels)
        cases;
      (!result, None)
  | Ast.Raise exception_ ->
      let labels = fst (flow_expression state env aliases exception_) in
      state.raise_labels := merge_unique !(state.raise_labels) labels;
      (labels, None)
  | Ast.Try (body, cases) -> flow_try state env aliases body cases None
  | Ast.TryFinally (body, cases, finalizer) ->
      flow_try state env aliases body cases (Some finalizer)
  | Ast.FString parts ->
      ( List.fold_left
          (fun acc part ->
            match part with
            | Ast.FLiteral _ -> acc
            | Ast.FExpression expression ->
                merge_unique acc
                  (fst (flow_expression state env aliases expression)))
          [] parts,
        None )
  | Ast.Index (collection, index) ->
      ( merge_unique
          (fst (flow_expression state env aliases collection))
          (fst (flow_expression state env aliases index)),
        None )
  | Ast.Propagate expr -> flow_expression state env aliases expr

and flow_try state env aliases body cases finalizer =
  let saved_raises = !(state.raise_labels) in
  state.raise_labels := [];
  let _, _, body_value = flow_block state env aliases body in
  let raised = !(state.raise_labels) in
  state.raise_labels := saved_raises;
  let result = ref body_value in
  List.iter
    (fun (case : Ast.case) ->
      let case_env = pattern_bindings raised case.pattern @ env in
      (match case.guard with
      | None -> ()
      | Some guard -> ignore (flow_expression state case_env aliases guard));
      let _, _, value_labels = flow_block state case_env aliases case.body in
      result := merge_unique !result value_labels)
    cases;
  (match finalizer with
  | None -> ()
  | Some finalizer -> ignore (flow_block state env aliases finalizer));
  (!result, None)

and flow_closure state env aliases closure =
  List.iter
    (fun (_, _, default) ->
      match default with
      | None -> ()
      | Some expression -> ignore (flow_expression state env aliases expression))
    closure.Ast.closure_params;
  let param_names =
    List.map (fun (name, _, _) -> name) closure.Ast.closure_params
  in
  let hits = ref [] in
  state.recorders := (param_names, hits) :: !(state.recorders);
  state.closure_depth := !(state.closure_depth) + 1;
  let param_env =
    List.map (fun name -> (name, [ "param:" ^ name ])) param_names
  in
  ignore (flow_block state (param_env @ env) aliases closure.Ast.closure_body);
  state.closure_depth := !(state.closure_depth) - 1;
  state.recorders := List.tl !(state.recorders);
  let indexed_hits =
    List.filter_map
      (fun param ->
        if List.mem param !hits then
          let rec index_of index = function
            | [] -> None
            | head :: _ when head = param -> Some index
            | _ :: rest -> index_of (index + 1) rest
          in
          Option.map (fun index -> (param, index)) (index_of 0 param_names)
        else None)
      param_names
  in
  let captured =
    List.fold_left
      (fun acc name ->
        match List.assoc_opt name env with
        | Some labels -> merge_unique acc (without_param_labels labels)
        | None -> acc)
      [] closure.Ast.closure_captures
  in
  (captured, Some (Closure_sink_params indexed_hits))

and flow_call state env aliases callee arguments =
  let combined =
    List.map
      (fun (argument : Ast.argument) ->
        (argument, flow_expression state env aliases argument.value))
      arguments
  in
  let arg_labels = List.map (fun (_, (labels, _)) -> labels) combined in
  let all_args = List.fold_left merge_unique [] arg_labels in
  let check_closure_sink params =
    List.iter
      (fun (param_name, index) ->
        let labels =
          match
            List.find_opt
              (fun ((argument : Ast.argument), _) ->
                argument.name = Some param_name)
              combined
          with
          | Some (_, (labels, _)) -> labels
          | None -> (
              match List.nth_opt combined index with
              | Some (_, (labels, _)) -> labels
              | None -> [])
        in
        (* Raw labels: concrete secret/tenant labels are flagged,
           and a `param:` label records the enclosing closure's
           sink parameter when this call sits inside that closure. *)
        check_sink_argument state labels)
      params
  in
  let direct_labels target_name called_name =
    if called_name = "declassify" || target_name = "declassify" then (
      check_declassify_call state arguments;
      [])
    else if
      target_name = "std_io::print" || target_name = "__print"
      || called_name = "__print"
    then (
      List.iter (check_sink_argument state) arg_labels;
      [])
    else if target_name = "__secure_log" || called_name = "__secure_log" then
      []
    else
      merge_unique
        (function_data_labels state.registry state.module_name target_name)
        all_args
  in
  match callee with
  | Ast.Variable name
    when List.mem_assoc name env && not (List.mem_assoc name aliases) ->
      (merge_unique (Option.value ~default:[] (List.assoc_opt name env)) all_args, None)
  | Ast.Variable name -> (
      let alias =
        match List.assoc_opt name aliases with
        | Some _ as found -> found
        | None -> (
            match resolve_function_name state name with
            | Some qualified -> Some (Named_function qualified)
            | None -> None)
      in
      match alias with
      | Some (Closure_sink_params params) ->
          check_closure_sink params;
          (all_args, None)
      | Some (Named_function target) -> (direct_labels target name, None)
      | None -> (direct_labels name name, None))
  | _ -> (
      let callee_labels, callee_alias =
        flow_expression state env aliases callee
      in
      match callee_alias with
      | Some (Closure_sink_params params) ->
          check_closure_sink params;
          (merge_unique callee_labels all_args, None)
      | Some (Named_function target) ->
          (merge_unique callee_labels (direct_labels target ""), None)
      | None -> (merge_unique callee_labels all_args, None))

and flow_block state env aliases statements =
  List.fold_left
    (fun (env, aliases, _) statement ->
      let env, aliases, value = flow_statement state env aliases statement in
      (apply_assigned state env, aliases, value))
    (env, aliases, []) statements

and flow_statement state env aliases statement =
  let scoped_block block_env block =
    let out_env, _, value = flow_block state block_env aliases block in
    (restore_env block_env out_env, value)
  in
  match statement with
  | Ast.Expr expression ->
      let labels, _ = flow_expression state env aliases expression in
      (env, aliases, labels)
  | Ast.Let let_decl ->
      let env0 =
        if let_decl.Ast.let_recursive then (let_decl.Ast.let_name, []) :: env
        else env
      in
      let labels, alias = flow_expression state env0 aliases let_decl.let_value in
      state.assigned_labels :=
        List.remove_assoc let_decl.Ast.let_name !(state.assigned_labels);
      ( update_env env let_decl.Ast.let_name labels,
        update_alias aliases let_decl.Ast.let_name alias,
        [] )
  | Ast.Assign (name, value, _) ->
      let labels, alias = flow_expression state env aliases value in
      record_assignment state name labels;
      (update_env env name labels, update_alias aliases name alias, [])
  | Ast.FieldAssign (base, _, value, _) ->
      let labels, _ = flow_expression state env aliases value in
      let current = Option.value ~default:[] (List.assoc_opt base env) in
      let merged = merge_unique current labels in
      record_assignment state base merged;
      (update_env env base merged, aliases, [])
  | Ast.NestedFieldAssign (base, _, value, _) ->
      let labels, _ = flow_expression state env aliases value in
      let current = Option.value ~default:[] (List.assoc_opt base env) in
      let merged = merge_unique current labels in
      record_assignment state base merged;
      (update_env env base merged, aliases, [])
  | Ast.IndexAssign (base, index, value, _) ->
      let index_labels, _ = flow_expression state env aliases index in
      let labels, _ = flow_expression state env aliases value in
      let current = Option.value ~default:[] (List.assoc_opt base env) in
      let merged =
        merge_unique (merge_unique current index_labels) labels
      in
      record_assignment state base merged;
      (update_env env base merged, aliases, [])
  | Ast.Return (value, _) -> (
      match value with
      | None -> (env, aliases, [])
      | Some expression ->
          let labels, _ = flow_expression state env aliases expression in
          if !(state.closure_depth) = 0 then
            state.return_labels :=
              merge_unique !(state.return_labels) labels;
          (env, aliases, []))
  | Ast.If if_stmt ->
      ignore (flow_expression state env aliases if_stmt.condition);
      let then_env, _ = scoped_block env if_stmt.then_body in
      let elif_results =
        List.map
          (fun (condition, body) ->
            ignore (flow_expression state env aliases condition);
            fst (scoped_block env body))
          if_stmt.elifs
      in
      let else_present = Option.is_some if_stmt.else_body in
      let else_env =
        match if_stmt.else_body with
        | None -> []
        | Some body -> [ fst (scoped_block env body) ]
      in
      let paths =
        then_env :: (elif_results @ else_env)
        @ (if else_present then [] else [ env ])
      in
      (join_envs env paths, aliases, [])
  | Ast.While (condition, body, _) ->
      ignore (flow_expression state env aliases condition);
      let body_env, _ = scoped_block env body in
      let joined = join_envs env [ env; body_env ] in
      let body_env2, _ = scoped_block joined body in
      (join_envs env [ env; body_env; body_env2 ], aliases, [])
  | Ast.For (name, iterable, body, _) ->
      let labels, _ = flow_expression state env aliases iterable in
      let body_env, _ = scoped_block ((name, labels) :: env) body in
      (join_envs env [ env; body_env ], aliases, [])
  | Ast.With (_, body, _) ->
      let body_env, _ = scoped_block env body in
      (join_envs env [ env; body_env ], aliases, [])
  | Ast.Borrow (_, _, _, body, _) | Ast.SpawnScope (body, _) ->
      let body_env, _ = scoped_block env body in
      (join_envs env [ env; body_env ], aliases, [])
  | Ast.Select (cases, _) ->
      let paths =
        List.map
          (fun (case : Ast.select_case) ->
            (match case.Ast.select_expr with
            | None -> ()
            | Some expr -> ignore (flow_expression state env aliases expr));
            let case_env =
              match case.Ast.select_name with
              | None -> env
              | Some name -> (name, []) :: env
            in
            fst (scoped_block case_env case.Ast.select_body))
          cases
      in
      (join_envs env (env :: paths), aliases, [])
  | Ast.Errdefer body ->
      let body_env, _ = scoped_block env body in
      (join_envs env [ env; body_env ], aliases, [])
  | Ast.Break | Ast.Continue -> (env, aliases, [])

let make_flow_state registry checked_module func_name =
  {
    registry;
    module_name = checked_module.Checker.checked_module_name;
    policies = checked_module.Checker.checked_module_policy;
    module_caps =
      Option.value ~default:[] checked_module.Checker.checked_module_caps;
    module_effects =
      Option.value ~default:[] checked_module.Checker.checked_module_effects;
    func_name;
    return_labels = ref [];
    raise_labels = ref [];
    assigned_labels = ref [];
    closure_depth = ref 0;
    recorders = ref [];
  }

let check_function_flow registry checked_module checked_function =
  let info = checked_function.Checker.checked_function_info in
  if checked_function.Checker.checked_function_body <> [] then (
    let state = make_flow_state registry checked_module info.func_short_name in
    let env0 =
      List.map
        (fun (param : Check_registry.param_info) -> (param.param_name, []))
        info.func_params
    in
    (* A nested `with unsafe:` block needs an explicit unsafe
       declaration on the function or module under
       #[policy(explicit_unsafe)]; the block walk cannot see the
       function declaration, so enforce it here by a syntactic scan
       performed before the flow walk. *)
    if List.mem "explicit_unsafe" state.policies then begin
      let rec contains_unsafe_with statements =
        List.exists
          (fun statement ->
            let in_block block = contains_unsafe_with block in
            match statement with
            | Ast.With (capabilities, body, _) ->
                List.exists (fun (name, _) -> name = "unsafe") capabilities
                || in_block body
            | Ast.Expr (Ast.Match (_, cases)) ->
                List.exists (fun (c : Ast.case) -> in_block c.body) cases
            | Ast.Expr (Ast.Try (body, cases)) ->
                in_block body
                || List.exists (fun (c : Ast.case) -> in_block c.body) cases
            | Ast.Expr (Ast.TryFinally (body, cases, finalizer)) ->
                in_block body
                || List.exists (fun (c : Ast.case) -> in_block c.body) cases
                || in_block finalizer
            | Ast.If if_stmt ->
                in_block if_stmt.then_body
                || List.exists (fun (_, body) -> in_block body) if_stmt.elifs
                || (match if_stmt.else_body with
                    | None -> false
                    | Some body -> in_block body)
            | Ast.While (_, body, _) | Ast.For (_, _, body, _)
            | Ast.Borrow (_, _, _, body, _) | Ast.SpawnScope (body, _)
            | Ast.Errdefer body ->
                in_block body
            | Ast.Select (cases, _) ->
                List.exists (fun (c : Ast.select_case) -> in_block c.select_body) cases
            | Ast.Expr (Ast.Closure closure) ->
                in_block closure.closure_body
            | _ -> false)
          statements
      in
      let declared =
        (match info.func_caps with
        | Some caps -> List.mem "unsafe" caps
        | None -> false)
        || (match info.func_effects with
            | Some effects -> List.mem "unsafe" effects
            | None -> false)
        || List.mem "unsafe" state.module_caps
        || List.mem "unsafe" state.module_effects
      in
      if
        contains_unsafe_with checked_function.Checker.checked_function_body
        && not declared
      then
        Check_error.fail ~code:"E_UNSAFE_EXPLICIT"
          ~message:
            ("`with unsafe:` in `" ^ info.func_short_name
           ^ "` under #[policy(explicit_unsafe)] requires an explicit \
              #[cap(unsafe)] or #[effect(unsafe)] declaration")
          ()
    end;
    ignore
      (flow_block state env0 [] checked_function.Checker.checked_function_body);
    let returned = !(state.return_labels) in
    let declared_labels = data_payload_labels info.func_attributes in
    if
      List.mem "secret" returned
      && not info.func_secret_return
      && not (List.mem "secret" declared_labels)
    then
      Check_error.fail ~code:"E_SECRET_PUBLIC"
        ~message:
          ("function `" ^ info.func_short_name
         ^ "` returns secret-derived data without #[data(secret)]")
        ~hints:
          [
            "declare #[data(secret)] on the function, or declassify the \
             value explicitly";
          ]
        ();
    if
      List.mem "tenant" returned
      && List.mem "no_tenant_leak" state.policies
      && not (List.mem "tenant" declared_labels)
    then
      Check_error.fail ~code:"E_TENANT_LEAK"
        ~message:
          ("function `" ^ info.func_short_name
         ^ "` returns tenant data without #[data(tenant)] under \
            #[policy(no_tenant_leak)]")
        ())

let check_value_flow registry checked_module checked_value =
  let info = checked_value.Checker.checked_value_info in
  let state = make_flow_state registry checked_module info.value_short_name in
  let labels, _ =
    flow_expression state [] [] checked_value.Checker.checked_value_expression
  in
  let declared_labels = data_payload_labels info.value_attributes in
  if
    List.mem "secret" labels
    && not info.value_secret
    && not (List.mem "secret" declared_labels)
  then
    Check_error.fail ~code:"E_SECRET_PUBLIC"
      ~message:
        ("value `" ^ info.value_short_name
       ^ "` is derived from secret data without #[data(secret)]")
      ~hints:[ "declare #[data(secret)] on the value, or declassify" ]
      ();
  if
    List.mem "tenant" labels
    && List.mem "no_tenant_leak" state.policies
    && not (List.mem "tenant" declared_labels)
  then
    Check_error.fail ~code:"E_TENANT_LEAK"
      ~message:
        ("value `" ^ info.value_short_name
       ^ "` is derived from tenant data without #[data(tenant)] under \
          #[policy(no_tenant_leak)]")
      ()

let check_module_policies registry checked_module =
  let policies = checked_module.Checker.checked_module_policy in
  let module_name = checked_module.Checker.checked_module_name in
  let check_confirmations context confirmations =
    if
      List.mem "migration" confirmations
      && not (List.mem "explicit_migration" policies)
    then
      Check_error.fail ~code:"E_MIGRATION_EXPLICIT"
        ~message:
          ("#[confirm(migration)] on " ^ context
         ^ " requires #[policy(explicit_migration)]")
        ()
    else if
      List.mem "explicit_migration" policies
      && (List.mem "legacy" confirmations || List.mem "dev_only" confirmations)
    then
      Check_error.fail ~code:"E_MIGRATION_EXPLICIT"
        ~message:
          ("legacy/dev_only confirmation on " ^ context
         ^ " is rejected under #[policy(explicit_migration)]; declare \
            migration explicitly")
        ()
  in
  check_confirmations "the module"
    checked_module.Checker.checked_module_confirmations;
  List.iter
    (fun checked_function ->
      check_confirmations
        ("function `" ^ checked_function.Checker.checked_function_info.func_short_name ^ "`")
        (confirmations_of
           checked_function.Checker.checked_function_info.func_attributes))
    checked_module.Checker.checked_functions;
  List.iter
    (fun checked_value ->
      check_confirmations
        ("value `" ^ checked_value.Checker.checked_value_info.value_short_name ^ "`")
        (confirmations_of
           checked_value.Checker.checked_value_info.value_attributes))
    checked_module.Checker.checked_values;
  if List.mem "no_public_secret" policies then begin
    let exposed short_name qualified_name =
      checked_module.Checker.checked_exposed_all
      || List.mem short_name checked_module.Checker.checked_exposed_names
      || List.mem qualified_name checked_module.Checker.checked_exposed_names
    in
    List.iter
      (fun checked_function ->
        let info = checked_function.Checker.checked_function_info in
        if
          exposed info.func_short_name info.func_qualified_name
          && (info.func_secret_return
             || List.mem "secret" (data_payload_labels info.func_attributes))
        then
          Check_error.fail ~code:"E_PUBLIC_SECRET"
            ~message:
              ("exposed function `" ^ info.func_short_name
             ^ "` carries #[data(secret)] under #[policy(no_public_secret)]")
            ~hints:
              [
                "remove the secret return from the public API, or drop \
                 the policy";
              ]
            ())
      checked_module.Checker.checked_functions;
    List.iter
      (fun checked_value ->
        let info = checked_value.Checker.checked_value_info in
        if
          exposed info.value_short_name info.value_qualified_name
          && (info.value_secret
             || List.mem "secret" (data_payload_labels info.value_attributes))
        then
          Check_error.fail ~code:"E_PUBLIC_SECRET"
            ~message:
              ("exposed value `" ^ info.value_short_name
             ^ "` carries #[data(secret)] under #[policy(no_public_secret)]")
            ~hints:
              [
                "remove the secret value from the public API, or drop \
                 the policy";
              ]
            ())
      checked_module.Checker.checked_values
  end;
  if List.mem "explicit_unsafe" policies then
    Hashtbl.iter
      (fun _ (info : Check_registry.function_info) ->
        if info.func_module = module_name && Option.is_some info.func_extern
        then
          let declared =
            (match info.func_caps with Some caps -> List.mem "unsafe" caps | None -> false)
            || (match info.func_effects with
                | Some effects -> List.mem "unsafe" effects
                | None -> false)
            || List.mem "unsafe"
                 (Option.value ~default:[]
                    checked_module.Checker.checked_module_caps)
            || List.mem "unsafe"
                 (Option.value ~default:[]
                    checked_module.Checker.checked_module_effects)
          in
          if not declared then
            Check_error.fail ~code:"E_UNSAFE_EXPLICIT"
              ~message:
                ("extern function `" ^ info.func_short_name
               ^ "` under #[policy(explicit_unsafe)] requires an explicit \
                  #[cap(unsafe)] or #[effect(unsafe)] declaration")
              ())
      registry.Check_registry.functions


let check ~registry ?(strict = false) (checked_modules : Checker.checked_module list) =
  let functions : (string, Checker.checked_function) Hashtbl.t =
    Hashtbl.create 64
  in
  List.iter
    (fun (checked_module : Checker.checked_module) ->
      List.iter
        (fun (checked_function : Checker.checked_function) ->
          let name =
            checked_function.Checker.checked_function_info
              .func_qualified_name
          in
          Hashtbl.replace functions name checked_function)
        checked_module.checked_functions)
    checked_modules;
  let inferred = Hashtbl.create 64 in
  Hashtbl.iter (fun name _ -> Hashtbl.replace inferred name empty) functions;
  let rec saturate () =
    let changed = ref false in
    Hashtbl.iter
      (fun name (checked_function : Checker.checked_function) ->
        let own = scan_block empty checked_function.checked_function_body in
        let called_names =
          called_functions_in_block checked_function.checked_function_body
        in
        let called_requirements =
          List.fold_left
            (fun accumulated called ->
              match Hashtbl.find_opt inferred called with
              | Some requirements ->
                  {
                    caps = merge_unique accumulated.caps requirements.caps;
                    effects =
                      merge_unique accumulated.effects requirements.effects;
                    privs =
                      Check_attributes.merge_privileges accumulated.privs
                        requirements.privs;
                  }
              | None -> (
                  (* Extern declarations are not checked functions, so
                     they never enter [inferred]; seed their declared
                     privileges (the `ffi.native` default) so a safe
                     wrapper propagates the requirement to its callers. *)
                  match
                    Hashtbl.find_opt registry.Check_registry.functions
                      called
                  with
                  | Some info -> (
                      match info.Check_registry.func_privileges with
                      | Some declared ->
                          {
                            accumulated with
                            privs =
                              Check_attributes.merge_privileges
                                accumulated.privs declared;
                          }
                      | None -> accumulated)
                  | None -> accumulated))
            empty called_names
        in
        (* Body-less declarations (functions reconstructed from a .piai
           contract) carry their requirements only in explicit
           #[cap]/#[effect] attributes; seed those as the requirements
           when there is no body to scan. *)
        let declared =
          if checked_function.checked_function_body = [] then
            {
              caps =
                Option.value
                  ~default:[]
                  checked_function.Checker.checked_function_info
                    .func_caps;
              effects =
                Option.value
                  ~default:[]
                  checked_function.Checker.checked_function_info
                    .func_effects;
              privs =
                Option.value
                  ~default:[]
                  checked_function.Checker.checked_function_info
                    .func_privileges;
            }
          else empty
        in
        let next =
          {
            caps =
              merge_unique (merge_unique own.caps declared.caps)
                called_requirements.caps;
            effects =
              merge_unique (merge_unique own.effects declared.effects)
                called_requirements.effects;
            privs =
              Check_attributes.merge_privileges
                (Check_attributes.merge_privileges own.privs declared.privs)
                called_requirements.privs;
          }
        in
        let current = Hashtbl.find inferred name in
        if current <> next then (
          Hashtbl.replace inferred name next;
          changed := true))
      functions;
    if !changed then saturate ()
  in
  saturate ();
  let module_info module_name =
    Hashtbl.find_opt registry.Check_registry.modules module_name
  in
  let func_info name = Hashtbl.find_opt registry.Check_registry.functions name in
  let caps_checked checked_module checked_function =
    let module_caps = checked_module.Checker.checked_module_caps in
    let function_caps =
      checked_function.Checker.checked_function_info.func_caps
    in
    let policies = checked_module.checked_module_policy in
    strict
    || Option.is_some module_caps
    || Option.is_some function_caps
    || List.mem "no_ambient_capabilities" policies
  in
  let effects_checked checked_module checked_function =
    let module_effects = checked_module.Checker.checked_module_effects in
    let function_effects =
      checked_function.Checker.checked_function_info.func_effects
    in
    strict || Option.is_some module_effects || Option.is_some function_effects
  in
  (* In strict mode an undeclared internal function may still call what
     its own transitive inference covers; the declaration obligation
     bites at the exposed boundary (see the per-function strict check
     below), where wrappers must state their envelope explicitly. *)
  let inferred_caps_of checked_function =
    match
      Hashtbl.find_opt inferred
        checked_function.Checker.checked_function_info.func_qualified_name
    with
    | Some requirements -> requirements.caps
    | None -> []
  in
  let inferred_effects_of checked_function =
    match
      Hashtbl.find_opt inferred
        checked_function.Checker.checked_function_info.func_qualified_name
    with
    | Some requirements -> requirements.effects
    | None -> []
  in
  let caller_caps checked_module checked_function =
    match checked_function.Checker.checked_function_info.func_caps with
    | Some caps -> caps
    | None -> (
        match checked_module.Checker.checked_module_caps with
        | Some caps -> caps
        | None -> if strict then inferred_caps_of checked_function else [])
  in
  let caller_effects checked_module checked_function =
    match checked_function.Checker.checked_function_info.func_effects with
    | Some effects -> effects
    | None -> (
        match checked_module.Checker.checked_module_effects with
        | Some effects -> effects
        | None ->
            if strict then inferred_effects_of checked_function else [])
  in
  let required name =
    match Hashtbl.find_opt inferred name with
    | Some requirements -> requirements
    | None -> empty
  in
  let builtin_privilege name =
    let make priv_name =
      { Check_attributes.priv_name = priv_name; priv_params = [] }
    in
    match name with
    | "__print" | "__secure_log" | "__eprint" -> [ make "stdio.print" ]
    | "__read_line" | "__read_all" -> [ make "stdio.read" ]
    | "__read_file" | "__read_file_chunks" | "__file_exists" | "__is_dir"
    | "__list_dir" | "__read_file_bytes" | "__file_stat" ->
        [ make "filesystem.read" ]
    | "__write_file" | "__make_dir" | "__remove_path" | "__rename_path"
    | "__append_file" -> [ make "filesystem.write" ]
    | "__get_env" -> [ make "env.read" ]
    | "__now" | "__now_monotonic_ms" -> [ make "time.read" ]
    | "__sleep_ms" -> [ make "time.sleep" ]
    | "__random_int" -> [ make "rng.int" ]
    | "__random_bytes" -> [ make "rng.bytes" ]
    | "__tcp_connect" -> [ make "net.connect" ]
    | "__tcp_listen" -> [ make "net.listen" ]
    | "__tcp_accept" -> [ make "net.accept" ]
    | "__tcp_send" -> [ make "net.send" ]
    | "__tcp_recv" -> [ make "net.recv" ]
    | "__tcp_close" -> [ make "net.close" ]
    | "__tcp_local_port" -> [ make "net.local_port" ]
    | "__udp_bind" | "__udp_send_to" | "__udp_recv_from" | "__udp_close" ->
        [ make "net.udp" ]
    | "__set_sock_timeout" | "__poll_readable" -> [ make "net.timeout" ]
    | "__tls_connect" | "__tls_connect_verified" | "__tls_send" | "__tls_recv" | "__tls_close"
    | "__tls_listen" | "__tls_accept" -> [ make "net.tls" ]
    | "__sha256" | "__sha256_new" | "__sha256_update" | "__sha256_final" -> [ make "crypto.hash" ]
    | "__hmac_sha256" -> [ make "crypto.mac" ]
    | "__pbkdf2_sha256" | "__argon2id" -> [ make "crypto.kdf" ]
    | "__chacha20_poly1305_encrypt" | "__aead_enc_new"
    | "__aead_stream_update" | "__aead_enc_final" -> [ make "crypto.encrypt" ]
    | "__chacha20_poly1305_decrypt" | "__aead_dec_new" | "__aead_dec_final" -> [ make "crypto.decrypt" ]
    | "__ed25519_public" | "__ed25519_sign" | "__ed25519_verify"
    | "__x25519_public" | "__x25519_shared" -> [ make "crypto.sign" ]
    | "__exec_argv" | "__exec_argv_ex" | "__exec_argv_capture" -> [ make "process.exec" ]
    | "__sql_exec" | "__sql_exec_typed" | "__sql_query" | "__sql_query_typed" -> [ make "db.execute" ]
    | _ -> []
  in
  let builtin_requirements name =
    let privs = builtin_privilege name in
    match name with
    | "__print" | "__secure_log" | "__eprint" | "__read_line" | "__read_all" ->
        { caps = [ "stdio" ]; effects = [ "stdio" ]; privs }
    | "__read_file" | "__read_file_chunks" | "__write_file"
    | "__file_exists" | "__is_dir" | "__list_dir" | "__make_dir"
    | "__remove_path" | "__rename_path" | "__append_file"
    | "__read_file_bytes" | "__file_stat" ->
        { caps = [ "fs" ]; effects = [ "fs" ]; privs }
    | "__get_env" -> { caps = [ "env" ]; effects = [ "env" ]; privs }
    | "__now" | "__now_monotonic_ms" | "__sleep_ms" ->
        { caps = [ "time" ]; effects = [ "time" ]; privs }
    | "__random_int" -> { caps = [ "rng" ]; effects = [ "rng" ]; privs }
    | "__tcp_connect" | "__tcp_listen" | "__tcp_accept" | "__tcp_send"
    | "__tcp_recv" | "__tcp_close" | "__tcp_local_port" | "__udp_bind"
    | "__udp_send_to" | "__udp_recv_from" | "__udp_close"
    | "__set_sock_timeout" | "__poll_readable" | "__tls_connect" | "__tls_connect_verified" | "__tls_send" | "__tls_recv"
    | "__tls_close" | "__tls_listen" | "__tls_accept" ->
        { caps = [ "net" ]; effects = [ "net" ]; privs }
    | "__sha256" | "__sha256_new" | "__sha256_update" | "__sha256_final"
    | "__hmac_sha256" | "__pbkdf2_sha256" | "__argon2id"
    | "__chacha20_poly1305_encrypt" | "__chacha20_poly1305_decrypt"
    | "__aead_enc_new" | "__aead_dec_new" | "__aead_stream_update"
    | "__aead_enc_final" | "__aead_dec_final"
    | "__ed25519_public" | "__ed25519_sign" | "__ed25519_verify"
    | "__x25519_public" | "__x25519_shared" ->
        { caps = [ "crypto" ]; effects = [ "crypto" ]; privs }
    | "__random_bytes" -> { caps = [ "rng" ]; effects = [ "rng" ]; privs }
    | "__exec_argv" | "__exec_argv_ex" | "__exec_argv_capture" -> { caps = [ "process" ]; effects = [ "process" ]; privs }
    | "__sql_exec" | "__sql_exec_typed" | "__sql_query" | "__sql_query_typed" -> { caps = [ "db" ]; effects = [ "db" ]; privs }
    | "spawn" | "block_on" | "spawn_value" | "await" | "channel"
    | "thread_pool" | "pool_submit" | "pool_shutdown"
    | "channel_with_capacity" | "send" | "recv" | "recv_blocking" | "close"
    | "cancel" ->
        { caps = [ "spawn" ]; effects = [ "spawn" ]; privs = [] }
    | "panic" | "assert" -> { caps = []; effects = [ "fail" ]; privs = [] }
    | _ -> empty
  in
  (* Module-chain helpers: a nested module (`outer::inner`) narrows its
     ancestors, and the file-level module is the library ceiling. *)
  let split_module_name name =
    let rec scan segment_start index segments =
      if index >= String.length name then
        List.rev
          (String.sub name segment_start (index - segment_start) :: segments)
      else if
        name.[index] = ':'
        && index + 1 < String.length name
        && name.[index + 1] = ':'
      then
        scan (index + 2) (index + 2)
          (String.sub name segment_start (index - segment_start) :: segments)
      else scan segment_start (index + 1) segments
    in
    scan 0 0 []
  in
  let module_prefixes name =
    (* Longest (most specific) prefix first: the module itself, then
       each ancestor up to the file-level library module. *)
    let rec collect current accumulated = function
      | [] -> accumulated
      | segment :: rest ->
          let current =
            if current = "" then segment else current ^ "::" ^ segment
          in
          collect current (current :: accumulated) rest
    in
    collect "" [] (split_module_name name)
  in
  let chain_privileges module_name =
    List.filter_map
      (fun prefix ->
        match Hashtbl.find_opt registry.Check_registry.modules prefix with
        | Some info ->
            Option.map (fun privs -> (prefix, privs)) info.module_privileges
        | None -> None)
      (module_prefixes module_name)
  in
  (* Post-check validations run after per-function checking, when the
     session span points at the last item checked; strict errors take
     the first span found in the function body instead. *)
  let rec first_statement_span statements =
    match statements with
    | [] -> None
    | statement :: rest -> (
        let nested =
          match statement with
          | Ast.While (_, body, _) | Ast.For (_, _, body, _)
          | Ast.With (_, body, _) | Ast.Borrow (_, _, _, body, _)
          | Ast.SpawnScope (body, _) | Ast.Errdefer body ->
              first_statement_span body
          | Ast.Break | Ast.Continue -> None
          | Ast.Select (cases, _) ->
              let rec in_cases = function
                | [] -> None
                | c :: cs -> (
                    match c.Ast.select_span with
                    | Some _ as span -> span
                    | None -> (
                        match first_statement_span c.Ast.select_body with
                        | Some _ as span -> span
                        | None -> in_cases cs))
              in
              in_cases cases
          | Ast.If stmt -> (
              match stmt.Ast.if_span with
              | Some _ as span -> span
              | None -> (
                  match first_statement_span stmt.Ast.then_body with
                  | Some _ as span -> span
                  | None ->
                      let in_elifs =
                        List.fold_left
                          (fun found (_, body) ->
                            match found with
                            | Some _ -> found
                            | None -> first_statement_span body)
                          None stmt.Ast.elifs
                      in
                      (match in_elifs with
                       | Some _ -> in_elifs
                       | None -> (
                           match stmt.Ast.else_body with
                           | Some body -> first_statement_span body
                           | None -> None))))
          | Ast.Expr _ | Ast.Let _ | Ast.Assign _ | Ast.FieldAssign _
          | Ast.NestedFieldAssign _ | Ast.IndexAssign _ | Ast.Return _ ->
              None
        in
        match nested with
        | Some _ as span -> span
        | None -> (
            let own =
              match statement with
              | Ast.Let decl -> decl.Ast.let_span
              | Ast.Assign (_, _, span) | Ast.FieldAssign (_, _, _, span)
              | Ast.NestedFieldAssign (_, _, _, span)
              | Ast.IndexAssign (_, _, _, span)
              | Ast.Return (_, span) | Ast.While (_, _, span)
              | Ast.For (_, _, _, span) | Ast.With (_, _, span)
              | Ast.Borrow (_, _, _, _, span) | Ast.SpawnScope (_, span)
              | Ast.Select (_, span) ->
                  span
              | Ast.If stmt -> stmt.Ast.if_span
              | Ast.Expr _ | Ast.Errdefer _ | Ast.Break | Ast.Continue ->
                  None
            in
            match own with Some _ as span -> span | None -> first_statement_span rest))
  in
  let module_ceiling_privileges checked_module =
    let own = checked_module.Checker.checked_module_privileges in
    let ancestors =
      match chain_privileges checked_module.Checker.checked_module_name with
      | (_, privs) :: _ -> Some privs
      | [] -> None
    in
    match own with Some _ as declared -> declared | None -> ancestors
  in
  let effective_privileges checked_module checked_function =
    match checked_function.Checker.checked_function_info.func_privileges with
    | Some _ as declared -> declared
    | None -> module_ceiling_privileges checked_module
  in
  let required_privileges called_name =
    let builtin = builtin_requirements called_name in
    if builtin.privs <> [] then builtin.privs
    else
      match func_info called_name with
      | Some info -> (
          match info.Check_registry.func_privileges with
          | Some declared -> declared
          | None -> (required called_name).privs)
      | None -> (required called_name).privs
  in
  let with_privileges with_caps =
    List.concat_map Check_attributes.privileges_for_cap with_caps
  in
  (* Literal-size/name checks: statically known call arguments must fit
     the caller's declared bounds. Dynamic values are the declaring
     function's obligation, exactly as for `#[cap]` today. *)
  let literal_int_of_expr = function
    | Ast.Literal (Ast.IntLiteral raw) ->
        let cleaned = String.split_on_char '_' raw |> String.concat "" in
        int_of_string_opt cleaned
    | Ast.Unary (Ast.Negate, Ast.Literal (Ast.IntLiteral raw)) ->
        let cleaned = String.split_on_char '_' raw |> String.concat "" in
        Option.map (fun value -> -value) (int_of_string_opt cleaned)
    | _ -> None
  in
  let rec literal_size_of_expr = function
    | Ast.Literal (Ast.StringLiteral text) -> Some (String.length text)
    | Ast.Literal (Ast.BytesLiteral text) -> Some (String.length text)
    | Ast.Binary (Ast.Add, left, right) -> (
        match (literal_size_of_expr left, literal_size_of_expr right) with
        | Some a, Some b -> Some (a + b)
        | _ -> None)
    | Ast.FString parts ->
        let rec total = function
          | [] -> Some 0
          | Ast.FLiteral text :: rest -> (
              match total rest with Some n -> Some (n + String.length text) | None -> None)
          | Ast.FExpression _ :: _ -> None
        in
        total parts
    | Ast.Conditional (_, then_value, else_value) -> (
        match (literal_size_of_expr then_value, literal_size_of_expr else_value) with
        | Some a, Some b when a = b -> Some a
        | _ -> None)
    | _ -> None
  in
  let argument_at arguments name index =
    match
      List.find_opt (fun (a : Ast.argument) -> a.name = Some name) arguments
    with
    | Some argument -> Some argument.value
    | None -> Option.map (fun (a : Ast.argument) -> a.value) (List.nth_opt arguments index)
  in
  let check_literal_privileges allowed called_name arguments =
    let find_privilege priv_name =
      List.find_opt (fun p -> p.Check_attributes.priv_name = priv_name) allowed
    in
    let limit_fail message =
      Check_error.fail ~code:"E_PRIVILEGE_LIMIT" ~message
        ~hints:
          [
            "widen the declared bound in #[privileges(...)] or pass a \
             smaller value";
          ]
        ()
    in
    let bound_of priv_name param_name =
      match find_privilege priv_name with
      | Some privilege -> (
          match List.assoc_opt param_name privilege.Check_attributes.priv_params with
          | Some (Check_attributes.PInt bound) -> Some bound
          | _ -> None)
      | None -> None
    in
    let list_of priv_name param_name =
      match find_privilege priv_name with
      | Some privilege -> (
          match List.assoc_opt param_name privilege.Check_attributes.priv_params with
          | Some (Check_attributes.PStrList values) -> Some values
          | Some (Check_attributes.PIntList values) ->
              Some (List.map string_of_int values)
          | _ -> None)
      | None -> None
    in
    let check_size priv_name argument_name index =
      match bound_of priv_name "max_bytes" with
      | None -> ()
      | Some bound -> (
          match argument_at arguments argument_name index with
          | Some expr -> (
              match literal_size_of_expr expr with
              | Some size when size > bound ->
                  limit_fail
                    (("literal argument to `" ^ called_name ^ "` is "
                     ^ string_of_int size
                     ^ " bytes, exceeding declared `"
                     ^ Check_attributes.privilege_string
                         (Option.get (find_privilege priv_name))
                     ^ "`"))
              | _ -> ())
          | None -> ())
    in
    let check_int_bound priv_name param_name argument_name index =
      match bound_of priv_name param_name with
      | None -> ()
      | Some bound -> (
          match argument_at arguments argument_name index with
          | Some expr -> (
              match literal_int_of_expr expr with
              | Some value when value > bound ->
                  limit_fail
                    (("literal argument " ^ string_of_int value ^ " to `"
                     ^ called_name ^ "` exceeds declared bound " ^ param_name
                     ^ "=" ^ string_of_int bound))
              | _ -> ())
          | None -> ())
    in
    let check_name_in_list priv_name param_name argument_name index =
      match list_of priv_name param_name with
      | None -> ()
      | Some allowed_values -> (
          match argument_at arguments argument_name index with
          | Some (Ast.Literal (Ast.StringLiteral text)) ->
              if not (List.mem text allowed_values) then
                limit_fail
                  (("literal `" ^ text ^ "` passed to `" ^ called_name
                  ^ "` is not in declared `" ^ priv_name ^ "(" ^ param_name
                  ^ "=[...])` (allowed: "
                  ^ String.concat ", " allowed_values ^ ")"))
          | Some (Ast.List (head :: _)) when param_name = "commands" -> (
              match head with
              | Ast.Literal (Ast.StringLiteral text) ->
                  if not (List.mem text allowed_values) then
                    limit_fail
                      (("literal command `" ^ text ^ "` passed to `"
                      ^ called_name ^ "` is not in declared `process.exec(commands=[...])`"))
              | _ -> ())
          | _ -> ())
    in
    let check_path_in_scopes priv_name argument_name index =
      match list_of priv_name "paths" with
      | None -> ()
      | Some allowed_scopes -> (
          match argument_at arguments argument_name index with
          | Some (Ast.Literal (Ast.StringLiteral text)) ->
              if not (Check_attributes.path_in_scopes allowed_scopes text) then
                limit_fail
                  (("literal path `" ^ text ^ "` passed to `" ^ called_name
                  ^ "` is outside declared `" ^ priv_name
                  ^ "(paths=[...])` (allowed scopes: "
                  ^ String.concat ", " allowed_scopes ^ ")"))
          | _ -> ())
    in
    let check_int_in_list priv_name param_name argument_name index =
      match list_of priv_name param_name with
      | None -> ()
      | Some allowed_values -> (
          match argument_at arguments argument_name index with
          | Some expr -> (
              match literal_int_of_expr expr with
              | Some value ->
                  if not (List.mem (string_of_int value) allowed_values) then
                    limit_fail
                      (("literal port " ^ string_of_int value ^ " passed to `"
                      ^ called_name ^ "` is not in declared `" ^ priv_name
                      ^ "(" ^ param_name ^ "=[...])`"))
              | _ -> ())
          | None -> ())
    in
    let check_range () =
      let lo = bound_of "rng.int" "min" in
      let hi = bound_of "rng.int" "max" in
      let check_one bound_opt index is_min =
        match (bound_opt, argument_at arguments "" index) with
        | Some bound, Some expr -> (
            match literal_int_of_expr expr with
            | Some value ->
                if (is_min && value < bound) || ((not is_min) && value > bound) then
                  limit_fail
                    (("literal argument " ^ string_of_int value ^ " to `"
                     ^ called_name ^ "` is outside declared `rng.int` range"))
            | None -> ())
        | _ -> ()
      in
      check_one lo 0 true;
      check_one hi 1 false
    in
    match called_name with
    | "__read_file" | "__read_file_chunks" | "std_fs::read_file"
    | "std_fs::read_chunks" | "__file_exists" | "std_fs::exists" | "__is_dir"
    | "std_fs::is_dir" | "__list_dir" | "std_fs::list_dir"
    | "__read_file_bytes" | "std_fs::read_bytes" | "__file_stat"
    | "std_fs::stat" ->
        check_path_in_scopes "filesystem.read" "path" 0
    | "__write_file" | "std_fs::write_file" ->
        check_size "filesystem.write" "content" 1;
        check_path_in_scopes "filesystem.write" "path" 0
    | "__append_file" | "std_fs::append" ->
        check_size "filesystem.write" "content" 1;
        check_path_in_scopes "filesystem.write" "path" 0
    | "__make_dir" | "std_fs::make_dir" | "__remove_path" | "std_fs::remove" ->
        check_path_in_scopes "filesystem.write" "path" 0
    | "__rename_path" | "std_fs::rename" ->
        check_path_in_scopes "filesystem.write" "path" 0;
        check_path_in_scopes "filesystem.write" "path" 1
    | "std_fs::write_file_safe" ->
        check_size "filesystem.write" "content" 1
    | "__tcp_send" | "std_net::tcp_send" -> check_size "net.send" "data" 1
    | "__print" | "__secure_log" | "__eprint" | "std_io::print"
    | "std_io::secure_log" | "std_io::eprint" | "std_io::print_html" ->
        check_size "stdio.print" "value" 0
    | "__get_env" | "std_env::get_env" | "std_env::get_secret" ->
        check_name_in_list "env.read" "names" "name" 0
    | "__tcp_connect" | "std_net::tcp_connect" ->
        check_name_in_list "net.connect" "hosts" "host" 0
    | "__tcp_listen" | "std_net::tcp_listen" ->
        check_name_in_list "net.listen" "hosts" "host" 0;
        check_int_in_list "net.listen" "ports" "port" 1
    | "__tcp_recv" | "std_net::tcp_recv" ->
        check_int_bound "net.recv" "max_bytes" "max_bytes" 1
    | "__random_bytes" | "std_crypto::random_bytes" ->
        check_int_bound "rng.bytes" "max_bytes" "count" 0
    | "__random_int" | "std_rng::random_int" -> check_range ()
    | "__exec_argv" | "__exec_argv_ex" | "__exec_argv_capture" | "__shell_command_with_cwd" | "__shell_command_with_env" | "std_process::command" ->
        check_name_in_list "process.exec" "commands" "program" 0
    | "__pbkdf2_sha256" | "std_crypto::pbkdf2_sha256"
    | "std_crypto::derive_key" ->
        check_int_bound "crypto.kdf" "max_iterations" "iterations" 2
    | "__chacha20_poly1305_encrypt" | "std_crypto::encrypt_with_nonce" ->
        check_size "crypto.encrypt" "plaintext" 2
    | "__chacha20_poly1305_decrypt" | "std_crypto::decrypt_with_nonce" ->
        check_size "crypto.decrypt" "ciphertext" 2
    | _ -> ()
  in
  let check_call ~checked_module ~checked_function ~with_caps ~with_effects
      ~called_name ~arguments ~span () =
    let called_requirements =
      let builtins = builtin_requirements called_name in
      if builtins <> empty then builtins else required called_name
    in
    let called_info = func_info called_name in
    let _ = called_info in
    (* Capabilities and effects are independent dimensions: a caller
       that declares only #[effect(...)] must still have its effects
       checked, and vice versa. *)
    if caps_checked checked_module checked_function then (
      let allowed =
        merge_unique (caller_caps checked_module checked_function) with_caps
      in
      let module_ceiling = checked_module.checked_module_caps in
      let _ = module_ceiling in
      if not (subset called_requirements.caps allowed) then
        Check_error.fail ~code:"E_CAP_MISSING_CALLER"
          ~message:
            ("caller capabilities " ^ String.concat ", " allowed
           ^ " do not cover required capabilities "
            ^ String.concat ", " called_requirements.caps
            ^ " for `" ^ called_name ^ "`")
          ?span
          ~hints:
            [
              "add `with ...`, add `#[cap(...)]`, or call a narrower exposed \
               wrapper";
            ]
          ());
    if effects_checked checked_module checked_function then (
      let allowed =
          merge_unique
            (caller_effects checked_module checked_function)
            with_effects
        in
        if not (subset called_requirements.effects allowed) then
          Check_error.fail ~code:"E_EFFECT_MISSING_CALLER"
            ~message:
              ("caller effects " ^ String.concat ", " allowed
             ^ " do not cover required effects "
              ^ String.concat ", " called_requirements.effects
              ^ " for `" ^ called_name ^ "`")
            ?span
            ~hints:
              [
                "declare `#[effect(...)]`, enable module envelope, or \
                 encapsulate in a safe wrapper";
              ]
            ());
    (match effective_privileges checked_module checked_function with
    | None -> ()
    | Some declared ->
        let allowed =
          Check_attributes.merge_privileges declared
            (with_privileges with_caps)
        in
        let required_privs = required_privileges called_name in
        let missing = Check_attributes.call_missing required_privs allowed in
        if missing <> [] then
          let is_primitive = (builtin_requirements called_name).privs <> [] in
          Check_error.fail
            ~code:
              (if is_primitive then "E_PRIVILEGE_MISSING"
              else "E_PRIVILEGE_MISSING_CALLER")
            ~message:
              ("caller privileges "
              ^ String.concat ", "
                  (List.map Check_attributes.privilege_string allowed)
              ^ " do not cover required privileges "
              ^ String.concat ", "
                  (List.map Check_attributes.privilege_string missing)
              ^ " for `" ^ called_name ^ "`")
            ?span
            ~hints:
              [
                "declare the missing privilege with #[privileges(...)] at \
                 the function or module level, widen its bound, or call a \
                 narrower exposed wrapper";
              ]
            ()
        else check_literal_privileges allowed called_name arguments)
  in
  let rec check_expression checked_module checked_function with_caps with_effects aliases expression
      =
    let recurse = check_expression checked_module checked_function with_caps with_effects aliases in
    match expression with
    | Ast.Literal _ | Ast.Variable _ | Ast.Constructor _
    | Ast.ConstructorValue _ ->
        ()
    | Ast.List items | Ast.Tuple items | Ast.SetLiteral items
    | Ast.ArrayLiteral items ->
        List.iter recurse items
    | Ast.MapLiteral entries ->
        List.iter (fun (k, v) -> recurse k; recurse v) entries
    | Ast.Call (callee, arguments) ->
        (match callee with
        | Ast.Variable name when String.contains name ':' ->
            check_call ~checked_module ~checked_function ~with_caps
              ~with_effects ~called_name:name ~arguments ~span:None ()
        | Ast.Variable name
          when
            List.mem name
              [
                "__print";
                "__secure_log";
                "__read_line";
                "__read_all";
                "__eprint";
                "__read_file";
                "__read_file_chunks";
                "__write_file";
                "__file_exists";
                "__is_dir";
                "__list_dir";
                "__make_dir";
                "__remove_path";
                "__rename_path";
                "__append_file";
                "__read_file_bytes";
                "__file_stat";
                "__get_env";
                "__now";
                "__now_monotonic_ms";
                "__sleep_ms";
                "__random_int";
                "__tcp_connect";
                "__tcp_listen";
                "__tcp_accept";
                "__tcp_send";
                "__tcp_recv";
                "__tcp_close";
                "__tcp_local_port";
                "__udp_bind";
                "__udp_send_to";
                "__udp_recv_from";
                "__udp_close";
                "__set_sock_timeout";
                "__poll_readable";
                "__tls_connect";
                "__tls_connect_verified";
                "__tls_send";
                "__tls_recv";
                "__tls_close";
                "__tls_listen";
                "__tls_accept";
                "__sha256";
                "__sha256_new";
                "__sha256_update";
                "__sha256_final";
                "__aead_enc_new";
                "__aead_dec_new";
                "__aead_stream_update";
                "__aead_enc_final";
                "__aead_dec_final";
                "__hmac_sha256";
                "__pbkdf2_sha256";
                "__argon2id";
                "__random_bytes";
                "__chacha20_poly1305_encrypt";
                "__chacha20_poly1305_decrypt";
                "__ed25519_public";
                "__ed25519_sign";
                "__ed25519_verify";
                "__x25519_public";
                "__x25519_shared";
                "__exec_argv";
                "__exec_argv_ex";
                "__exec_argv_capture";
                "__sql_exec";
                "__sql_exec_typed";
                "__sql_query";
                "__sql_query_typed";
                "panic";
                "assert";
                "spawn";
                "block_on";
                "spawn_value";
                "await";
                "channel";
                "channel_with_capacity";
                "thread_pool";
                "pool_submit";
                "pool_shutdown";
                "send";
                "recv";
                "recv_blocking";
                "close";
                "cancel";
              ] ->
            check_call ~checked_module ~checked_function ~with_caps
              ~with_effects ~called_name:name ~arguments ~span:None ()
        | Ast.Variable name -> (
            match List.assoc_opt name aliases with
            | Some target ->
                check_call ~checked_module ~checked_function ~with_caps
                  ~with_effects ~called_name:target ~arguments ~span:None ()
            | None -> ())
        | _ -> recurse callee);
        List.iter
          (fun (argument : Ast.argument) -> recurse argument.value)
          arguments
    | Ast.CallIndirect (Ast.Variable name, arguments) ->
        (match List.assoc_opt name aliases with
        | Some target ->
            check_call ~checked_module ~checked_function ~with_caps
              ~with_effects ~called_name:target ~arguments ~span:None ()
        | None -> recurse (Ast.Variable name));
        List.iter
          (fun (argument : Ast.argument) -> recurse argument.value)
          arguments
    | Ast.CallIndirect (callee, arguments) ->
        recurse callee;
        List.iter
          (fun (argument : Ast.argument) -> recurse argument.value)
          arguments
    | Ast.Closure closure ->
        ignore
          (check_block checked_module checked_function with_caps with_effects
             aliases closure.closure_body)
    | Ast.Field (record, _) -> recurse record
    | Ast.Binary (_, left, right) ->
        recurse left;
        recurse right
    | Ast.Unary (_, operand) -> recurse operand
    | Ast.Conditional (condition, then_value, else_value) ->
        recurse condition;
        recurse then_value;
        recurse else_value
    | Ast.Match (scrutinee, cases) ->
        recurse scrutinee;
        List.iter
          (fun (case : Ast.case) ->
            (match case.guard with None -> () | Some guard -> recurse guard);
            ignore
              (check_block checked_module checked_function with_caps
                 with_effects aliases case.body))
          cases
    | Ast.Raise exception_ -> recurse exception_
    | Ast.Try (body, cases) ->
        ignore
          (check_block checked_module checked_function with_caps with_effects
             aliases body);
        List.iter
          (fun (case : Ast.case) ->
            (match case.guard with None -> () | Some guard -> recurse guard);
            ignore
              (check_block checked_module checked_function with_caps
                 with_effects aliases case.body))
          cases
    | Ast.TryFinally (body, cases, finalizer) ->
        ignore
          (check_block checked_module checked_function with_caps with_effects
             aliases body);
        List.iter
          (fun (case : Ast.case) ->
            (match case.guard with None -> () | Some guard -> recurse guard);
            ignore
              (check_block checked_module checked_function with_caps
                 with_effects aliases case.body))
          cases;
        ignore
          (check_block checked_module checked_function with_caps with_effects
             aliases finalizer)
    | Ast.FString parts ->
        List.iter
          (fun part ->
            match part with
            | Ast.FLiteral _ -> ()
            | Ast.FExpression expression -> recurse expression)
          parts
    | Ast.Index (collection, index) ->
        recurse collection;
        recurse index
    | Ast.Propagate expr -> recurse expr
  and check_block checked_module checked_function with_caps with_effects
      aliases statements =
    match statements with
    | [] -> aliases
    | statement :: rest ->
        let aliases =
          check_statement checked_module checked_function with_caps
            with_effects aliases statement
        in
        check_block checked_module checked_function with_caps with_effects
          aliases rest
  and check_statement checked_module checked_function with_caps with_effects
      aliases statement =
    (* Returns the alias environment after this statement; branch
       bodies are checked with the entry environment and their local
       aliases do not escape (conservative: an alias assigned to an
       outer variable inside a branch is rechecked from the entry
       environment on later paths). *)
    let bind_alias name value =
      match value with
      | Ast.Variable target when String.contains target ':' ->
          (name, target) :: List.remove_assoc name aliases
      | _ -> List.remove_assoc name aliases
    in
    let check_expr =
      check_expression checked_module checked_function with_caps with_effects
        aliases
    in
    let check_body =
      check_block checked_module checked_function with_caps with_effects
        aliases
    in
    match statement with
    | Ast.Expr expression ->
        check_expr expression;
        aliases
    | Ast.Let let_decl ->
        check_expr let_decl.let_value;
        bind_alias let_decl.let_name let_decl.let_value
    | Ast.Assign (name, value, _) ->
        check_expr value;
        bind_alias name value
    | Ast.FieldAssign (_, _, value, _) ->
        check_expr value;
        aliases
    | Ast.NestedFieldAssign (_, _, value, _) ->
        check_expr value;
        aliases
    | Ast.IndexAssign (_, index, value, _) ->
        check_expr index;
        check_expr value;
        aliases
    | Ast.Return (value, _) -> (
        match value with
        | None -> aliases
        | Some value ->
            check_expr value;
            aliases)
    | Ast.If if_stmt -> (
        check_expr if_stmt.condition;
        ignore (check_body if_stmt.then_body);
        List.iter
          (fun (condition, body) ->
            check_expr condition;
            ignore (check_body body))
          if_stmt.elifs;
        (match if_stmt.else_body with
        | None -> ()
        | Some body -> ignore (check_body body));
        aliases)
    | Ast.While (condition, body, _) ->
        check_expr condition;
        ignore (check_body body);
        aliases
    | Ast.For (_, iterable, body, _) ->
        check_expr iterable;
        ignore (check_body body);
        aliases
    | Ast.With (capabilities, body, _) ->
        let local_caps = List.map (fun (name, _) -> name) capabilities in
        let local_effects =
          List.filter_map (fun name -> effect_of_cap name) local_caps
        in
        ignore
          (check_block checked_module checked_function
             (merge_unique with_caps local_caps)
             (merge_unique with_effects local_effects)
             aliases body);
        aliases
    | Ast.Borrow (_, _, _, body, _) | Ast.SpawnScope (body, _) ->
        ignore (check_body body);
        aliases
    | Ast.Select (cases, _) ->
        List.iter
          (fun (case : Ast.select_case) ->
            Option.iter check_expr case.Ast.select_expr;
            ignore (check_body case.Ast.select_body))
          cases;
        aliases
    | Ast.Errdefer body ->
        ignore (check_body body);
        aliases
    | Ast.Break | Ast.Continue -> aliases

  in
  List.iter
    (fun checked_module ->
      let module_name = checked_module.Checker.checked_module_name in
      let _module_info = module_info module_name in
      check_module_policies registry checked_module;
      (* Nested modules narrow their ancestors: each level's declared
         privileges must fit inside the next declared ancestor. *)
      let chain = chain_privileges module_name in
      let rec check_chain = function
        | (name, privs) :: ((ancestor_name, ancestor_privs) :: _ as rest) ->
            if not (Check_attributes.narrowing_ok privs ancestor_privs) then
              Check_error.fail ~code:"E_PRIVILEGE_OUTSIDE_MODULE"
                ~message:
                  ("module `" ^ name ^ "` privileges ["
                  ^ String.concat ", "
                      (List.map Check_attributes.privilege_string privs)
                  ^ "] exceed the ceiling of ancestor module `"
                  ^ ancestor_name ^ "` ["
                  ^ String.concat ", "
                      (List.map Check_attributes.privilege_string ancestor_privs)
                  ^ "]")
                ~hints:
                  [
                    "narrow the inner module declaration, or widen the \
                     ancestor (library) declaration";
                  ]
                ();
            check_chain rest
        | _ -> ()
      in
      check_chain chain;
      List.iter
        (check_value_flow registry checked_module)
        checked_module.Checker.checked_values;
      List.iter
        (fun checked_value ->
          let info = checked_value.Checker.checked_value_info in
          let inferred_value =
            scan_expression empty checked_value.Checker.checked_value_expression
          in
          let ceiling = module_ceiling_privileges checked_module in
          (match info.Check_registry.value_privileges with
          | Some declared -> (
              match ceiling with
              | Some ceiling_privs
                when not
                       (Check_attributes.narrowing_ok declared ceiling_privs) ->
                  Check_error.fail ~code:"E_PRIVILEGE_OUTSIDE_MODULE"
                    ~message:
                      ("value `" ^ info.Check_registry.value_short_name
                      ^ "` privileges exceed the module ceiling")
                    ()
              | _ -> ())
          | None -> ());
          let effective =
            match info.Check_registry.value_privileges with
            | Some _ as declared -> declared
            | None -> ceiling
          in
          match effective with
          | None -> ()
          | Some declared ->
              if
                not
                  (Check_attributes.privilege_names_subset inferred_value.privs
                     declared)
              then
                Check_error.fail ~code:"E_PRIVILEGE_MISSING"
                  ~message:
                    ("value `" ^ info.Check_registry.value_short_name
                    ^ "` uses privileges ["
                    ^ String.concat ", "
                        (List.map Check_attributes.privilege_string
                           inferred_value.privs)
                    ^ "] outside its declared privileges ["
                    ^ String.concat ", "
                        (List.map Check_attributes.privilege_string declared)
                    ^ "]")
                  ())
        checked_module.Checker.checked_values;
      List.iter
        (fun checked_function ->
          let name =
            checked_function.Checker.checked_function_info
              .func_qualified_name
          in
          let inferred_requirements = required name in
          let module_caps = checked_module.checked_module_caps in
          let module_effects = checked_module.checked_module_effects in
          (* Strict mode: an exposed function whose inferred caps,
             effects or privileges are non-empty must state an envelope
             (function- or module-level #[cap]/#[effect]/#[privileges]).
             Pure, capability-free functions need no declaration. *)
          if strict && checked_function.checked_function_info.func_exposed
          then (
            let info = checked_function.checked_function_info in
            let has_priv_decl =
              Option.is_some info.func_privileges
              || Option.is_some (module_ceiling_privileges checked_module)
            in
            let has_cap_decl =
              Option.is_some info.func_caps
              || Option.is_some module_caps
              || has_priv_decl
            in
            let has_effect_decl =
              Option.is_some info.func_effects
              || Option.is_some module_effects
              || has_priv_decl
            in
            let short = info.func_short_name in
            let strict_span =
              first_statement_span checked_function.checked_function_body
            in
            if inferred_requirements.caps <> [] && not has_cap_decl then
              Check_error.fail ~code:"E_STRICT_UNDECLARED" ?span:strict_span
                ~message:
                  ("strict mode: exposed function `" ^ short
                 ^ "` requires capabilities ["
                 ^ String.concat ", " inferred_requirements.caps
                 ^ "] but declares no #[cap(...)] or #[privileges(...)] \
                    envelope (function or module level)")
                ~hints:
                  [
                    "declare #[cap(...)] on the function or its module, \
                     or narrow the function behind a declared wrapper";
                  ]
                ();
            if inferred_requirements.effects <> [] && not has_effect_decl then
              Check_error.fail ~code:"E_STRICT_UNDECLARED" ?span:strict_span
                ~message:
                  ("strict mode: exposed function `" ^ short
                 ^ "` has effects ["
                 ^ String.concat ", " inferred_requirements.effects
                 ^ "] but declares no #[effect(...)] or \
                    #[privileges(...)] envelope (function or module level)")
                ~hints:
                  [
                    "declare #[effect(...)] on the function or its module, \
                     or narrow the function behind a declared wrapper";
                  ]
                ();
            if inferred_requirements.privs <> [] && not has_priv_decl then
              Check_error.fail ~code:"E_STRICT_UNDECLARED" ?span:strict_span
                ~message:
                  ("strict mode: exposed function `" ^ short
                 ^ "` requires privileges ["
                 ^ String.concat ", "
                     (List.map
                        Check_attributes.privilege_string
                        inferred_requirements.privs)
                 ^ "] but declares no #[privileges(...)] envelope \
                    (function or module level)")
                ~hints:
                  [
                    "declare #[privileges(...)] on the function or its \
                     module, narrowing any module ceiling";
                  ]
                ());
          (match checked_function.checked_function_info.func_caps with
          | Some explicit_caps ->
              if
                checked_module.checked_module_caps <> None
                && not
                     (subset explicit_caps
                        (Option.value ~default:[] module_caps))
              then
                Check_error.fail ~code:"E_CAP_OUTSIDE_MODULE"
                  ~message:
                    ("explicit function caps exceed module envelope: "
                   ^ checked_function.checked_function_info.func_short_name)
                  ()
          | None -> ());
          if
            checked_module.checked_module_caps <> None
            && not
                 (subset inferred_requirements.caps
                    (Option.value ~default:[] module_caps))
          then
            Check_error.fail ~code:"E_CAP_OUTSIDE_MODULE"
              ~message:
                ("required caps exceed module envelope for `"
               ^ checked_function.checked_function_info.func_short_name ^ "`")
              ();
          (match checked_function.checked_function_info.func_effects with
          | Some [] -> ()
          | Some explicit_effects ->
              if not (subset inferred_requirements.effects explicit_effects)
              then
                Check_error.fail ~code:"E_EFFECT_NOT_SUBSET"
                  ~message:
                    ("function effects outside explicit #[effect]: required="
                    ^ String.concat ", " inferred_requirements.effects
                    ^ "; allowed="
                    ^ String.concat ", " explicit_effects)
                  ();
              if
                module_effects <> None
                && not
                     (subset explicit_effects
                        (Option.value ~default:[] module_effects))
              then
                Check_error.fail ~code:"E_EFFECT_OUTSIDE_MODULE"
                  ~message:"explicit function effects exceed module envelope" ()
          | None -> ());
          let explicit_pure =
            checked_function.checked_function_info.func_effects = Some []
          in
          if explicit_pure && inferred_requirements.effects <> [] then
            Check_error.fail ~code:"E_PURE_VIOLATION"
              ~message:
                ("pure function `"
               ^ checked_function.checked_function_info.func_short_name
               ^ "` has effects: "
                ^ String.concat ", " inferred_requirements.effects)
              ();
          if module_effects = Some [] && inferred_requirements.effects <> []
          then
            Check_error.fail ~code:"E_PURE_VIOLATION"
              ~message:
                ("module `#[effect(pure)]` forbids effects in `"
               ^ checked_function.checked_function_info.func_short_name ^ "`")
              ();
          if
            module_effects <> None
            && not
                 (subset inferred_requirements.effects
                    (Option.value ~default:[] module_effects))
          then
            Check_error.fail ~code:"E_EFFECT_OUTSIDE_MODULE"
              ~message:
                ("required effects exceed module envelope for `"
               ^ checked_function.checked_function_info.func_short_name ^ "`")
              ();
          let privilege_ceiling = module_ceiling_privileges checked_module in
          (match
             ( checked_function.checked_function_info.func_privileges,
               privilege_ceiling )
           with
          | Some declared, Some ceiling
            when not (Check_attributes.narrowing_ok declared ceiling) ->
              Check_error.fail ~code:"E_PRIVILEGE_OUTSIDE_MODULE"
                ~message:
                  ("explicit function privileges ["
                  ^ String.concat ", "
                      (List.map Check_attributes.privilege_string declared)
                  ^ "] exceed module ceiling ["
                  ^ String.concat ", "
                      (List.map Check_attributes.privilege_string ceiling)
                  ^ "] for `"
                  ^ checked_function.checked_function_info.func_short_name
                  ^ "`")
                ~hints:
                  [
                    "narrow the function declaration to fit the module \
                     ceiling, or widen the module declaration";
                  ]
                ()
          | _ -> ());
          (match privilege_ceiling with
          | Some ceiling
            when not
                   (Check_attributes.privilege_names_subset
                      inferred_requirements.privs ceiling) ->
              Check_error.fail ~code:"E_PRIVILEGE_OUTSIDE_MODULE"
                ~message:
                  ("required privileges ["
                  ^ String.concat ", "
                      (List.map Check_attributes.privilege_string
                         inferred_requirements.privs)
                  ^ "] exceed module ceiling ["
                  ^ String.concat ", "
                      (List.map Check_attributes.privilege_string ceiling)
                  ^ "] for `"
                  ^ checked_function.checked_function_info.func_short_name
                  ^ "`")
                ()
          | _ -> ());
          ignore (check_block checked_module checked_function [] [] []
            checked_function.checked_function_body);
          check_function_flow registry checked_module checked_function)
        checked_module.checked_functions)
    checked_modules;
  inferred
