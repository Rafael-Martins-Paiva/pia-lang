open Check_registry
open Check_resolve

let synthetic_builtin_type name expected =
  let default =
    match name with
    | "__print" | "__secure_log" | "__eprint" -> Some (TFun ([ TStr ], TUnit))
    | "__read_file" -> Some (TFun ([ TStr ], TResult (TStr, TStr)))
    | "__read_file_safe" ->
        Some
          (TFun ([ TNamed ("FilePathSafe", []) ], TResult (TStr, TStr)))
    | "__file_exists" -> Some (TFun ([ TStr ], TBool))
    | "__is_dir" -> Some (TFun ([ TStr ], TBool))
    | "__list_dir" -> Some (TFun ([ TStr ], TResult (TList TStr, TStr)))
    | "__make_dir" -> Some (TFun ([ TStr ], TResult (TUnit, TStr)))
    | "__remove_path" -> Some (TFun ([ TStr ], TResult (TUnit, TStr)))
    | "__rename_path" -> Some (TFun ([ TStr; TStr ], TResult (TUnit, TStr)))
    | "__append_file" -> Some (TFun ([ TStr; TStr ], TResult (TUnit, TStr)))
    | "__read_file_bytes" -> Some (TFun ([ TStr ], TResult (TBytes, TStr)))
    | "__file_stat" ->
        Some (TFun ([ TStr ], TResult (TNamed ("std_fs::FileInfo", []), TStr)))
    | "__read_file_chunks" ->
        Some (TFun ([ TStr; TInt ], TResult (TList TStr, TStr)))
    | "__write_file" -> Some (TFun ([ TStr; TStr ], TResult (TUnit, TStr)))
    | "__write_file_safe" ->
        Some
          (TFun
             ([ TNamed ("FilePathSafe", []); TStr ], TResult (TUnit, TStr)))
    | "__get_env" -> Some (TFun ([ TStr ], TOption TStr))
    | "__now" -> Some (TFun ([], TInt))
    | "__now_monotonic_ms" -> Some (TFun ([], TInt))
    | "__sleep_ms" -> Some (TFun ([ TInt ], TUnit))
    | "__random_int" -> Some (TFun ([ TInt; TInt ], TInt))
    (* Socket handles are opaque: the gated primitives speak in the
       nominal handle types, not raw ints, so user code cannot forge
       a handle (ADR 0007 section 4). Runtime representation is the
       same boxed int; only the checker types change. *)
    | "__tcp_connect" ->
        Some
          (TFun
             ( [ TStr; TInt ],
               TResult (TNamed ("std_net_socket::Socket", []), TStr) ))
    | "__tcp_connect_public" ->
        Some
          (TFun
             ( [ TStr; TInt ],
               TResult (TNamed ("std_net_socket::Socket", []), TStr) ))
    | "__tcp_listen" ->
        Some
          (TFun
             ( [ TStr; TInt ],
               TResult (TNamed ("std_net_socket::Socket", []), TStr) ))
    | "__tcp_accept" ->
        Some
          (TFun
             ( [ TNamed ("std_net_socket::Socket", []) ],
               TResult (TNamed ("std_net_socket::Socket", []), TStr) ))
    | "__tcp_send" ->
        Some
          (TFun
             ( [ TNamed ("std_net_socket::Socket", []); TStr ],
               TResult (TInt, TStr) ))
    | "__tcp_recv" ->
        Some
          (TFun
             ( [ TNamed ("std_net_socket::Socket", []); TInt ],
               TResult (TStr, TStr) ))
    | "__tcp_close" ->
        Some
          (TFun
             ([ TNamed ("std_net_socket::Socket", []) ], TResult (TUnit, TStr)))
    | "__tcp_local_port" ->
        Some
          (TFun ([ TNamed ("std_net_socket::Socket", []) ], TResult (TInt, TStr)))
    | "__udp_bind" ->
        Some
          (TFun ([ TInt ], TResult (TNamed ("std_net_socket::Socket", []), TStr)))
    | "__udp_send_to" ->
        Some
          (TFun
             ( [ TNamed ("std_net_socket::Socket", []); TStr; TInt; TStr ],
               TResult (TInt, TStr) ))
    | "__udp_recv_from" ->
        Some
          (TFun
             ( [ TNamed ("std_net_socket::Socket", []); TInt ],
               TResult (TTuple [ TStr; TStr; TInt ], TStr) ))
    | "__udp_close" ->
        Some
          (TFun
             ([ TNamed ("std_net_socket::Socket", []) ], TResult (TUnit, TStr)))
    | "__poll_readable" ->
        Some
          (TFun
             ( [ TList (TNamed ("std_net_socket::Socket", [])); TInt ],
               TResult (TList (TNamed ("std_net_socket::Socket", [])), TStr) ))
    | "__set_sock_timeout" ->
        Some
          (TFun
             ( [ TNamed ("std_net_socket::Socket", []); TInt ],
               TResult (TUnit, TStr) ))
    | "__tls_connect_verified" ->
        Some
          (TFun
             ( [ TStr; TInt ],
               TResult (TNamed ("std_net_tls::TlsSocket", []), TStr) ))
    | "__tls_send" ->
        Some
          (TFun
             ( [ TNamed ("std_net_tls::TlsSocket", []); TStr ],
               TResult (TInt, TStr) ))
    | "__tls_recv" ->
        Some
          (TFun
             ( [ TNamed ("std_net_tls::TlsSocket", []); TInt ],
               TResult (TStr, TStr) ))
    | "__tls_close" ->
        Some
          (TFun
             ([ TNamed ("std_net_tls::TlsSocket", []) ], TResult (TUnit, TStr)))
    | "__tls_listener_close" ->
        Some
          (TFun
             ([ TNamed ("std_net_tls::TlsListener", []) ], TResult (TUnit, TStr)))
    | "__tls_listen" ->
        Some
          (TFun
             ( [ TInt; TStr; TStr ],
               TResult (TNamed ("std_net_tls::TlsListener", []), TStr) ))
    | "__tls_accept" ->
        Some
          (TFun
             ( [ TNamed ("std_net_tls::TlsListener", []) ],
               TResult (TNamed ("std_net_tls::TlsSocket", []), TStr) ))
    | "__sha256" -> Some (TFun ([ TStr ], TStr))
    | "__hmac_sha256" -> Some (TFun ([ TStr; TStr ], TStr))
    | "__pbkdf2_sha256" ->
        Some (TFun ([ TStr; TStr; TInt; TInt ], TResult (TStr, TStr)))
    | "__random_bytes" -> Some (TFun ([ TInt ], TResult (TStr, TStr)))
    | "__secret_wrap" ->
        let value = fresh_var () in
        Some (TFun ([ value ], TNamed ("Secret", [ value ])))
    | "__untrusted_wrap" ->
        let value = fresh_var () in
        Some (TFun ([ value ], TNamed ("Untrusted", [ value ])))
    | "__tenant_wrap" ->
        let value = fresh_var () in
        Some (TFun ([ value ], TNamed ("TenantScoped", [ value ])))
    | "__scoped_wrap" ->
        let tenant = fresh_var () in
        let value = fresh_var () in
        Some (TFun ([ tenant; value ], TNamed ("Scoped", [ tenant; value ])))
    | "__trusted_wrap" ->
        let value = fresh_var () in
        Some (TFun ([ value ], TNamed ("Trusted", [ value ])))
    | "__html_escape" -> Some (TFun ([ TStr ], TNamed ("SafeHtml", [])))
    | "__tenant_id" -> Some (TFun ([ TStr ], TNamed ("TenantId", [])))
    | "__has_grant" -> Some (TFun ([ TStr; TStr ], TBool))
    | "__secure_eq" -> Some (TFun ([ TStr; TStr ], TBool))
    | "__tenant_id_text" -> Some (TFun ([ TNamed ("TenantId", []) ], TStr))
    | "__sql_template" ->
        Some (TFun ([ TStr ], TResult (TNamed ("TrustedSqlString", []), TStr)))
    | "__shell_command" ->
        Some
          (TFun
             ([ TStr; TList TStr ], TResult (TNamed ("ShellCommand", []), TStr)))
    | "__shell_command_with_cwd" ->
        Some
          (TFun
             ( [ TStr; TList TStr; TStr ],
               TResult (TNamed ("ShellCommand", []), TStr) ))
    | "__shell_command_with_env" ->
        Some
          (TFun
             ( [ TStr; TList TStr; TList (TTuple [ TStr; TStr ]) ],
               TResult (TNamed ("ShellCommand", []), TStr) ))
    | "__exec_argv" ->
        Some (TFun ([ TNamed ("ShellCommand", []) ], TResult (TInt, TStr)))
    | "__exec_argv_capture" ->
        Some
          (TFun
             ( [ TNamed ("ShellCommand", []) ],
               TResult (TTuple [ TInt; TStr ], TStr) ))
    | "__trust_url" ->
        Some
          (TFun
             ( [ TStr; TInt; TStr; TList TStr ],
               TResult (TNamed ("UrlTrusted", []), TStr) ))
    | "__url_trusted_text" -> Some (TFun ([ TNamed ("UrlTrusted", []) ], TStr))
    | "__file_path_safe" ->
        Some
          (TFun ([ TStr; TStr ], TResult (TNamed ("FilePathSafe", []), TStr)))
    | "__file_path_text" -> Some (TFun ([ TNamed ("FilePathSafe", []) ], TStr))
    | "__chacha20_poly1305_encrypt" ->
        Some (TFun ([ TStr; TStr; TStr; TStr ], TResult (TStr, TStr)))
    | "__chacha20_poly1305_decrypt" ->
        Some (TFun ([ TStr; TStr; TStr; TStr ], TResult (TStr, TStr)))
    | "__read_line" -> Some (TFun ([], TOption TStr))
    | "__read_all" -> Some (TFun ([], TStr))
    | "__try_parse_int" -> Some (TFun ([ TStr ], TOption TInt))
    | "__try_parse_float" -> Some (TFun ([ TStr ], TOption TFloat))
    | "__builder_new" ->
        Some (TFun ([], TNamed ("std_string_builder::StringBuilder", [])))
    | "__builder_push" ->
        Some
          (TFun
             ([ TNamed ("std_string_builder::StringBuilder", []); TStr ], TUnit))
    | "__builder_build" ->
        Some (TFun ([ TNamed ("std_string_builder::StringBuilder", []) ], TStr))
    | "__builder_len" ->
        Some (TFun ([ TNamed ("std_string_builder::StringBuilder", []) ], TInt))
    | "__wipe_buffer" -> Some (TFun ([ fresh_var () ], TUnit))
    | "__ed25519_public" -> Some (TFun ([ TStr ], TResult (TStr, TStr)))
    | "__ed25519_sign" -> Some (TFun ([ TStr; TStr ], TResult (TStr, TStr)))
    | "__ed25519_verify" -> Some (TFun ([ TStr; TStr; TStr ], TBool))
    | "__x25519_public" -> Some (TFun ([ TStr ], TResult (TStr, TStr)))
    | "__x25519_shared" -> Some (TFun ([ TStr; TStr ], TResult (TStr, TStr)))
    | "__argon2id" ->
        Some (TFun ([ TStr; TStr; TInt; TInt; TInt ], TResult (TStr, TStr)))
    | "__sql_exec" ->
        Some
          (TFun
             ( [ TStr; TNamed ("TrustedSqlString", []); TList TStr ],
               TResult (TInt, TStr) ))
    | "__sql_exec_typed" ->
        Some
          (TFun
             ( [
                 TStr;
                 TNamed ("TrustedSqlString", []);
                 TList (TNamed ("std_sql::SqlParam", []));
               ],
               TResult (TInt, TStr) ))
    | "__sha256_new" ->
        Some
          (TFun ([], TResult (TNamed ("std_crypto_hash::Sha256Ctx", []), TStr)))
    | "__sha256_update" ->
        Some
          (TFun
             ( [ TNamed ("std_crypto_hash::Sha256Ctx", []); TStr ],
               TResult (TUnit, TStr) ))
    | "__sha256_final" ->
        Some
          (TFun
             ( [ TNamed ("std_crypto_hash::Sha256Ctx", []) ],
               TResult (TStr, TStr) ))
    | "__aead_enc_new" ->
        Some
          (TFun
             ( [ TStr; TStr; TStr ],
               TResult (TNamed ("std_crypto_aead::AeadStream", []), TStr) ))
    | "__aead_dec_new" ->
        Some
          (TFun
             ( [ TStr; TStr; TStr ],
               TResult (TNamed ("std_crypto_aead::AeadStream", []), TStr) ))
    | "__aead_stream_update" ->
        Some
          (TFun
             ( [ TNamed ("std_crypto_aead::AeadStream", []); TStr ],
               TResult (TStr, TStr) ))
    | "__aead_enc_final" ->
        Some
          (TFun
             ( [ TNamed ("std_crypto_aead::AeadStream", []) ],
               TResult (TStr, TStr) ))
    | "__aead_dec_final" ->
        Some
          (TFun
             ( [ TNamed ("std_crypto_aead::AeadStream", []); TStr ],
               TResult (TUnit, TStr) ))
    | "__sql_query" ->
        Some
          (TFun
             ( [ TStr; TNamed ("TrustedSqlString", []); TList TStr ],
               TResult (TList (TList TStr), TStr) ))
    | "__sql_query_typed" ->
        Some
          (TFun
             ( [
                 TStr;
                 TNamed ("TrustedSqlString", []);
                 TList (TNamed ("std_sql::SqlParam", []));
               ],
               TResult (TList (TList TStr), TStr) ))
    | "len" -> Some (TFun ([ fresh_var () ], TInt))
    | "to_char" -> Some (TFun ([ TInt ], TOption (TNamed ("char", []))))
    | "char_code" -> Some (TFun ([ TNamed ("char", []) ], TInt))
    | "char_at" -> Some (TFun ([ TStr; TInt ], TOption (TNamed ("char", []))))
    | "chars" -> Some (TFun ([ TStr ], TList (TNamed ("char", []))))
    | "char_lower" -> Some (TFun ([ TNamed ("char", []) ], TNamed ("char", [])))
    | "char_upper" -> Some (TFun ([ TNamed ("char", []) ], TNamed ("char", [])))
    | "to_str" -> Some (TFun ([ fresh_var () ], TStr))
    | "to_int" -> Some (TFun ([ TStr ], TInt))
    | "to_float" -> Some (TFun ([ TStr ], TFloat))
    | "panic" -> Some (TFun ([ TStr ], fresh_var ()))
    | "assert" -> Some (TFun ([ TBool; TStr ], TUnit))
    | "spawn" -> Some (TFun ([ TFun ([], TUnit) ], TInt))
    | "block_on" -> Some (TFun ([ TInt ], TUnit))
    | "cancel" -> Some (TFun ([ TInt ], TUnit))
    | "to_array" ->
        let element = fresh_var () in
        Some (TFun ([ TList element ], TNamed ("array", [ element ])))
    | "array_to_list" ->
        let element = fresh_var () in
        Some (TFun ([ TNamed ("array", [ element ]) ], TList element))
    | "array_push" ->
        let element = fresh_var () in
        Some
          (TFun
             ( [ TNamed ("array", [ element ]); element ],
               TNamed ("array", [ element ]) ))
    | "array_reserve" ->
        let element = fresh_var () in
        Some
          (TFun
             ( [ TNamed ("array", [ element ]); TInt ],
               TNamed ("array", [ element ]) ))
    | "spawn_value" ->
        let element = fresh_var () in
        Some (TFun ([ TFun ([], element) ], TNamed ("future", [ element ])))
    | "thread_pool" -> Some (TFun ([ TInt ], TNamed ("thread_pool", [])))
    | "pool_submit" ->
        let element = fresh_var () in
        Some
          (TFun
             ( [ TNamed ("thread_pool", []); TFun ([], element) ],
               TNamed ("future", [ element ]) ))
    | "pool_shutdown" -> Some (TFun ([ TNamed ("thread_pool", []) ], TUnit))
    | "await" ->
        let element = fresh_var () in
        Some (TFun ([ TNamed ("future", [ element ]) ], element))
    | "channel" -> Some (TFun ([], TNamed ("channel", [ fresh_var () ])))
    | "channel_with_capacity" ->
        Some (TFun ([ TInt ], TNamed ("channel", [ fresh_var () ])))
    | "send" ->
        let element = fresh_var () in
        Some (TFun ([ TNamed ("channel", [ element ]); element ], TUnit))
    | "recv" ->
        let element = fresh_var () in
        Some (TFun ([ TNamed ("channel", [ element ]) ], TOption element))
    | "recv_blocking" ->
        let element = fresh_var () in
        Some (TFun ([ TNamed ("channel", [ element ]) ], TOption element))
    | "close" -> Some (TFun ([ TNamed ("channel", [ fresh_var () ]) ], TUnit))
    | "__ref" ->
        let element = fresh_var () in
        Some (TFun ([ element; TStr ], TNamed ("&'a", [ element ])))
    | "__ref_mut" ->
        let element = fresh_var () in
        Some (TFun ([ element; TStr ], TNamed ("&'a mut", [ element ])))
    | "__deref" ->
        let element = fresh_var () in
        Some (TFun ([ TNamed ("&'a", [ element ]) ], element))
    | "__set_field" -> Some (TFun ([ fresh_var (); TStr; fresh_var () ], TUnit))
    | "__set_index" -> Some (TFun ([ fresh_var (); TInt; fresh_var () ], TUnit))
    | "__set_deref" -> Some (TFun ([ fresh_var (); fresh_var () ], TUnit))
    | "serialize" -> Some (TFun ([ fresh_var () ], TStr))
    | "deserialize" -> Some (TFun ([ TStr ], TOption (fresh_var ())))
    | "clone" ->
        let value = fresh_var () in
        Some (TFun ([ value ], value))
    | "declassify" ->
        let value = fresh_var () in
        Some (TFun ([ TStr; value ], value))
    | _ -> None
  in
  match default with
  | None -> None
  | Some default -> (
      match prune expected with
      | TFun _ | TFunNamed _ -> Some expected
      | _ -> Some default)

let synthetic_constructor_type registry aliases current_module name expected =
  match find_constructor current_module aliases registry name with
  | None -> None
  | Some ctor ->
      let payload =
        match ctor.ctor_kind with
        | ExceptionConstructor -> (
            match
              find_in registry.exception_payloads ctor.ctor_qualified_name
            with
            | Some payload -> payload
            | None -> [])
        | RecordConstructor -> (
            match find_in registry.types ctor.ctor_type with
            | Some { kind = RecordType fields; _ } ->
                List.map (fun field -> field.field_type) fields
            | _ -> [])
        | EnumConstructor -> (
            match find_in registry.types ctor.ctor_type with
            | Some { kind = EnumType cases; _ } -> (
                match
                  List.find_opt
                    (fun case -> case.enum_case_name = ctor.ctor_short_name)
                    cases
                with
                | Some case -> case.enum_payload
                | None -> [])
            | _ -> [])
      in
      let type_params =
        match find_in registry.types ctor.ctor_type with
        | Some info -> info.type_params
        | None -> []
      in
      let fresh_args = fresh_type_args type_params in
      let replacements = replacements type_params fresh_args in
      let payload = List.map (substitute_type replacements) payload in
      let result =
        match prune expected with
        | TFun (_, return_type) -> return_type
        | TFunNamed (_, return_type) -> return_type
        | _ -> TNamed (ctor.ctor_type, fresh_args)
      in
      Some (TFun (payload, result))

let synthetic_variable_type registry aliases current_module name expected =
  match synthetic_builtin_type name expected with
  | Some _ as builtin -> builtin
  | None -> (
      match find_function current_module aliases registry name with
      | Some info when info.func_type_params <> [] -> None
      | Some info ->
          Some
            (TFunNamed
               ( List.map
                   (fun param ->
                     (param.param_name, param.param_type, param.param_default))
                   info.func_params,
                 info.func_return ))
      | None -> (
          match find_value current_module aliases registry name with
          | Some info -> Some info.value_type
          | None -> None))

(* Instantiate a registered function's scheme: every scheme variable gets a
   fresh counterpart, mirroring the checker's per-call instantiation, so
   argument types can be unified against parameter types structurally. *)
let clone_scheme_type replacements type_ =
  let rec clone type_ =
    match type_ with
    | TUnit | TBool | TInt | TFloat | TStr | TBytes | TError -> type_
    | TVar var -> (
        match List.assoc_opt var.id replacements with
        | Some replacement -> replacement
        | None -> type_)
    | TList item -> TList (clone item)
    | TTuple items -> TTuple (List.map clone items)
    | TOption item -> TOption (clone item)
    | TResult (ok, error) -> TResult (clone ok, clone error)
    | TNamed (name, args) -> TNamed (name, List.map clone args)
    | TFun (params, return) -> TFun (List.map clone params, clone return)
    | TFunNamed (params, return) ->
        TFunNamed
          ( List.map
              (fun (name, type_, default) -> (name, clone type_, default))
              params,
            clone return )
    | TFunGeneric generic ->
        TFunGeneric
          {
            generic with
            generic_constraint_args =
              List.map
                (fun (param, name, tys) -> (param, name, List.map clone tys))
                generic.generic_constraint_args;
            generic_named_params =
              List.map
                (fun (name, type_, default) -> (name, clone type_, default))
                generic.generic_named_params;
            generic_return = clone generic.generic_return;
          }
  in
  clone type_

let instantiated_function_type registry aliases current_module name =
  match find_function current_module aliases registry name with
  | None -> None
  | Some info ->
      let replacements =
        List.map
          (fun (var : tyvar) -> (var.id, fresh_var ()))
          info.func_scheme_vars
      in
      Some
        (TFun
           ( List.map
               (fun param -> clone_scheme_type replacements param.param_type)
               info.func_params,
             clone_scheme_type replacements info.func_return ))

(* Resolve a derived type against the expected type without failing: fresh
   components of the derived type take the expected component, concrete
   derived components win. The checker has already validated the program;
   this only reconstructs types for Hir nodes. *)
let rec resolve_expected expected derived =
  match (prune derived, prune expected) with
  | TVar _, TVar _ -> derived
  | TVar _, _ -> expected
  | _, TVar _ -> derived
  | TList derived, TList expected -> TList (resolve_expected expected derived)
  | TOption derived, TOption expected ->
      TOption (resolve_expected expected derived)
  | TResult (d_ok, d_err), TResult (e_ok, e_err) ->
      TResult (resolve_expected e_ok d_ok, resolve_expected e_err d_err)
  | TTuple derived, TTuple expected
    when List.length derived = List.length expected ->
      TTuple (List.map2 resolve_expected expected derived)
  | TNamed (d_name, d_args), TNamed (e_name, e_args)
    when d_name = e_name && List.length d_args = List.length e_args ->
      TNamed (d_name, List.map2 resolve_expected e_args d_args)
  | _ -> derived

(* Unify an instantiated parameter type with a filled argument type,
   linking only fresh (`_`) instantiation variables. Named variables are
   scheme variables of an enclosing generic definition (or projections):
   linking one to a concrete type here would falsely constrain the scheme
   (e.g. unifying `str` with the `T` of `def print[T](value: T)`), which
   the checker rejects after the body is checked. *)
let rec safe_unify left right =
  match (prune left, prune right) with
  | TVar left_var, TVar right_var ->
      if left_var == right_var then ()
      else if left_var.name = "_" then link_var left_var right
      else link_var right_var left
  | TVar left_var, _ -> link_var left_var right
  | _, TVar right_var -> link_var right_var left
  | TList left, TList right -> safe_unify left right
  | TOption left, TOption right -> safe_unify left right
  | TResult (l_ok, l_err), TResult (r_ok, r_err) ->
      safe_unify l_ok r_ok;
      safe_unify l_err r_err
  | TTuple lefts, TTuple rights when List.length lefts = List.length rights ->
      List.iter2 safe_unify lefts rights
  | TNamed (l_name, l_args), TNamed (r_name, r_args)
    when l_name = r_name && List.length l_args = List.length r_args ->
      List.iter2 safe_unify l_args r_args
  | TFun (l_params, l_return), TFun (r_params, r_return) ->
      List.iter2 safe_unify l_params r_params;
      safe_unify l_return r_return
  | TFunNamed (l_params, l_return), TFunNamed (r_params, r_return) ->
      List.iter2
        (fun (_, l_type, _) (_, r_type, _) -> safe_unify l_type r_type)
        l_params r_params;
      safe_unify l_return r_return
  | _ -> ()

and link_var (var : tyvar) other =
  if var.name = "_" && not (occurs var other) then var.link <- Some other

(* Resolving a declared type inside the fill pass must be total: the
   checker already validated these annotations in its own environment;
   a resolution failure here (e.g. synthesized closures) degrades to a
   fresh variable instead of aborting compilation. *)
let resolve_declared_type current_module aliases registry type_env type_expr =
  try type_of_with_params current_module aliases registry type_env type_expr
  with Check_error.Check_error _ | Check_error.Errors _ -> fresh_var ()

(* The instantiated type of a direct callee, derived structurally: locals
   from the threaded variable environment, registered functions via scheme
   instantiation, builtins and plain values via the registry, constructors
   via synthetic_constructor_type. *)
(* A closure literal's signature from its declarations: parameter types
   resolved in the enclosing type-parameter environment, return type from
   the annotation when present. Used for closure callees (the checker
   rewrites indirect calls through forwarding closures). *)
let closure_signature_type current_module aliases registry type_env
    (closure : Ast.closure_decl) : ty =
  let params =
    List.map
      (fun (name, type_expr, default) ->
        ( name,
          resolve_declared_type current_module aliases registry type_env
            type_expr,
          default ))
      closure.closure_params
  in
  let return_type =
    match closure.closure_return with
    | Some type_expr ->
        resolve_declared_type current_module aliases registry type_env type_expr
    | None -> fresh_var ()
  in
  TFunNamed (params, return_type)

let instantiated_callee_type vars registry aliases current_module type_env
    expected callee =
  match callee with
  | Ast.Variable name -> (
      match List.assoc_opt name vars with
      | Some (type_, _, _) -> Some type_
      | None -> (
          match
            instantiated_function_type registry aliases current_module name
          with
          | Some _ as found -> found
          | None ->
              synthetic_variable_type registry aliases current_module name
                expected))
  | Ast.Constructor name | Ast.ConstructorValue name ->
      synthetic_constructor_type registry aliases current_module name expected
  | Ast.Closure closure ->
      Some
        (closure_signature_type current_module aliases registry type_env closure)
  | _ -> None

(* Some constructs carry their type deterministically, independent of
   operands and context: literals (via literal_type), f-strings (always
   str), comparisons/logic/membership (always bool). The synthetic-fill
   pass does not consult the identity table for them (the recorded type
   from the checker is exactly this value). *)
let local_literal_type = function
  | Ast.Literal literal -> Some (fst (Check_types.literal_type literal))
  | Ast.FString _ -> Some TStr
  | Ast.Binary (operator, _, _) -> (
      match operator with
      | Ast.And | Ast.Or | Ast.Equal | Ast.NotEqual | Ast.Less | Ast.LessEqual
      | Ast.Greater | Ast.GreaterEqual | Ast.In ->
          Some TBool
      | Ast.Add | Ast.Subtract | Ast.Multiply | Ast.Divide | Ast.Modulo
      | Ast.BitAnd | Ast.BitOr | Ast.BitXor | Ast.Shl | Ast.Shr ->
          None)
  | Ast.Unary (Ast.Not, _) -> Some TBool
  | _ -> None

(* Variable types without consulting the identity table: locals come from
   the checker environment threaded through the fill pass (checked first,
   mirroring check_variable, so shadowing is safe), everything else from
   the registry. Function results are converted back to the plain TFun
   shape the checker records. *)
(* Field type derived from the filled record type: record type parameters
   are substituted with the concrete arguments carried by `TNamed`. *)
let record_field_type registry record_type field_name =
  match prune (Check_types.strip_labels record_type) with
  | TNamed (type_name, type_args) -> (
      match find_in registry.types type_name with
      | Some { kind = RecordType fields; type_params; _ } -> (
          match
            List.find_opt
              (fun (field : field_info) -> field.field_name = field_name)
              fields
          with
          | Some field ->
              Some
                (substitute_type
                   (replacements type_params type_args)
                   field.field_type)
          | None -> None)
      | _ -> None)
  | _ -> None

let variable_type_of_name vars registry aliases current_module name expected =
  match List.assoc_opt name vars with
  | Some (type_, _, _) -> Some type_
  | None -> (
      match
        synthetic_variable_type registry aliases current_module name expected
      with
      | Some (TFunNamed (params, return_type)) ->
          Some
            (TFun
               ( List.map (fun (_, param_type, _) -> param_type) params,
                 return_type ))
      | Some _ as derived -> derived
      | None -> None)

(* Schema descriptors for deserialize[T]: nested Pia lists/strings
   built from the (final) element type, consumed by the runtime
   parser to validate and construct values of exactly that type. *)
let schema_string_expr text =
  { Hir.type_ = None; node = Hir.Literal (Ast.StringLiteral text) }

let schema_list_expr items = { Hir.type_ = None; node = Hir.List items }

let rec schema_hir registry type_ =
  match prune type_ with
  | TUnit -> schema_string_expr "unit"
  | TBool -> schema_string_expr "bool"
  | TInt -> schema_string_expr "int"
  | TFloat -> schema_string_expr "float"
  | TStr -> schema_string_expr "str"
  | TBytes -> schema_string_expr "bytes"
  | TList element ->
      schema_list_expr
        [ schema_string_expr "list"; schema_hir registry element ]
  | TOption element ->
      schema_list_expr
        [ schema_string_expr "option"; schema_hir registry element ]
  | TResult (ok, error) ->
      schema_list_expr
        [
          schema_string_expr "result";
          schema_hir registry ok;
          schema_hir registry error;
        ]
  | TTuple items ->
      schema_list_expr
        [
          schema_string_expr "tuple";
          schema_list_expr (List.map (schema_hir registry) items);
        ]
  | TNamed ("map", [ key; value ]) ->
      schema_list_expr
        [
          schema_string_expr "map";
          schema_hir registry key;
          schema_hir registry value;
        ]
  | TNamed ("set", [ element ]) ->
      schema_list_expr [ schema_string_expr "set"; schema_hir registry element ]
  | TNamed ("array", [ element ]) ->
      schema_list_expr
        [ schema_string_expr "array"; schema_hir registry element ]
  | TNamed (name, args) -> (
      match Hashtbl.find_opt registry.Check_registry.types name with
      | Some info -> (
          let replacements =
            List.combine info.Check_patterns.type_params args
          in
          let component type_ = substitute_type replacements type_ in
          match info.Check_patterns.kind with
          | RecordType fields ->
              schema_list_expr
                [
                  schema_string_expr "record";
                  schema_string_expr info.Check_patterns.type_short_name;
                  schema_list_expr
                    (List.map
                       (fun field ->
                         schema_list_expr
                           [
                             schema_string_expr field.field_name;
                             schema_hir registry (component field.field_type);
                           ])
                       fields);
                ]
          | EnumType cases ->
              schema_list_expr
                [
                  schema_string_expr "enum";
                  schema_list_expr
                    (List.map
                       (fun case ->
                         schema_list_expr
                           [
                             schema_string_expr case.enum_case_name;
                             schema_list_expr
                               (List.map
                                  (fun payload ->
                                    schema_hir registry (component payload))
                                  case.enum_payload);
                           ])
                       cases);
                ])
      | None -> schema_string_expr "unknown")
  | _ -> schema_string_expr "unknown"

(* Deserialize schema fixup: schemas are materialized during typed
   lowering, before the element type is necessarily linked (e.g. in
   match scrutinee position). Recompute them from the final call
   result types once the enclosing block is fully typed. *)
let rec fixup_deserialize_expr registry (expression : Hir.expression) =
  let node =
    match expression.Hir.node with
    | Hir.Literal _ | Hir.Variable _ | Hir.Constructor _
    | Hir.ConstructorValue _ ->
        expression.Hir.node
    | Hir.List items ->
        Hir.List (List.map (fixup_deserialize_expr registry) items)
    | Hir.MapLiteral entries ->
        Hir.MapLiteral
          (List.map
             (fun (k, v) ->
               ( fixup_deserialize_expr registry k,
                 fixup_deserialize_expr registry v ))
             entries)
    | Hir.SetLiteral items ->
        Hir.SetLiteral (List.map (fixup_deserialize_expr registry) items)
    | Hir.ArrayLiteral items ->
        Hir.ArrayLiteral (List.map (fixup_deserialize_expr registry) items)
    | Hir.Tuple items ->
        Hir.Tuple (List.map (fixup_deserialize_expr registry) items)
    | Hir.Call (callee, arguments) ->
        let callee = fixup_deserialize_expr registry callee in
        let arguments =
          List.map
            (fun (argument : Hir.argument) ->
              {
                argument with
                Hir.value = fixup_deserialize_expr registry argument.Hir.value;
              })
            arguments
        in
        let arguments =
          match callee.Hir.node with
          | Hir.Variable "deserialize" ->
              let element_type =
                match expression.Hir.type_ with
                | Some type_ -> (
                    match prune type_ with
                    | TOption element -> element
                    | _ -> fresh_var ())
                | None -> fresh_var ()
              in
              List.map
                (fun (argument : Hir.argument) ->
                  if argument.Hir.name = Some "__pia_schema" then
                    {
                      argument with
                      Hir.value = schema_hir registry element_type;
                    }
                  else argument)
                arguments
          | _ -> arguments
        in
        Hir.Call (callee, arguments)
    | Hir.CallIndirect (callee, arguments) ->
        Hir.CallIndirect
          ( fixup_deserialize_expr registry callee,
            List.map
              (fun (argument : Hir.argument) ->
                {
                  argument with
                  Hir.value = fixup_deserialize_expr registry argument.Hir.value;
                })
              arguments )
    | Hir.Closure closure ->
        Hir.Closure
          {
            closure with
            Hir.closure_params =
              List.map
                (fun (name, type_expr, default) ->
                  ( name,
                    type_expr,
                    Option.map (fixup_deserialize_expr registry) default ))
                closure.Hir.closure_params;
            Hir.closure_body =
              List.map
                (fixup_deserialize_stmt registry)
                closure.Hir.closure_body;
          }
    | Hir.Field (record, field_name) ->
        Hir.Field (fixup_deserialize_expr registry record, field_name)
    | Hir.Binary (operator, left, right) ->
        Hir.Binary
          ( operator,
            fixup_deserialize_expr registry left,
            fixup_deserialize_expr registry right )
    | Hir.Unary (operator, operand) ->
        Hir.Unary (operator, fixup_deserialize_expr registry operand)
    | Hir.Conditional (condition, then_value, else_value) ->
        Hir.Conditional
          ( fixup_deserialize_expr registry condition,
            fixup_deserialize_expr registry then_value,
            fixup_deserialize_expr registry else_value )
    | Hir.Match (scrutinee, cases) ->
        Hir.Match
          ( fixup_deserialize_expr registry scrutinee,
            List.map
              (fun (case : Hir.case) ->
                {
                  case with
                  Hir.guard =
                    Option.map (fixup_deserialize_expr registry) case.Hir.guard;
                  Hir.body =
                    List.map (fixup_deserialize_stmt registry) case.Hir.body;
                })
              cases )
    | Hir.Raise value -> Hir.Raise (fixup_deserialize_expr registry value)
    | Hir.Try (body, cases) ->
        Hir.Try
          ( List.map (fixup_deserialize_stmt registry) body,
            List.map
              (fun (case : Hir.case) ->
                {
                  case with
                  Hir.guard =
                    Option.map (fixup_deserialize_expr registry) case.Hir.guard;
                  Hir.body =
                    List.map (fixup_deserialize_stmt registry) case.Hir.body;
                })
              cases )
    | Hir.TryFinally (body, cases, finalizer) ->
        Hir.TryFinally
          ( List.map (fixup_deserialize_stmt registry) body,
            List.map
              (fun (case : Hir.case) ->
                {
                  case with
                  Hir.guard =
                    Option.map (fixup_deserialize_expr registry) case.Hir.guard;
                  Hir.body =
                    List.map (fixup_deserialize_stmt registry) case.Hir.body;
                })
              cases,
            List.map (fixup_deserialize_stmt registry) finalizer )
    | Hir.FString parts ->
        Hir.FString
          (List.map
             (function
               | Hir.FLiteral _ as part -> part
               | Hir.FExpression expression ->
                   Hir.FExpression (fixup_deserialize_expr registry expression))
             parts)
    | Hir.Index (collection, index) ->
        Hir.Index
          ( fixup_deserialize_expr registry collection,
            fixup_deserialize_expr registry index )
  in
  { expression with Hir.node }

and fixup_deserialize_stmt registry (statement : Hir.statement) =
  match statement with
  | Hir.Expr expression -> Hir.Expr (fixup_deserialize_expr registry expression)
  | Hir.Let let_decl ->
      Hir.Let
        {
          let_decl with
          Hir.let_value = fixup_deserialize_expr registry let_decl.Hir.let_value;
        }
  | Hir.Assign (name, value, span) ->
      Hir.Assign (name, fixup_deserialize_expr registry value, span)
  | Hir.FieldAssign (name, field_name, value, span) ->
      Hir.FieldAssign
        (name, field_name, fixup_deserialize_expr registry value, span)
  | Hir.NestedFieldAssign (name, path, value, span) ->
      Hir.NestedFieldAssign
        (name, path, fixup_deserialize_expr registry value, span)
  | Hir.IndexAssign (name, index, value, span) ->
      Hir.IndexAssign
        ( name,
          fixup_deserialize_expr registry index,
          fixup_deserialize_expr registry value,
          span )
  | Hir.Return (value, span) ->
      Hir.Return (Option.map (fixup_deserialize_expr registry) value, span)
  | Hir.If if_stmt ->
      Hir.If
        {
          if_stmt with
          Hir.condition = fixup_deserialize_expr registry if_stmt.Hir.condition;
          Hir.then_body =
            List.map (fixup_deserialize_stmt registry) if_stmt.Hir.then_body;
          Hir.elifs =
            List.map
              (fun (condition, body) ->
                ( fixup_deserialize_expr registry condition,
                  List.map (fixup_deserialize_stmt registry) body ))
              if_stmt.Hir.elifs;
          Hir.else_body =
            Option.map
              (List.map (fixup_deserialize_stmt registry))
              if_stmt.Hir.else_body;
        }
  | Hir.While (condition, body, span) ->
      Hir.While
        ( fixup_deserialize_expr registry condition,
          List.map (fixup_deserialize_stmt registry) body,
          span )
  | Hir.For (name, collection, body, span) ->
      Hir.For
        ( name,
          fixup_deserialize_expr registry collection,
          List.map (fixup_deserialize_stmt registry) body,
          span )
  | Hir.With (capabilities, body, span) ->
      Hir.With
        (capabilities, List.map (fixup_deserialize_stmt registry) body, span)
  | Hir.Borrow (name, mutable_, region, body, span) ->
      Hir.Borrow
        ( name,
          mutable_,
          region,
          List.map (fixup_deserialize_stmt registry) body,
          span )
  | Hir.SpawnScope (body, span) ->
      Hir.SpawnScope (List.map (fixup_deserialize_stmt registry) body, span)
  | Hir.Select (cases, span) ->
      Hir.Select
        ( List.map
            (fun (case : Hir.select_case) ->
              {
                case with
                Hir.select_expr =
                  Option.map
                    (fixup_deserialize_expr registry)
                    case.Hir.select_expr;
                Hir.select_body =
                  List.map
                    (fixup_deserialize_stmt registry)
                    case.Hir.select_body;
              })
            cases,
          span )
  | Hir.Errdefer body ->
      Hir.Errdefer (List.map (fixup_deserialize_stmt registry) body)
  | Hir.Break -> Hir.Break
  | Hir.Continue -> Hir.Continue

let fixup_deserialize_statements registry statements =
  match statements with
  | [] -> []
  | _ -> List.map (fixup_deserialize_stmt registry) statements

let rec typed_expression registry aliases current_module type_env vars
    (expected : ty) (expression : Ast.expression) : ty * Hir.expression =
  let hir type_ node = { Hir.type_ = Some type_; node } in
  let variable_type () =
    match expression with
    | Ast.Variable name ->
        variable_type_of_name vars registry aliases current_module name expected
    | _ -> None
  in
  let constructor_type () =
    match expression with
    | Ast.Constructor name | Ast.ConstructorValue name -> (
        match
          synthetic_constructor_type registry aliases current_module name
            expected
        with
        | Some _ as derived -> derived
        | None -> Some expected)
    | _ -> None
  in
  let type_ =
    match local_literal_type expression with
    | Some literal_type -> literal_type
    | None -> (
        match variable_type () with
        | Some derived_type -> derived_type
        | None -> (
            match constructor_type () with
            | Some derived_type -> derived_type
            | None -> (
                match expression with
                | Ast.List _ | Ast.MapLiteral _ | Ast.SetLiteral _
                | Ast.ArrayLiteral _ | Ast.Tuple _ | Ast.Binary _ | Ast.Unary _
                | Ast.Conditional _ | Ast.Index _ | Ast.Field _ | Ast.Call _
                | Ast.CallIndirect _ | Ast.Closure _ | Ast.Match _ | Ast.Raise _
                | Ast.Try _ | Ast.TryFinally _ ->
                    (* Derived from already-typed children (callee instantiation for
                       calls, annotations and body for closures, case body types for
                       match/try) in the arms below. *)
                    fresh_var ()
                | _ -> expected)))
  in
  let fill_child child_expected child =
    typed_expression registry aliases current_module type_env vars
      child_expected child
  in
  let combine_types primary secondary =
    match prune primary with
    | TVar _ -> (
        match prune secondary with TVar _ -> expected | _ -> secondary)
    | _ -> primary
  in
  match expression with
  | Ast.Literal value -> (type_, hir type_ (Hir.Literal value))
  | Ast.Variable name -> (type_, hir type_ (Hir.Variable name))
  | Ast.Constructor name -> (type_, hir type_ (Hir.Constructor name))
  | Ast.ConstructorValue name -> (type_, hir type_ (Hir.ConstructorValue name))
  | Ast.List items ->
      let element_expected =
        match prune expected with TList element -> element | _ -> fresh_var ()
      in
      let child_pairs = List.map (fill_child element_expected) items in
      let child_types = List.map fst child_pairs in
      let list_type =
        match prune expected with
        | TList element ->
            (* Element expected may be a fresh instantiation variable not
               yet linked to the filled children; resolve it against the
               first child's type so Hir carries the concrete element. *)
            TList
              (match child_types with
              | [] -> element
              | first :: _ -> resolve_expected element first)
        | _ ->
            TList
              (match child_types with
              | [] -> fresh_var ()
              | first :: _ -> first)
      in
      (list_type, hir list_type (Hir.List (List.map snd child_pairs)))
  | Ast.ArrayLiteral items ->
      let element_expected =
        match prune expected with
        | TNamed ("array", [ element ]) -> element
        | _ -> fresh_var ()
      in
      let child_pairs = List.map (fill_child element_expected) items in
      let child_types = List.map fst child_pairs in
      let array_type =
        match prune expected with
        | TNamed ("array", [ element ]) ->
            TNamed
              ( "array",
                [
                  (match child_types with
                  | [] -> element
                  | first :: _ -> resolve_expected element first);
                ] )
        | _ ->
            TNamed
              ( "array",
                [
                  (match child_types with
                  | [] -> fresh_var ()
                  | first :: _ -> first);
                ] )
      in
      (array_type, hir array_type (Hir.ArrayLiteral (List.map snd child_pairs)))
  | Ast.SetLiteral items ->
      let element_expected =
        match prune expected with
        | TNamed ("set", [ element ]) -> element
        | _ -> fresh_var ()
      in
      let child_pairs = List.map (fill_child element_expected) items in
      let child_types = List.map fst child_pairs in
      let set_type =
        match prune expected with
        | TNamed ("set", [ element ]) ->
            TNamed
              ( "set",
                [
                  (match child_types with
                  | [] -> element
                  | first :: _ -> resolve_expected element first);
                ] )
        | _ ->
            TNamed
              ( "set",
                [
                  (match child_types with
                  | [] -> fresh_var ()
                  | first :: _ -> first);
                ] )
      in
      (set_type, hir set_type (Hir.SetLiteral (List.map snd child_pairs)))
  | Ast.MapLiteral entries ->
      let key_expected, value_expected =
        match prune expected with
        | TNamed ("map", [ key; value ]) -> (key, value)
        | _ -> (fresh_var (), fresh_var ())
      in
      let child_pairs =
        List.map
          (fun (key, value) ->
            (fill_child key_expected key, fill_child value_expected value))
          entries
      in
      let resolve_component expected components =
        match prune expected with
        | TVar _ -> (
            match components with
            | [] -> expected
            | first :: _ -> resolve_expected expected first)
        | _ -> expected
      in
      let key_type =
        resolve_component key_expected
          (List.map (fun ((kt, _), _) -> kt) child_pairs)
      in
      let value_type =
        resolve_component value_expected
          (List.map (fun (_, (vt, _)) -> vt) child_pairs)
      in
      let map_type = TNamed ("map", [ key_type; value_type ]) in
      ( map_type,
        hir map_type
          (Hir.MapLiteral
             (List.map
                (fun ((_, checked_key), (_, checked_value)) ->
                  (checked_key, checked_value))
                child_pairs)) )
  | Ast.Tuple items ->
      let expected_items =
        match prune expected with TTuple elements -> elements | _ -> []
      in
      let child_pairs =
        List.mapi
          (fun index item ->
            let item_expected =
              Option.value ~default:(fresh_var ())
                (List.nth_opt expected_items index)
            in
            fill_child item_expected item)
          items
      in
      let child_types = List.map fst child_pairs in
      let tuple_type =
        match prune expected with
        | TTuple elements when List.length elements = List.length child_types ->
            TTuple (List.map2 resolve_expected elements child_types)
        | TTuple _ -> expected
        | _ -> TTuple child_types
      in
      (tuple_type, hir tuple_type (Hir.Tuple (List.map snd child_pairs)))
  | Ast.Call (callee, arguments) | Ast.CallIndirect (callee, arguments) ->
      let indirect =
        match expression with Ast.CallIndirect _ -> true | _ -> false
      in
      (* The callee type is instantiated structurally (locals, registered
         functions with fresh scheme variables, builtins, constructors).
         Arguments are typed first; their types are then safely unified
         with the instantiated parameter types (checked arguments arrive
         in parameter order), so a generic instantiation's return type is
         recovered structurally. Fresh components left in the return type
         are resolved against the expected type. *)
      let callee_type_opt =
        instantiated_callee_type vars registry aliases current_module type_env
          (fresh_var ()) callee
      in
      let param_types, instantiated_return =
        match Option.map prune callee_type_opt with
        | Some (TFun (params, return_type)) -> (params, Some return_type)
        | Some (TFunNamed (params, return_type)) ->
            ( List.map (fun (_, param_type, _) -> param_type) params,
              Some return_type )
        | _ -> ([], None)
      in
      let argument_pairs =
        List.mapi
          (fun index (argument : Ast.argument) ->
            let argument_expected =
              Option.value ~default:(fresh_var ())
                (List.nth_opt param_types index)
            in
            fill_child argument_expected argument.value)
          arguments
      in
      let argument_types = List.map fst argument_pairs in
      let rec unify_pairs = function
        | param :: params, argument :: arguments ->
            safe_unify param argument;
            unify_pairs (params, arguments)
        | _ -> ()
      in
      (match instantiated_return with
      | Some _ -> unify_pairs (param_types, argument_types)
      | None -> ());
      (* Type the callee before finalizing the result: closure callees
         (checker forwarding closures have no return annotation) only
         reveal their return type after their body is typed, and the
         typed callee type is returned by fill_child. *)
      let callee_expected =
        match callee_type_opt with
        | Some callee_type -> callee_type
        | None -> TFun (argument_types, expected)
      in
      let callee_filled_type, callee_hir = fill_child callee_expected callee in
      let result_type =
        match instantiated_return with
        | Some return_type -> (
            match (prune callee_filled_type, prune return_type) with
            | (TFun (_, filled_return) | TFunNamed (_, filled_return)), TVar _
              ->
                resolve_expected expected (prune filled_return)
            | _ -> resolve_expected expected (prune return_type))
        | None -> (
            match prune callee_filled_type with
            | TFun (_, return_type) | TFunNamed (_, return_type) ->
                resolve_expected expected (prune return_type)
            | _ -> expected)
      in
      let argument_hirs =
        List.map2
          (fun (argument : Ast.argument) (_, value) ->
            { Hir.name = argument.Ast.name; value })
          arguments argument_pairs
      in
      let argument_hirs =
        match (indirect, callee) with
        | false, Ast.Variable "deserialize" ->
            let element_type =
              match prune result_type with
              | TOption element -> element
              | _ -> fresh_var ()
            in
            argument_hirs
            @ [
                {
                  Hir.name = Some "__pia_schema";
                  value = schema_hir registry element_type;
                };
              ]
        | _ -> argument_hirs
      in
      let node =
        match indirect with
        | true -> Hir.CallIndirect (callee_hir, argument_hirs)
        | false -> Hir.Call (callee_hir, argument_hirs)
      in
      (result_type, hir result_type node)
  | Ast.Closure closure ->
      (* Closure types derive from the declared parameter annotations
         (resolved in the enclosing function's type-parameter environment,
         threaded as type_env) and, when no return annotation is present,
         from the typed body value type. *)
      let resolve type_expr =
        resolve_declared_type current_module aliases registry type_env type_expr
      in
      let param_types =
        List.map
          (fun (_, type_expr, _) -> resolve type_expr)
          closure.closure_params
      in
      let return_expected =
        match closure.closure_return with
        | Some type_expr -> resolve type_expr
        | None -> fresh_var ()
      in
      let default_hirs =
        List.mapi
          (fun index (_, _, default) ->
            match default with
            | None -> None
            | Some default ->
                let default_expected =
                  Option.value ~default:(fresh_var ())
                    (List.nth_opt param_types index)
                in
                Some
                  (snd
                     (typed_expression registry aliases current_module type_env
                        vars default_expected default)))
          closure.closure_params
      in
      let body_vars =
        List.map2
          (fun (name, _, _) param_type -> (name, (param_type, false, None)))
          closure.closure_params param_types
        @ vars
      in
      let body_value, body_hir =
        typed_statements registry aliases current_module type_env body_vars
          return_expected closure.closure_body
      in
      let body_produces_value =
        match List.rev closure.closure_body with
        | Ast.Expr _ :: _ -> true
        | _ -> false
      in
      let derived_return =
        if body_produces_value then resolve_expected return_expected body_value
        else return_expected
      in
      safe_unify return_expected derived_return;
      let closure_env =
        Check_registration.scheme_env closure.closure_type_params
          (Check_registration.scheme_vars closure.closure_type_params)
        @ type_env
      in
      let hir_constraints =
        List.map
          (fun (param, constraints) ->
            ( param,
              List.map
                (Check_registration.canonical_type_constraint registry
                   current_module aliases)
                constraints ))
          closure.closure_type_param_constraints
      in
      let hir_constraint_args =
        List.map
          (fun (param, cname, arg_exprs) ->
            ( param,
              Check_registration.canonical_type_constraint registry
                current_module aliases cname,
              List.map
                (resolve_declared_type current_module aliases registry
                   closure_env)
                arg_exprs ))
          closure.closure_type_param_constraint_args
      in
      let named_param_types =
        List.map2
          (fun (name, _, default) param_type -> (name, param_type, default))
          closure.closure_params param_types
      in
      let result_type =
        if closure.closure_type_params = [] then
          TFunNamed (named_param_types, prune derived_return)
        else
          TFunGeneric
            {
              generic_params = closure.closure_type_params;
              generic_constraints = hir_constraints;
              generic_constraint_args = hir_constraint_args;
              generic_named_params = named_param_types;
              generic_return = prune derived_return;
            }
      in
      let hir_params =
        List.map2
          (fun (name, type_expr, _) default_hir ->
            (name, type_expr, default_hir))
          closure.closure_params default_hirs
      in
      ( result_type,
        hir result_type
          (Hir.Closure
             {
               Hir.closure_type_params = closure.closure_type_params;
               Hir.closure_type_constraints = hir_constraints;
               Hir.closure_type_constraint_args = hir_constraint_args;
               Hir.closure_params = hir_params;
               Hir.closure_mutable_params = closure.closure_mutable_params;
               closure_return = closure.closure_return;
               closure_body = body_hir;
               closure_captures = closure.closure_captures;
             }) )
  | Ast.Field (record, field_name) ->
      let record_type, record_hir = fill_child (fresh_var ()) record in
      let result_type =
        match record_field_type registry record_type field_name with
        | Some field_type -> field_type
        | None -> expected
      in
      (result_type, hir result_type (Hir.Field (record_hir, field_name)))
  | Ast.Binary (operator, left, right) ->
      let operand_expected =
        match operator with Ast.And | Ast.Or -> TBool | _ -> fresh_var ()
      in
      let left_type, left_hir = fill_child operand_expected left in
      let right_type, right_hir = fill_child operand_expected right in
      (match operator with
      | Ast.Equal | Ast.NotEqual | Ast.Less | Ast.LessEqual | Ast.Greater
      | Ast.GreaterEqual ->
          (* Mirror the checker: comparison operands share a type.
             This also links fresh pattern variables (e.g. from a
             deserialize scrutinee) to the compared concrete type. *)
          safe_unify left_type right_type
      | _ -> ());
      let result_type =
        match operator with
        | Ast.And | Ast.Or | Ast.Equal | Ast.NotEqual | Ast.Less | Ast.LessEqual
        | Ast.Greater | Ast.GreaterEqual | Ast.In ->
            TBool
        | Ast.Modulo | Ast.BitAnd | Ast.BitOr | Ast.BitXor | Ast.Shl | Ast.Shr
          ->
            TInt
        | Ast.Add | Ast.Subtract | Ast.Multiply | Ast.Divide ->
            combine_types left_type right_type
      in
      (result_type, hir result_type (Hir.Binary (operator, left_hir, right_hir)))
  | Ast.Unary (operator, operand) ->
      let operand_expected =
        match operator with Ast.Not -> TBool | _ -> fresh_var ()
      in
      let operand_type, operand_hir = fill_child operand_expected operand in
      let result_type =
        match operator with
        | Ast.Not -> TBool
        | Ast.BitNot -> TInt
        | Ast.Negate -> combine_types operand_type expected
      in
      (result_type, hir result_type (Hir.Unary (operator, operand_hir)))
  | Ast.Conditional (condition, then_value, else_value) ->
      let _, condition_hir = fill_child TBool condition in
      let then_type, then_hir = fill_child expected then_value in
      let else_type, else_hir = fill_child expected else_value in
      let result_type = combine_types then_type else_type in
      ( result_type,
        hir result_type (Hir.Conditional (condition_hir, then_hir, else_hir)) )
  | Ast.Match (scrutinee, cases) ->
      let scrutinee_type, scrutinee_hir = fill_child (fresh_var ()) scrutinee in
      let result_var = fresh_var () in
      let case_pairs =
        List.map
          (typed_case registry aliases current_module type_env vars
             scrutinee_type result_var)
          cases
      in
      let case_types = List.map fst case_pairs in
      let result_type =
        List.fold_left
          (fun acc case_type -> resolve_expected acc case_type)
          expected case_types
      in
      safe_unify result_var result_type;
      ( result_type,
        hir result_type (Hir.Match (scrutinee_hir, List.map snd case_pairs)) )
  | Ast.Raise value ->
      let _, value_hir = fill_child (fresh_var ()) value in
      (expected, hir expected (Hir.Raise value_hir))
  | Ast.Try (body, cases) ->
      let result_var = fresh_var () in
      let body_value, body_hir =
        typed_statements registry aliases current_module type_env vars
          result_var body
      in
      let body_produces_value =
        match List.rev body with Ast.Expr _ :: _ -> true | _ -> false
      in
      let case_pairs =
        List.map
          (typed_case registry aliases current_module type_env vars
             (TNamed ("exn", []))
             result_var)
          cases
      in
      let case_types = List.map fst case_pairs in
      let seeds =
        if body_produces_value then body_value :: case_types else case_types
      in
      let result_type =
        List.fold_left
          (fun acc case_type -> resolve_expected acc case_type)
          expected seeds
      in
      safe_unify result_var result_type;
      ( result_type,
        hir result_type (Hir.Try (body_hir, List.map snd case_pairs)) )
  | Ast.TryFinally (body, cases, finalizer) ->
      let result_var = fresh_var () in
      let body_value, body_hir =
        typed_statements registry aliases current_module type_env vars
          result_var body
      in
      let body_produces_value =
        match List.rev body with Ast.Expr _ :: _ -> true | _ -> false
      in
      let case_pairs =
        List.map
          (typed_case registry aliases current_module type_env vars
             (TNamed ("exn", []))
             result_var)
          cases
      in
      let case_types = List.map fst case_pairs in
      let seeds =
        if body_produces_value then body_value :: case_types else case_types
      in
      let result_type =
        List.fold_left
          (fun acc case_type -> resolve_expected acc case_type)
          expected seeds
      in
      safe_unify result_var result_type;
      let _, finalizer_hir =
        typed_statements registry aliases current_module type_env vars
          (fresh_var ()) finalizer
      in
      ( result_type,
        hir result_type
          (Hir.TryFinally (body_hir, List.map snd case_pairs, finalizer_hir)) )
  | Ast.FString parts ->
      let part_hirs =
        List.map
          (fun part ->
            match part with
            | Ast.FLiteral value -> Hir.FLiteral value
            | Ast.FExpression expression ->
                Hir.FExpression (snd (fill_child (fresh_var ()) expression)))
          parts
      in
      (type_, hir type_ (Hir.FString part_hirs))
  | Ast.Propagate _ ->
      (* Eliminated by the checker before synthetic filling. *)
      failwith "internal: propagate reached synthetic filling"
  | Ast.Index (collection, index) ->
      let collection_type, collection_hir =
        fill_child (fresh_var ()) collection
      in
      let _, index_hir = fill_child TInt index in
      let collection_labels, collection_base =
        Check_types.labels_of_type collection_type
      in
      let result_type =
        match prune collection_base with
        | TList element ->
            Check_types.apply_join_labels collection_labels element
        | TStr -> Check_types.wrap_labels collection_labels TStr
        | TBytes -> Check_types.wrap_labels collection_labels TInt
        | _ -> expected
      in
      (result_type, hir result_type (Hir.Index (collection_hir, index_hir)))

and typed_case registry aliases current_module type_env vars scrutinee_type
    return_type (case : Ast.case) : ty * Hir.case =
  let pattern_vars =
    try
      fst
        (Patterns.check_pattern current_module aliases registry scrutinee_type
           case.pattern)
    with Check_error.Check_error _ | Check_error.Errors _ -> []
  in
  let case_vars = pattern_vars @ vars in
  let guard_hir =
    Option.map
      (fun guard ->
        snd
          (typed_expression registry aliases current_module type_env case_vars
             TBool guard))
      case.guard
  in
  let body_value, body_hir =
    typed_statements registry aliases current_module type_env case_vars
      return_type case.body
  in
  ( body_value,
    {
      Hir.pattern = case.pattern;
      guard = guard_hir;
      body = body_hir;
      span = case.span;
    } )

(* Typed statement lowering returns the statement's value type (only
   `Expr` statements produce one; blocks take the last statement's value,
   or unit), the typed Hir statement, and the variable environment for
   the rest of the block, mirroring check_block's threading of locals,
   loop variables and pattern variables. *)
and typed_statement registry aliases current_module type_env vars return_type
    (statement : Ast.statement) : ty * Hir.statement * _ =
  let fill_value_with vars expected value =
    typed_expression registry aliases current_module type_env vars expected
      value
  in
  match statement with
  | Ast.Expr expression ->
      let value_type, expr_hir =
        fill_value_with vars (fresh_var ()) expression
      in
      (value_type, Hir.Expr expr_hir, vars)
  | Ast.Let let_decl ->
      let annotation =
        Option.map
          (resolve_declared_type current_module aliases registry type_env)
          let_decl.let_type
      in
      let recursive_vars =
        if let_decl.let_recursive then
          ( let_decl.let_name,
            (Option.value ~default:(fresh_var ()) annotation, false, None) )
          :: vars
        else vars
      in
      let value_type, value_hir =
        fill_value_with recursive_vars
          (Option.value ~default:(fresh_var ()) annotation)
          let_decl.let_value
      in
      let bound_type =
        match annotation with
        | Some declared -> resolve_expected declared value_type
        | None -> value_type
      in
      ( TUnit,
        Hir.Let
          {
            Hir.let_name = let_decl.let_name;
            let_type = let_decl.let_type;
            let_value = value_hir;
            let_mutable = let_decl.let_mutable;
            let_recursive = let_decl.let_recursive;
            let_span = let_decl.let_span;
          },
        (let_decl.let_name, (bound_type, let_decl.let_mutable, None)) :: vars )
  | Ast.Assign (name, value, span) ->
      let _, value_hir = fill_value_with vars (fresh_var ()) value in
      (TUnit, Hir.Assign (name, value_hir, span), vars)
  | Ast.FieldAssign (name, field, value, span) ->
      let _, value_hir = fill_value_with vars (fresh_var ()) value in
      (TUnit, Hir.FieldAssign (name, field, value_hir, span), vars)
  | Ast.NestedFieldAssign (name, field_path, value, span) ->
      let _, value_hir = fill_value_with vars (fresh_var ()) value in
      (TUnit, Hir.NestedFieldAssign (name, field_path, value_hir, span), vars)
  | Ast.IndexAssign (name, index, value, span) ->
      let _, index_hir = fill_value_with vars TInt index in
      let _, value_hir = fill_value_with vars (fresh_var ()) value in
      (TUnit, Hir.IndexAssign (name, index_hir, value_hir, span), vars)
  | Ast.Return (value, span) ->
      ( TUnit,
        Hir.Return
          ( Option.map
              (fun value -> snd (fill_value_with vars return_type value))
              value,
            span ),
        vars )
  | Ast.If if_stmt ->
      let _, condition_hir = fill_value_with vars TBool if_stmt.condition in
      let _, then_hir =
        typed_statements registry aliases current_module type_env vars
          return_type if_stmt.then_body
      in
      let elif_pairs =
        List.map
          (fun (condition, body) ->
            let _, condition_hir = fill_value_with vars TBool condition in
            let _, body_hir =
              typed_statements registry aliases current_module type_env vars
                return_type body
            in
            (condition_hir, body_hir))
          if_stmt.elifs
      in
      let else_hir =
        Option.map
          (fun body ->
            snd
              (typed_statements registry aliases current_module type_env vars
                 return_type body))
          if_stmt.else_body
      in
      ( TUnit,
        Hir.If
          {
            Hir.condition = condition_hir;
            then_body = then_hir;
            elifs = elif_pairs;
            else_body = else_hir;
            if_span = if_stmt.if_span;
          },
        vars )
  | Ast.While (condition, body, span) ->
      let _, condition_hir = fill_value_with vars TBool condition in
      let _, body_hir =
        typed_statements registry aliases current_module type_env vars
          return_type body
      in
      (TUnit, Hir.While (condition_hir, body_hir, span), vars)
  | Ast.For (name, collection, body, span) ->
      let collection_type, collection_hir =
        fill_value_with vars (fresh_var ()) collection
      in
      let element_type =
        match prune collection_type with
        | TList element -> element
        | TStr -> TStr
        | TBytes -> TInt
        | _ -> fresh_var ()
      in
      let _, body_hir =
        typed_statements registry aliases current_module type_env
          ((name, (element_type, false, None)) :: vars)
          return_type body
      in
      (TUnit, Hir.For (name, collection_hir, body_hir, span), vars)
  | Ast.With (capabilities, body, span) ->
      let _, body_hir =
        typed_statements registry aliases current_module type_env vars
          return_type body
      in
      (TUnit, Hir.With (capabilities, body_hir, span), vars)
  | Ast.Borrow (name, mutable_, region, body, span) ->
      let _, body_hir =
        typed_statements registry aliases current_module type_env vars
          return_type body
      in
      (TUnit, Hir.Borrow (name, mutable_, region, body_hir, span), vars)
  | Ast.SpawnScope (body, span) ->
      let _, body_hir =
        typed_statements registry aliases current_module type_env vars
          return_type body
      in
      (TUnit, Hir.SpawnScope (body_hir, span), vars)
  | Ast.Select (cases, span) ->
      let checked_cases =
        List.map
          (fun (case : Ast.select_case) ->
            let case_vars, checked_expr =
              match
                ( case.Ast.select_kind,
                  case.Ast.select_name,
                  case.Ast.select_expr )
              with
              | Ast.DefaultCase, _, _ -> (vars, None)
              | Ast.RecvCase, Some binding, Some expr ->
                  let expr_type, hir_expr =
                    fill_value_with vars (fresh_var ()) expr
                  in
                  let element_type =
                    match prune expr_type with
                    | TNamed ("channel", [ element ]) -> element
                    | _ -> fresh_var ()
                  in
                  ((binding, (element_type, false, None)) :: vars, Some hir_expr)
              | Ast.ReadableCase, Some binding, Some expr ->
                  let _expr_type, hir_expr =
                    fill_value_with vars (fresh_var ()) expr
                  in
                  let socket_type = TNamed ("std_net_socket::Socket", []) in
                  ((binding, (socket_type, false, None)) :: vars, Some hir_expr)
              | Ast.AwaitCase, Some binding, Some expr ->
                  let expr_type, hir_expr =
                    fill_value_with vars (fresh_var ()) expr
                  in
                  let element_type =
                    match prune expr_type with
                    | TNamed ("future", [ element ]) -> element
                    | _ -> fresh_var ()
                  in
                  ((binding, (element_type, false, None)) :: vars, Some hir_expr)
              | _, _, _ -> (vars, None)
            in
            let _, body_hir =
              typed_statements registry aliases current_module type_env
                case_vars return_type case.Ast.select_body
            in
            {
              Hir.select_kind = case.Ast.select_kind;
              Hir.select_name = case.Ast.select_name;
              Hir.select_expr = checked_expr;
              Hir.select_body = body_hir;
              Hir.select_span = case.Ast.select_span;
            })
          cases
      in
      (TUnit, Hir.Select (checked_cases, span), vars)
  | Ast.Errdefer body ->
      let _, body_hir =
        typed_statements registry aliases current_module type_env vars
          return_type body
      in
      (TUnit, Hir.Errdefer body_hir, vars)
  | Ast.Break -> (TUnit, Hir.Break, vars)
  | Ast.Continue -> (TUnit, Hir.Continue, vars)

and typed_statements registry aliases current_module type_env vars return_type
    statements : ty * Hir.statement list =
  let rec fill_from vars = function
    | [] -> (TUnit, [])
    | [ Ast.Expr expression ] ->
        (* The block's value comes from its last expression statement, so
           that statement is typed with the block's expected value type
           (the enclosing return/result variable), mirroring how the
           checker unifies the last statement type with the block type. *)
        let value_type, expr_hir =
          typed_expression registry aliases current_module type_env vars
            return_type expression
        in
        (value_type, [ Hir.Expr expr_hir ])
    | [ statement ] ->
        let _, statement_hir, _ =
          typed_statement registry aliases current_module type_env vars
            return_type statement
        in
        (TUnit, [ statement_hir ])
    | statement :: rest ->
        let _, statement_hir, vars_for_rest =
          typed_statement registry aliases current_module type_env vars
            return_type statement
        in
        let value_type, rest_hir = fill_from vars_for_rest rest in
        (value_type, statement_hir :: rest_hir)
  in
  let value_type, hir_statements = fill_from vars statements in
  (value_type, fixup_deserialize_statements registry hir_statements)
