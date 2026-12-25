(* Call checking (direct, indirect, trait-method, builtin and
   argument checking) as a service functor over the inference context,
   following Check_patterns.Make / Check_operators.Make: the recursive
   expression checker, checked-kind dispatch and constructor checking
   are injected through the S module type and installed via reference
   cells in the host module, breaking the old mutually recursive
   cluster inside check.ml without duplicating context plumbing. *)

module type S = sig
  val check_expression :
    Check_context.t ->
    Check_context.vars ->
    Ast.expression ->
    Check_types.ty * Ast.expression

  val checked_kind_dispatch :
    Check_context.t ->
    Check_types.ty ->
    string ->
    string ->
    Ast.expression list ->
    Check_types.ty ->
    (Check_types.ty * Ast.expression) option

  val check_constructor :
    Check_context.t ->
    Check_context.vars ->
    Check_patterns.constructor_info ->
    Ast.argument list ->
    Check_types.ty * Ast.expression
end

module Make (S : S) = struct
  open Check_registry
  open Check_resolve
  open Check_traits
  open Check_types

  let rec check_call (ctx : Check_context.t) vars (callee : Ast.expression)
      (arguments : Ast.argument list) =
    match module_call_target ctx vars callee arguments with
    | Some (name, remaining_arguments) ->
        check_call ctx vars (Ast.Variable name) remaining_arguments
    | None -> check_call_regular ctx vars callee arguments

  and module_call_target (ctx : Check_context.t) vars (callee : Ast.expression)
      (arguments : Ast.argument list) =
    match (callee, arguments) with
    | Ast.Variable member, { name = None; value = receiver } :: remaining -> (
        let rec receiver_path expression accumulated =
          match expression with
          | Ast.Variable name -> Some (name :: accumulated)
          | Ast.Field (record, field) ->
              receiver_path record (field :: accumulated)
          | _ -> None
        in
        match receiver_path receiver [] with
        | None -> None
        | Some [] -> None
        | Some (root :: _ as components) -> (
            if List.mem_assoc root vars then None
            else
              let component_name = String.concat "::" components in
              if Hashtbl.mem ctx.registry.modules component_name then
                Some (component_name ^ "::" ^ member, remaining)
              else
                match
                  find_module_key ctx.module_name ctx.registry component_name
                with
                | Some module_name ->
                    Some (module_name ^ "::" ^ member, remaining)
                | None -> None))
    | _ -> None

  and check_call_regular (ctx : Check_context.t) vars callee arguments =
    match callee with
    | Ast.Constructor name -> (
        check_no_dynamic_eval name;
        if name = "Some" then check_some ctx vars arguments
        else if name = "Ok" then check_ok ctx vars arguments
        else if name = "Err" then check_err ctx vars arguments
        else if name = "None" then (
          check_arity name 0 arguments;
          S.check_expression ctx vars (Ast.Variable name))
        else
          match
            find_constructor ctx.module_name ctx.aliases ctx.registry name
          with
          | Some ctor -> S.check_constructor ctx vars ctor arguments
          | None -> check_function_call ctx vars callee name arguments)
    | Ast.Variable name -> (
        check_no_dynamic_eval name;
        match List.assoc_opt name vars with
        | Some (callee_type, _, source_function) -> (
            let original_arity =
              match source_function with
              | Some original_name -> (
                  match
                    find_function ctx.module_name ctx.aliases ctx.registry
                      original_name
                  with
                  | Some original_func -> List.length original_func.func_params
                  | None -> -1)
              | None -> -1
            in
            let full_plain_call =
              (not
                 (List.exists
                    (fun (argument : Ast.argument) ->
                      Option.is_some argument.name)
                    arguments))
              && source_function <> None && original_arity >= 0
              && List.length arguments = original_arity
            in
            match source_function with
            | Some original_name when full_plain_call -> (
                match
                  find_function ctx.module_name ctx.aliases ctx.registry
                    original_name
                with
                | Some original_func ->
                    check_indirect_call_alias ctx vars callee arguments
                      original_func
                | None ->
                    check_indirect_call ctx vars callee arguments callee_type)
            | _ -> check_indirect_call ctx vars callee arguments callee_type)
        | None -> (
            if name = "Some" then check_some ctx vars arguments
            else if name = "Ok" then check_ok ctx vars arguments
            else if name = "Err" then check_err ctx vars arguments
            else if name = "None" then (
              check_arity name 0 arguments;
              S.check_expression ctx vars (Ast.Variable name))
            else if name = "__print" then
              check_builtin_call ctx vars callee name arguments
            else if name = "__secure_log" then
              check_builtin_call ctx vars callee name arguments
            else if name = "__eprint" then
              check_builtin_call ctx vars callee name arguments
            else if name = "__read_file" || name = "__read_file_chunks" then
              check_builtin_call ctx vars callee name arguments
            else if name = "__read_file_safe" then
              check_builtin_call ctx vars callee name arguments
            else if name = "__write_file" then
              check_builtin_call ctx vars callee name arguments
            else if name = "__write_file_safe" then
              check_builtin_call ctx vars callee name arguments
            else if name = "__file_exists" then
              check_builtin_call ctx vars callee name arguments
            else if name = "__is_dir" then
              check_builtin_call ctx vars callee name arguments
            else if name = "__list_dir" then
              check_builtin_call ctx vars callee name arguments
            else if name = "__make_dir" then
              check_builtin_call ctx vars callee name arguments
            else if name = "__remove_path" then
              check_builtin_call ctx vars callee name arguments
            else if name = "__rename_path" then
              check_builtin_call ctx vars callee name arguments
            else if name = "__append_file" then
              check_builtin_call ctx vars callee name arguments
            else if name = "__read_file_bytes" then
              check_builtin_call ctx vars callee name arguments
            else if name = "__file_stat" then
              check_builtin_call ctx vars callee name arguments
            else if name = "__get_env" then
              check_builtin_call ctx vars callee name arguments
            else if name = "__now" then
              check_builtin_call ctx vars callee name arguments
            else if name = "__now_monotonic_ms" then
              check_builtin_call ctx vars callee name arguments
            else if name = "__sleep_ms" then
              check_builtin_call ctx vars callee name arguments
            else if name = "__random_int" then
              check_builtin_call ctx vars callee name arguments
            else if name = "__tcp_connect" then
              check_builtin_call ctx vars callee name arguments
            else if name = "__tcp_connect_public" then
              check_builtin_call ctx vars callee name arguments
            else if name = "__tcp_listen" then
              check_builtin_call ctx vars callee name arguments
            else if name = "__tcp_accept" then
              check_builtin_call ctx vars callee name arguments
            else if name = "__tcp_send" then
              check_builtin_call ctx vars callee name arguments
            else if name = "__tcp_recv" then
              check_builtin_call ctx vars callee name arguments
            else if name = "__tcp_close" then
              check_builtin_call ctx vars callee name arguments
            else if name = "__tcp_local_port" then
              check_builtin_call ctx vars callee name arguments
            else if name = "__udp_bind" then
              check_builtin_call ctx vars callee name arguments
            else if name = "__udp_send_to" then
              check_builtin_call ctx vars callee name arguments
            else if name = "__udp_recv_from" then
              check_builtin_call ctx vars callee name arguments
            else if name = "__udp_close" then
              check_builtin_call ctx vars callee name arguments
            else if name = "__set_sock_timeout" then
              check_builtin_call ctx vars callee name arguments
            else if name = "__poll_readable" then
              check_builtin_call ctx vars callee name arguments
            else if name = "__tls_connect_verified"
            then check_builtin_call ctx vars callee name arguments
            else if name = "__tls_send" then
              check_builtin_call ctx vars callee name arguments
            else if name = "__tls_recv" then
              check_builtin_call ctx vars callee name arguments
            else if name = "__tls_close" then
              check_builtin_call ctx vars callee name arguments
            else if name = "__tls_listener_close" then
              check_builtin_call ctx vars callee name arguments
            else if name = "__tls_listen" then
              check_builtin_call ctx vars callee name arguments
            else if name = "__tls_accept" then
              check_builtin_call ctx vars callee name arguments
            else if name = "__sha256" then
              check_builtin_call ctx vars callee name arguments
            else if name = "__hmac_sha256" then
              check_builtin_call ctx vars callee name arguments
            else if name = "__pbkdf2_sha256" then
              check_builtin_call ctx vars callee name arguments
            else if name = "__random_bytes" then
              check_builtin_call ctx vars callee name arguments
            else if name = "__secret_wrap" then
              check_builtin_call ctx vars callee name arguments
            else if name = "__untrusted_wrap" then
              check_builtin_call ctx vars callee name arguments
            else if name = "__tenant_wrap" || name = "__scoped_wrap" then
              check_builtin_call ctx vars callee name arguments
            else if name = "__trusted_wrap" then
              check_builtin_call ctx vars callee name arguments
            else if name = "__html_escape" then
              check_builtin_call ctx vars callee name arguments
            else if
              name = "__tenant_id" || name = "__tenant_id_text"
              || name = "__has_grant" || name = "__secure_eq"
            then check_builtin_call ctx vars callee name arguments
            else if name = "__sql_template" then
              check_builtin_call ctx vars callee name arguments
            else if
              name = "__shell_command"
              || name = "__shell_command_with_cwd"
              || name = "__shell_command_with_env"
            then check_builtin_call ctx vars callee name arguments
            else if name = "__exec_argv" || name = "__exec_argv_capture" then
              check_builtin_call ctx vars callee name arguments
            else if name = "__trust_url" then
              check_builtin_call ctx vars callee name arguments
            else if name = "__url_trusted_text" then
              check_builtin_call ctx vars callee name arguments
            else if name = "__file_path_safe" then
              check_builtin_call ctx vars callee name arguments
            else if name = "__file_path_text" then
              check_builtin_call ctx vars callee name arguments
            else if name = "__chacha20_poly1305_encrypt" then
              check_builtin_call ctx vars callee name arguments
            else if name = "__chacha20_poly1305_decrypt" then
              check_builtin_call ctx vars callee name arguments
            else if name = "__read_line" then
              check_builtin_call ctx vars callee name arguments
            else if name = "__read_all" then
              check_builtin_call ctx vars callee name arguments
            else if name = "__try_parse_int" then
              check_builtin_call ctx vars callee name arguments
            else if name = "__try_parse_float" then
              check_builtin_call ctx vars callee name arguments
            else if name = "__builder_new" then
              check_builtin_call ctx vars callee name arguments
            else if name = "__builder_push" then
              check_builtin_call ctx vars callee name arguments
            else if name = "__builder_build" then
              check_builtin_call ctx vars callee name arguments
            else if name = "__builder_len" then
              check_builtin_call ctx vars callee name arguments
            else if name = "__wipe_buffer" then
              check_builtin_call ctx vars callee name arguments
            else if name = "__ed25519_public" then
              check_builtin_call ctx vars callee name arguments
            else if name = "__ed25519_sign" then
              check_builtin_call ctx vars callee name arguments
            else if name = "__ed25519_verify" then
              check_builtin_call ctx vars callee name arguments
            else if name = "__x25519_public" then
              check_builtin_call ctx vars callee name arguments
            else if name = "__x25519_shared" then
              check_builtin_call ctx vars callee name arguments
            else if name = "__argon2id" then
              check_builtin_call ctx vars callee name arguments
            else if name = "__sql_exec" || name = "__sql_exec_typed" then
              check_builtin_call ctx vars callee name arguments
            else if name = "__sql_query" || name = "__sql_query_typed" then
              check_builtin_call ctx vars callee name arguments
            else if name = "__sha256_new" then
              check_builtin_call ctx vars callee name arguments
            else if name = "__sha256_update" then
              check_builtin_call ctx vars callee name arguments
            else if name = "__sha256_final" then
              check_builtin_call ctx vars callee name arguments
            else if name = "__aead_enc_new" then
              check_builtin_call ctx vars callee name arguments
            else if name = "__aead_dec_new" then
              check_builtin_call ctx vars callee name arguments
            else if name = "__aead_stream_update" then
              check_builtin_call ctx vars callee name arguments
            else if name = "__aead_enc_final" then
              check_builtin_call ctx vars callee name arguments
            else if name = "__aead_dec_final" then
              check_builtin_call ctx vars callee name arguments
            else if name = "len" then
              check_builtin_call ctx vars callee name arguments
            else if
              name = "array_push" || name = "array_reserve" || name = "to_array"
              || name = "array_to_list"
            then check_builtin_call ctx vars callee name arguments
            else if name = "to_char" then
              check_builtin_call ctx vars callee name arguments
            else if name = "char_code" then
              check_builtin_call ctx vars callee name arguments
            else if name = "char_at" then
              check_builtin_call ctx vars callee name arguments
            else if name = "chars" then
              check_builtin_call ctx vars callee name arguments
            else if name = "char_lower" then
              check_builtin_call ctx vars callee name arguments
            else if name = "char_upper" then
              check_builtin_call ctx vars callee name arguments
            else if name = "clone" then
              check_builtin_call ctx vars callee name arguments
            else if name = "to_str" then
              check_builtin_call ctx vars callee name arguments
            else if name = "to_int" then
              check_builtin_call ctx vars callee name arguments
            else if name = "to_float" then
              check_builtin_call ctx vars callee name arguments
            else if name = "panic" then
              check_builtin_call ctx vars callee name arguments
            else if name = "assert" then
              check_builtin_call ctx vars callee name arguments
            else if name = "declassify" then
              check_builtin_call ctx vars callee name arguments
            else
              match
                find_constructor ctx.module_name ctx.aliases ctx.registry name
              with
              | Some ctor -> S.check_constructor ctx vars ctor arguments
              | None -> check_function_call ctx vars callee name arguments))
    | _ ->
        let callee_type, checked_callee = S.check_expression ctx vars callee in
        check_indirect_call ctx vars checked_callee arguments callee_type

  and check_indirect_call_alias (ctx : Check_context.t) vars callee_expression
      arguments original_func =
    check_call_exposure ctx.module_name original_func.func_short_name
      original_func;
    (match original_func.func_extern with
    | Some _ when ctx.unsafe_depth = 0 ->
        fail ~code:"E_UNSAFE"
          ~message:
            ("extern function `" ^ original_func.func_short_name
           ^ "` can only be called inside `with unsafe: Unsafe:`")
          ()
    | _ -> ());
    let func, replacements =
      instantiate_function_with_replacements original_func
    in
    let type_args =
      match
        List.map2
          (fun _ _ -> ())
          original_func.func_type_params
          (func_type_scheme_vars original_func)
      with
      | exception Invalid_argument _ -> []
      | _ ->
          List.map2
            (fun name var ->
              let replacement =
                match List.assoc_opt var.id replacements with
                | Some type_ -> type_
                | None -> TVar var
              in
              (name, replacement))
            original_func.func_type_params
            (func_type_scheme_vars original_func)
    in
    let checked_arguments = check_arguments ctx vars func arguments in
    check_type_constraints ctx.registry ctx.function_info original_func
      type_args;
    let dictionary_arguments =
      trait_dictionary_arguments ctx.function_info ctx.registry original_func
        type_args
    in
    ( func.func_return,
      Ast.CallIndirect
        (callee_expression, checked_arguments @ dictionary_arguments) )

  and check_indirect_call (ctx : Check_context.t) vars callee_expression
      arguments callee_type =
    let named =
      List.exists
        (fun (argument : Ast.argument) -> Option.is_some argument.name)
        arguments
    in
    match prune callee_type with
    | TFunGeneric generic ->
        instantiate_generic_closure_call ctx vars callee_expression arguments
          generic
    | TFunNamed (params, return) ->
        let supplied_count = List.length arguments in
        let param_count = List.length params in
        let no_defaults =
          List.for_all (fun (_, _, default) -> default = None) params
        in
        if (not named) && no_defaults && supplied_count < param_count then
          let param_types = List.map (fun (_, type_, _) -> type_) params in
          check_indirect_call_plain ctx vars callee_expression arguments
            (TFun (param_types, return))
        else
          check_named_indirect_call ctx vars callee_expression arguments params
            return
    | _ ->
        check_indirect_call_plain ctx vars callee_expression arguments
          callee_type

  and check_named_indirect_call (ctx : Check_context.t) vars callee_expression
      arguments params return_type =
    let rec reject_duplicates seen remaining =
      match remaining with
      | [] -> ()
      | (argument : Ast.argument) :: rest -> (
          match argument.name with
          | None -> reject_duplicates seen rest
          | Some name ->
              if List.mem name seen then
                fail ~code:"E_TYPE_ARITY"
                  ~message:("duplicate argument `" ^ name ^ "`")
                  ();
              reject_duplicates (name :: seen) rest)
    in
    let known_fields = List.map (fun (name, _, _) -> name) params in
    reject_duplicates [] arguments;
    List.iter
      (fun (argument : Ast.argument) ->
        match argument.name with
        | None -> ()
        | Some name ->
            if not (List.mem name known_fields) then
              fail ~code:"E_TYPE_ARITY"
                ~message:("unknown argument `" ^ name ^ "`")
                ())
      arguments;
    let named_names =
      List.filter_map (fun (argument : Ast.argument) -> argument.name) arguments
    in
    let rec match_source remaining matched =
      match remaining with
      | [] -> matched
      | (index, (argument : Ast.argument)) :: rest -> (
          let matched_names = List.map (fun (name, _, _) -> name) matched in
          match argument.name with
          | Some name -> match_source rest ((name, index, argument) :: matched)
          | None -> (
              match
                List.find_opt
                  (fun (field_name, _, _) ->
                    (not (List.mem field_name matched_names))
                    && not (List.mem field_name named_names))
                  params
              with
              | Some (field_name, _, _) ->
                  match_source rest ((field_name, index, argument) :: matched)
              | None ->
                  fail ~code:"E_TYPE_ARITY" ~message:"too many arguments" ()))
    in
    let tagged_arguments =
      List.mapi (fun index argument -> (index, argument)) arguments
    in
    let matched = match_source tagged_arguments [] in
    let matched_names = List.map (fun (name, _, _) -> name) matched in
    let rest_fields =
      List.filter (fun (name, _, _) -> not (List.mem name matched_names)) params
    in
    let field_type field_name =
      match List.find_opt (fun (name, _, _) -> name = field_name) params with
      | Some (_, type_, _) -> type_
      | None -> TError
    in
    let checked_supplied =
      List.sort (fun (_, left, _) (_, right, _) -> compare left right) matched
      |> List.map (fun (field_name, _, (argument : Ast.argument)) ->
             let actual_type, checked_value =
               S.check_expression ctx vars argument.value
             in
             unify (field_type field_name) actual_type;
             (field_name, checked_value))
    in
    let all_rest_have_defaults =
      List.for_all (fun (_, _, default) -> default <> None) rest_fields
    in
    let output_mode =
      if rest_fields = [] then `Full
      else if all_rest_have_defaults then `FullWithDefaults
      else `Partial
    in
    let saved_names =
      List.mapi
        (fun index _ -> "__partial_saved_" ^ string_of_int index)
        checked_supplied
    in
    let saved_supplied =
      List.map2
        (fun saved_name (field_name, checked_value) ->
          (saved_name, field_name, checked_value))
        saved_names checked_supplied
    in
    let saved_by_field =
      List.map
        (fun (saved_name, field_name, _) -> (field_name, saved_name))
        saved_supplied
    in
    let checked_omitted =
      if output_mode = `FullWithDefaults then
        rest_fields
        |> List.filter_map (fun (field_name, type_, default) ->
               match default with
               | None -> None
               | Some expression ->
                   let actual_type, checked_value =
                     S.check_expression ctx [] expression
                   in
                   unify type_ actual_type;
                   Some (field_name, checked_value))
      else []
    in
    let saved_omitted =
      List.mapi
        (fun index (field_name, checked_value) ->
          let saved_name = "__partial_default_" ^ string_of_int index in
          (saved_name, field_name, checked_value))
        checked_omitted
    in
    let saved = saved_supplied @ saved_omitted in
    let saved_by_field =
      saved_by_field
      @ List.map
          (fun (saved_name, field_name, _) -> (field_name, saved_name))
          saved_omitted
    in
    let saved_lets =
      List.map
        (fun (saved_name, _, checked_value) ->
          Ast.Let
            {
              let_name = saved_name;
              let_type = None;
              let_value = checked_value;
              let_mutable = false;
              let_recursive = false;
              let_span = None;
            })
        saved
    in
    let emit_with_saved output_expression =
      let captures = List.map fst vars in
      let no_arg_closure =
        {
          Ast.closure_type_params = [];
          Ast.closure_type_param_constraints = [];
          Ast.closure_type_param_constraint_args = [];
          Ast.closure_params = [];
          Ast.closure_mutable_params = [];
          closure_return = None;
          closure_body = saved_lets @ [ Ast.Expr output_expression ];
          closure_captures = captures;
        }
      in
      Ast.CallIndirect (Ast.Closure no_arg_closure, [])
    in
    match output_mode with
    | `Full | `FullWithDefaults ->
        let call_args =
          List.map
            (fun (field_name, _, _) ->
              let value_name =
                match List.assoc_opt field_name saved_by_field with
                | Some name -> name
                | None -> field_name
              in
              { Ast.name = None; value = Ast.Variable value_name })
            params
        in
        let call = Ast.CallIndirect (callee_expression, call_args) in
        (return_type, emit_with_saved call)
    | `Partial ->
        let rest_names =
          List.mapi
            (fun index _ -> "__partial_rest_" ^ string_of_int index)
            rest_fields
        in
        let rest_alist =
          List.map
            (fun ((field_name, _, _), name) -> (field_name, name))
            (List.combine rest_fields rest_names)
        in
        let call_args =
          List.map
            (fun (field_name, _, _) ->
              let value_name =
                match List.assoc_opt field_name saved_by_field with
                | Some name -> name
                | None -> (
                    match List.assoc_opt field_name rest_alist with
                    | Some name -> name
                    | None -> field_name)
              in
              { Ast.name = None; value = Ast.Variable value_name })
            params
        in
        let call = Ast.CallIndirect (callee_expression, call_args) in
        let returned_closure =
          {
            Ast.closure_type_params = [];
            Ast.closure_type_param_constraints = [];
            Ast.closure_type_param_constraint_args = [];
            Ast.closure_params =
              List.map (fun name -> (name, Ast.Unit, None)) rest_names;
            Ast.closure_mutable_params = [];
            closure_return = None;
            closure_body = [ Ast.Expr call ];
            closure_captures =
              List.map (fun (saved_name, _, _) -> saved_name) saved
              @ List.map fst vars;
          }
        in
        let output_expression = Ast.Closure returned_closure in
        let rendered = emit_with_saved output_expression in
        (TFunNamed (rest_fields, return_type), rendered)

  (* Instantiate a generic closure call: fresh variables replace the
     closure's type parameters, the call delegates to the named/plain
     indirect paths, then constraints are checked against the inferred
     types and dictionary arguments are appended for the closure
     function's dictionary parameters. Partial application of a
     constrained generic closure is rejected (remaining-params closure
     would need captured dictionaries). *)
  and instantiate_generic_closure_call ctx vars callee_expression arguments
      generic =
    let replacements =
      List.map (fun param -> (param, fresh_var ())) generic.generic_params
    in
    let freshened_named =
      List.map
        (fun (name, type_, default) ->
          (name, substitute_type replacements type_, default))
        generic.generic_named_params
    in
    let freshened_return =
      substitute_type replacements generic.generic_return
    in
    (if generic.generic_constraints <> [] then
       let supplied = List.length arguments in
       let remaining =
         List.filteri (fun index _ -> index >= supplied) freshened_named
       in
       if
         List.length remaining > 0
         && List.exists (fun (_, _, default) -> default = None) remaining
       then
         fail ~code:"E_TYPE_ARITY"
           ~message:
             "partial application of constrained generic closures is not \
              supported"
           ()
       else ());
    let result_type, checked_call =
      check_indirect_call ctx vars callee_expression arguments
        (TFunNamed (freshened_named, freshened_return))
    in
    List.iter
      (fun (param, constraint_name, arg_tys) ->
        let inferred_ty =
          match List.assoc_opt param replacements with
          | Some ty -> ty
          | None -> TError
        in
        check_type_satisfies_with_args ctx.registry ctx.function_info param
          constraint_name
          (List.map (substitute_type replacements) arg_tys)
          inferred_ty)
      generic.generic_constraint_args;
    let pseudo_func =
      {
        ctx.function_info with
        func_type_params = generic.generic_params;
        func_type_constraints = generic.generic_constraints;
        func_type_constraint_args =
          List.map
            (fun (param, cname, tys) ->
              (param, cname, List.map (substitute_type replacements) tys))
            generic.generic_constraint_args;
      }
    in
    let dictionary_arguments =
      trait_dictionary_arguments ctx.function_info ctx.registry pseudo_func
        replacements
    in
    (* Dictionary arguments belong to the innermost call to the callee;
       the named-argument path wraps that call in a no-arg closure over
       saved lets, so append through the wrapper's trailing call. *)
    let rec append_dicts = function
      | Ast.CallIndirect
          ( (Ast.Closure
               { Ast.closure_params = []; Ast.closure_type_params = []; _ } as
             callee),
            values ) ->
          Ast.CallIndirect (append_dicts callee, values)
      | Ast.CallIndirect (callee, values) ->
          Ast.CallIndirect (callee, values @ dictionary_arguments)
      | Ast.Call (callee, args) -> Ast.Call (callee, args @ dictionary_arguments)
      | Ast.Closure closure ->
          let rec append_last = function
            | [] -> []
            | [ Ast.Expr expression ] -> [ Ast.Expr (append_dicts expression) ]
            | statement :: rest -> statement :: append_last rest
          in
          Ast.Closure
            { closure with Ast.closure_body = append_last closure.closure_body }
      | other -> other
    in
    (result_type, append_dicts checked_call)

  and check_indirect_call_plain (ctx : Check_context.t) vars callee_expression
      arguments callee_type =
    match prune callee_type with
    | TFunGeneric generic ->
        instantiate_generic_closure_call ctx vars callee_expression arguments
          generic
    | _ ->
        check_indirect_call_plain_inner ctx vars callee_expression arguments
          callee_type

  and check_indirect_call_plain_inner (ctx : Check_context.t) vars
      callee_expression arguments callee_type =
    let checked_arguments = check_plain_args ctx vars arguments in
    let normalized_callee_type =
      match prune callee_type with
      | TFunNamed (params, return) ->
          TFun (List.map (fun (_, type_, _) -> type_) params, return)
      | other -> other
    in
    match normalized_callee_type with
    | TFun (params, return) ->
        let supplied_count = List.length checked_arguments in
        let param_count = List.length params in
        if supplied_count > param_count then
          check_arity_count "function" param_count supplied_count;
        let rec take count items =
          if count = 0 then []
          else
            match items with
            | [] -> []
            | item :: rest -> item :: take (count - 1) rest
        in
        let rec drop count items =
          if count = 0 then items
          else match items with [] -> [] | _ :: rest -> drop (count - 1) rest
        in
        let checked_values = List.map snd checked_arguments in
        let checked_argument_types = List.map fst checked_arguments in
        let supplied_param_types = take supplied_count params in
        List.iter2 unify supplied_param_types checked_argument_types;
        if supplied_count = param_count then
          (return, Ast.CallIndirect (callee_expression, checked_values))
        else
          let saved_names =
            List.mapi
              (fun index _ -> "__partial_saved_" ^ string_of_int index)
              checked_values
          in
          let rest_names =
            List.mapi
              (fun index _ -> "__partial_rest_" ^ string_of_int index)
              (drop supplied_count params)
          in
          let rest_types = drop supplied_count params in
          let saved_lets =
            List.map2
              (fun name (argument : Ast.argument) ->
                Ast.Let
                  {
                    let_name = name;
                    let_type = None;
                    let_value = argument.value;
                    let_mutable = false;
                    let_recursive = false;
                    let_span = None;
                  })
              saved_names checked_values
          in
          let supplied_call_args =
            List.map
              (fun name -> { Ast.name = None; value = Ast.Variable name })
              saved_names
          in
          let rest_call_args =
            List.map
              (fun name -> { Ast.name = None; value = Ast.Variable name })
              rest_names
          in
          let call =
            Ast.CallIndirect
              (callee_expression, supplied_call_args @ rest_call_args)
          in
          let returned_closure =
            {
              Ast.closure_type_params = [];
              Ast.closure_type_param_constraints = [];
              Ast.closure_type_param_constraint_args = [];
              Ast.closure_params =
                List.map (fun name -> (name, Ast.Unit, None)) rest_names;
              Ast.closure_mutable_params = [];
              closure_return = None;
              closure_body = [ Ast.Expr call ];
              closure_captures = saved_names @ List.map fst vars;
            }
          in
          let outer_closure =
            {
              Ast.closure_type_params = [];
              Ast.closure_type_param_constraints = [];
              Ast.closure_type_param_constraint_args = [];
              Ast.closure_params = [];
              Ast.closure_mutable_params = [];
              closure_return = None;
              closure_body =
                saved_lets @ [ Ast.Expr (Ast.Closure returned_closure) ];
              closure_captures = List.map fst vars;
            }
          in
          ( TFun (rest_types, return),
            Ast.CallIndirect (Ast.Closure outer_closure, []) )
    | TError ->
        ( TError,
          Ast.CallIndirect (callee_expression, List.map snd checked_arguments)
        )
    | _ ->
        fail ~code:"E_TYPE_MISMATCH" ~message:"cannot call non-function value"
          ()

  and check_arity name expected arguments =
    check_arity_count name expected (List.length arguments)

  and check_arity_count name expected actual =
    if expected <> actual then
      fail ~code:"E_TYPE_ARITY"
        ~message:
          ("`" ^ name ^ "` expects " ^ string_of_int expected
         ^ " arguments, got " ^ string_of_int actual)
        ()

  and check_some (ctx : Check_context.t) vars arguments =
    check_arity "Some" 1 arguments;
    let item_type, checked_value =
      S.check_expression ctx vars (List.hd arguments).value
    in
    ( TOption item_type,
      Ast.Call
        (Ast.Constructor "Some", [ { name = None; value = checked_value } ]) )

  and check_ok (ctx : Check_context.t) vars arguments =
    check_arity "Ok" 1 arguments;
    let ok_type, checked_value =
      S.check_expression ctx vars (List.hd arguments).value
    in
    ( TResult (ok_type, fresh_var ()),
      Ast.Call (Ast.Constructor "Ok", [ { name = None; value = checked_value } ])
    )

  and check_err (ctx : Check_context.t) vars arguments =
    check_arity "Err" 1 arguments;
    let error_type, checked_value =
      S.check_expression ctx vars (List.hd arguments).value
    in
    ( TResult (fresh_var (), error_type),
      Ast.Call
        (Ast.Constructor "Err", [ { name = None; value = checked_value } ]) )

  and check_plain_args (ctx : Check_context.t) vars
      (arguments : Ast.argument list) =
    List.map
      (fun (argument : Ast.argument) ->
        if Option.is_some argument.name then
          fail ~code:"E_TYPE_CONSTRUCTOR_FIELD_UNKNOWN"
            ~message:"named arguments require a known record constructor" ();
        let type_, checked_value = S.check_expression ctx vars argument.value in
        (type_, { argument with value = checked_value }))
      arguments

  and scheme_var_type_constraint_args (ctx : Check_context.t) (var : tyvar)
      constraint_name =
    match
      List.find_opt
        (fun (type_param, name, _) ->
          type_param = var.name && name = constraint_name)
        ctx.function_info.func_type_constraint_args
    with
    | Some (_, _, type_args) -> type_args
    | None -> []

  and fresh_trait_type_args (trait : trait_info) =
    List.map (fun _ -> fresh_var ()) trait.trait_type_params

  (* Returns (pattern trait args, instantiated trait args, selected
     impl match): pattern args name the dispatch function, instantiated
     args drive signature substitution and constraint checks. *)
  and trait_type_args_for_type (ctx : Check_context.t) (trait : trait_info)
      trait_method_name type_ =
    match prune type_ with
    | TVar var ->
        let type_args =
          match
            scheme_var_type_constraint_args ctx var trait.trait_qualified_name
          with
          | [] -> fresh_trait_type_args trait
          | type_args -> type_args
        in
        (type_args, type_args, None)
    | type_ -> (
        match
          Check_traits.select_impl_match ctx.registry trait.trait_qualified_name
            type_ ~method_name:(Some trait_method_name) ~expected_rendered:None
        with
        | Some matched ->
            ( matched.impl_match_pattern_args,
              matched.impl_match_trait_args,
              Some matched )
        | None ->
            let type_args = fresh_trait_type_args trait in
            (type_args, type_args, None))

  and associated_type_replacements (ctx : Check_context.t) (trait : trait_info)
      trait_method_name first_type type_args =
    let receiver_type = prune first_type in
    List.map
      (fun associated_type ->
        let source = "Self::" ^ associated_type in
        let replacement =
          match receiver_type with
          | TVar var -> (
              let projection = var.name ^ "::" ^ associated_type in
              match
                List.find_opt
                  (fun (scheme_var : tyvar) -> scheme_var.name = projection)
                  ctx.function_info.func_scheme_vars
              with
              | Some scheme_var -> TVar scheme_var
              | None -> fresh_named_var projection)
          | concrete_type -> (
              let rendered_args = rendered_type_args type_args in
              match
                Check_traits.select_impl_match ctx.registry
                  trait.trait_qualified_name concrete_type
                  ~method_name:(Some trait_method_name)
                  ~expected_rendered:(Some rendered_args)
              with
              | Some matched -> (
                  match
                    List.find_opt
                      (fun (name, assoc_params, _) ->
                        name = associated_type && assoc_params = [])
                      matched.impl_match_assoc_types
                  with
                  | Some (_, _, type_) -> type_
                  | None -> fresh_var ())
              | None -> fresh_var ())
        in
        (source, replacement))
      trait.trait_associated_types

  and check_trait_method_call (ctx : Check_context.t) vars name
      (arguments : Ast.argument list) =
    let candidates =
      Hashtbl.fold
        (fun _ trait accumulated ->
          match
            List.find_opt
              (fun trait_method -> trait_method.trait_method_name = name)
              trait.trait_methods
          with
          | Some trait_method -> (trait, trait_method) :: accumulated
          | None -> accumulated)
        ctx.registry.traits []
    in
    match candidates with
    | [] -> None
    | [ (trait, trait_method) ] -> (
        check_arity name
          (List.length trait_method.trait_method_params)
          arguments;
        if
          List.exists
            (fun (argument : Ast.argument) -> Option.is_some argument.name)
            arguments
        then
          fail ~code:"E_TYPE_ARITY"
            ~message:
              ("trait method `" ^ name ^ "` accepts positional arguments only")
            ();
        match trait_method.trait_method_params with
        | [] ->
            fail ~code:"E_TRAIT_METHOD"
              ~message:("trait method `" ^ name ^ "` requires a `Self` receiver")
              ()
        | (_, first_param_type) :: remaining_params ->
            let checked_expressions =
              List.map
                (fun (argument : Ast.argument) ->
                  let actual_type, checked_value =
                    S.check_expression ctx vars argument.value
                  in
                  (actual_type, checked_value))
                arguments
            in
            let first_type, checked_first = List.hd checked_expressions in
            let checked_rest = List.tl checked_expressions in
            let pattern_trait_args, trait_type_args, selected_match =
              trait_type_args_for_type ctx trait trait_method.trait_method_name
                first_type
            in
            (* Impl header constraints whose instantiated param type is
               still a variable of this function are propagation
               obligations: the enclosing function must declare the
               constraint itself, exactly as for a bare type-parameter
               receiver. Fresh inference variables are deferred. *)
            (match selected_match with
            | None -> ()
            | Some matched ->
                List.iter
                  (fun (param, cname, arg_tys, param_ty) ->
                    match prune param_ty with
                    | TVar var when var.name = "_" -> ()
                    | _ ->
                        check_type_satisfies_with_args ctx.registry
                          ctx.function_info param cname arg_tys param_ty)
                  matched.impl_match_constraint_checks);
            let replacements =
              [ ("Self", first_type) ]
              @ List.combine trait.trait_type_params trait_type_args
              @ associated_type_replacements ctx trait
                  trait_method.trait_method_name first_type trait_type_args
              @ List.map
                  (fun type_param -> (type_param, fresh_var ()))
                  trait_method.trait_method_type_params
            in
            let first_required_type =
              substitute_type replacements first_param_type
            in
            unify first_required_type first_type;
            let assoc_map =
              match selected_match with
              | None -> []
              | Some matched ->
                  List.map
                    (fun (name, assoc_params, assoc_ty) ->
                      (name, (assoc_params, assoc_ty)))
                    matched.impl_match_assoc_types
            in
            let self_base =
              match prune first_type with
              | TVar var -> Some var.name
              | _ -> None
            in
            let expand ty = expand_named_projections self_base assoc_map ty in
            let remaining_param_types =
              List.map
                (fun (_, type_) -> expand (substitute_type replacements type_))
                remaining_params
            in
            let rec check_rest remaining_params remaining_values checked_values
                =
              match remaining_values with
              | [] -> List.rev checked_values
              | (actual_type, checked_value) :: rest_values -> (
                  match remaining_params with
                  | [] ->
                      fail ~code:"E_TYPE_ARITY"
                        ~message:("too many arguments for `" ^ name ^ "`")
                        ()
                  | param_type :: rest_params ->
                      let actual_type =
                        Check_context.coerce_lifetime_types
                          (trait_method.trait_method_lifetime_bounds
                         @ ctx.function_info.func_lifetime_bounds)
                          actual_type param_type
                      in
                      unify param_type actual_type;
                      check_rest rest_params rest_values
                        ({ Ast.name = None; value = checked_value }
                        :: checked_values))
            in
            let checked_rest =
              check_rest remaining_param_types checked_rest []
            in
            (* Method type-parameter constraints are checked against the
               inferred types (fresh per-call variables, possibly linked
               by the argument unifications above). *)
            List.iter
              (fun (param, constraint_name, arg_tys) ->
                let inferred_ty =
                  match List.assoc_opt param replacements with
                  | Some ty -> ty
                  | None -> TError
                in
                let sub_args =
                  List.map (substitute_type replacements) arg_tys
                in
                check_type_satisfies_with_args ctx.registry ctx.function_info
                  param constraint_name sub_args inferred_ty)
              trait_method.trait_method_type_constraint_args;
            let method_dictionary_arguments =
              let pseudo_func =
                {
                  ctx.function_info with
                  func_type_params = trait_method.trait_method_type_params;
                  func_type_constraints =
                    trait_method.trait_method_type_constraints;
                  func_type_constraint_args =
                    List.map
                      (fun (param, cname, tys) ->
                        ( param,
                          cname,
                          List.map (substitute_type replacements) tys ))
                      trait_method.trait_method_type_constraint_args;
                }
              in
              trait_dictionary_arguments ctx.function_info ctx.registry
                pseudo_func replacements
            in
            let checked_first = { Ast.name = None; value = checked_first } in
            let checked_arguments = checked_first :: checked_rest in
            let type_param_name =
              match first_type with TVar var -> var.name | _ -> name
            in
            check_type_satisfies_with_args ctx.registry ctx.function_info
              type_param_name trait.trait_qualified_name trait_type_args
              first_type;
            let result_type =
              expand
                (substitute_type replacements trait_method.trait_method_return)
            in
            let dispatch_name =
              trait_dispatch_name ~type_args:pattern_trait_args
                trait.trait_qualified_name trait_method.trait_method_name
            in
            let dictionary_arguments =
              if
                List.exists trait_dictionary_type_has_vars pattern_trait_args
                || Check_traits.impl_group_competes ctx.registry
                     trait.trait_qualified_name trait_method.trait_method_name
                     (rendered_type_args pattern_trait_args)
              then
                match prune first_type with
                | TVar var ->
                    let shared_name =
                      shared_dictionary_param var.name
                        trait.trait_qualified_name
                    in
                    [ dictionary_argument (Ast.Variable shared_name) ]
                | _ ->
                    (* Concrete receiver dispatched through a generic
                       impl pattern: build the dictionary for the
                       selected impl instead of forwarding one. *)
                    let key =
                      match selected_match with
                      | Some matched ->
                          dispatch_name ^ "|"
                          ^ matched.impl_match_impl.impl_type_key
                      | None -> dispatch_name
                    in
                    [
                      dictionary_argument (Ast.Literal (Ast.StringLiteral key));
                    ]
              else []
            in
            Some
              ( result_type,
                Ast.Call
                  ( Ast.Variable dispatch_name,
                    checked_arguments @ dictionary_arguments
                    @ method_dictionary_arguments ) ))
    | _ ->
        fail ~code:"E_TRAIT_METHOD_AMBIGUOUS"
          ~message:("trait method `" ^ name ^ "` is provided by multiple traits")
          ()

  and check_function_call (ctx : Check_context.t) vars callee name
      (arguments : Ast.argument list) =
    match find_function ctx.module_name ctx.aliases ctx.registry name with
    | None -> (
        match check_trait_method_call ctx vars name arguments with
        | Some result -> result
        | None -> check_builtin_call ctx vars callee name arguments)
    | Some original_func ->
        check_call_exposure ctx.module_name name original_func;
        (match original_func.func_extern with
        | Some _ when ctx.unsafe_depth = 0 ->
            fail ~code:"E_UNSAFE"
              ~message:
                ("extern function `" ^ original_func.func_short_name
               ^ "` can only be called inside `with unsafe: Unsafe:`")
              ()
        | _ -> ());
        (* `std_io.print` is the public output sink: secret arguments are
           rejected here, at the call site, since the wrapper body only
           sees its own type parameter. *)
        if original_func.func_qualified_name = "std_io::print" then
          List.iter
            (fun (argument : Ast.argument) ->
              if
                secret_expression ctx.module_name ctx.aliases ctx.registry []
                  argument.value
              then
                fail ~code:"E_SECRET_PUBLIC"
                  ~message:"secret data cannot flow to public sink `print`"
                  ~hints:
                    [
                      "use `secure_log` if authorized; `declassify` is explicit";
                    ]
                  ())
            arguments;
        let recursive =
          original_func.func_qualified_name
          = ctx.function_info.func_qualified_name
        in
        let func, replacements =
          if recursive then (original_func, [])
          else instantiate_function_with_replacements original_func
        in
        let type_args =
          match
            List.map2
              (fun _ _ -> ())
              original_func.func_type_params
              (func_type_scheme_vars original_func)
          with
          | exception Invalid_argument _ -> []
          | _ ->
              List.map2
                (fun name var ->
                  let replacement =
                    match List.assoc_opt var.id replacements with
                    | Some type_ -> type_
                    | None -> TVar var
                  in
                  (name, replacement))
                original_func.func_type_params
                (func_type_scheme_vars original_func)
        in
        let reject_labeled_generic () =
          if
            original_func.func_type_params <> []
            && original_func.func_qualified_name <> "std_io::print"
          then
            List.iter
              (fun (_param_name, replacement) ->
                if Check_types.contains_ifc_label replacement then
                  fail ~code:"E_IFC"
                    ~message:
                      ("labeled value passed to generic function `"
                     ^ original_func.func_short_name ^ "` would erase its label"
                      )
                    ~hints:
                      [
                        "use a labeled API, or `declassify` explicitly at this \
                         boundary";
                      ]
                    ())
              type_args
        in
        let supplied_count = List.length arguments in
        let param_count = List.length func.func_params in
        let named =
          List.exists
            (fun (argument : Ast.argument) -> Option.is_some argument.name)
            arguments
        in
        let no_defaults =
          List.for_all
            (fun param -> Option.is_none param.param_default)
            func.func_params
        in
        if supplied_count < param_count && (not named) && no_defaults then (
          let param_types =
            List.map (fun param -> param.param_type) func.func_params
          in
          let func_type = TFun (param_types, func.func_return) in
          let forward_names =
            List.mapi
              (fun index _ -> "__forward_" ^ string_of_int index)
              param_types
          in
          let forward_args =
            List.map
              (fun name -> { Ast.name = None; value = Ast.Variable name })
              forward_names
          in
          let forwarding_closure =
            {
              Ast.closure_type_params = [];
              Ast.closure_type_param_constraints = [];
              Ast.closure_type_param_constraint_args = [];
              Ast.closure_params =
                List.map (fun name -> (name, Ast.Unit, None)) forward_names;
              Ast.closure_mutable_params = [];
              closure_return = None;
              closure_body =
                [
                  Ast.Expr
                    (Ast.Call
                       ( Ast.Variable original_func.func_qualified_name,
                         forward_args ));
                ];
              closure_captures = [];
            }
          in
          let rendered =
            check_indirect_call ctx vars (Ast.Closure forwarding_closure)
              arguments func_type
          in
          reject_labeled_generic ();
          check_type_constraints ctx.registry ctx.function_info original_func
            type_args;
          rendered)
        else
          let checked_arguments = check_arguments ctx vars func arguments in
          if original_func.func_qualified_name = "std_io::print" then
            List.iter
              (fun (argument : Ast.argument) ->
                match argument.value with
                | Ast.Variable var_name -> (
                    match List.assoc_opt var_name vars with
                    | Some (type_, _, _) ->
                        Check_context.linear_release ctx var_name type_
                    | None -> ())
                | _ -> ())
              checked_arguments;
          reject_labeled_generic ();
          check_type_constraints ctx.registry ctx.function_info original_func
            type_args;
          let dictionary_arguments =
            trait_dictionary_arguments ctx.function_info ctx.registry
              original_func type_args
          in
          let callee = Ast.Variable original_func.func_qualified_name in
          (* Per-tenant compile-time separation: tenant_id("acme")
             with a string literal argument gets the singleton type
             TenantId$acme; plain TenantId otherwise. Pairing via
             Scoped[Tenant, T] then unifies only matching tenants. *)
          let result_type =
            if original_func.func_qualified_name = "std_security::tenant_id"
            then
              match arguments with
              | [ argument ] -> (
                  match argument.Ast.value with
                  | Ast.Literal (Ast.StringLiteral literal) ->
                      (* Injective encoding: '_' -> "__", other unsafe
                         bytes -> "_xHH". The previous lossy mapping
                         (everything unsafe -> '_') made distinct
                         tenant literals collide in the singleton type
                         ("a/b" and "a_b" both became TenantId$a_b),
                         breaking compile-time tenant pairing. *)
                      let sanitized =
                        let buffer = Buffer.create (String.length literal) in
                        String.iter
                          (fun c ->
                            match c with
                            | '_' -> Buffer.add_string buffer "__"
                            | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '-'
                            | '.' ->
                                Buffer.add_char buffer c
                            | _ ->
                                Printf.bprintf buffer "_x%02x" (Char.code c))
                          literal;
                        Buffer.contents buffer
                      in
                      Check_types.TNamed ("TenantId$" ^ sanitized, [])
                  | _ -> func.func_return)
              | _ -> func.func_return
            else func.func_return
          in
          ( result_type,
            Ast.Call (callee, checked_arguments @ dictionary_arguments) )

  and instantiate_function_with_replacements func =
    let replacements =
      List.map
        (fun (var : tyvar) -> (var.id, fresh_var ()))
        func.func_scheme_vars
    in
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
    let params =
      List.map
        (fun (param : param_info) ->
          { param with param_type = clone param.param_type })
        func.func_params
    in
    let instantiated =
      { func with func_params = params; func_return = clone func.func_return }
    in
    (instantiated, replacements)

  and instantiate_function func =
    let instantiated, _ = instantiate_function_with_replacements func in
    instantiated

  and check_arguments (ctx : Check_context.t) vars func
      (arguments : Ast.argument list) =
    let named =
      List.exists
        (fun (argument : Ast.argument) -> Option.is_some argument.name)
        arguments
    in
    let unify_argument param_type actual_type =
      if
        func.func_qualified_name = "std_io::print"
        && Check_types.contains_confidential actual_type
      then
        fail ~code:"E_SECRET_PUBLIC"
          ~message:"secret data cannot flow to public sink `print`"
          ~hints:[ "use `secure_log` if authorized; `declassify` is explicit" ]
          ();
      if func.func_qualified_name = "std_io::secure_log" then
        unify param_type (Check_types.strip_labels actual_type)
      else unify param_type actual_type
    in
    let rec order params remaining named_mode (accumulated : Ast.argument list)
        =
      match params with
      | [] ->
          if remaining = [] then List.rev accumulated
          else
            fail ~code:"E_TYPE_ARITY"
              ~message:("too many arguments for `" ^ func.func_short_name ^ "`")
              ()
      | param :: rest_params -> (
          let rec take name scanned (remaining_arguments : Ast.argument list) =
            match remaining_arguments with
            | [] -> None
            | (argument : Ast.argument) :: rest ->
                if argument.name = Some name then Some (argument, scanned @ rest)
                else take name (scanned @ [ argument ]) rest
          in
          let find_positional (remaining_arguments : Ast.argument list) =
            match remaining_arguments with
            | argument :: rest when Option.is_none argument.name ->
                Some (argument, rest)
            | _ -> None
          in
          if named_mode then
            match take param.param_name [] remaining with
            | Some (argument, rest) ->
                let actual_type, checked_value =
                  S.check_expression ctx vars argument.value
                in
                let actual_type =
                  Check_context.coerce_lifetime_types
                    (func.func_lifetime_bounds
                   @ ctx.function_info.func_lifetime_bounds)
                    actual_type param.param_type
                in
                unify_argument param.param_type actual_type;
                order rest_params rest named_mode
                  ({ name = None; value = checked_value } :: accumulated)
            | None -> (
                match find_positional remaining with
                | Some (argument, rest) ->
                    let actual_type, checked_value =
                      S.check_expression ctx vars argument.value
                    in
                    let actual_type =
                      Check_context.coerce_lifetime_types
                        (func.func_lifetime_bounds
                       @ ctx.function_info.func_lifetime_bounds)
                        actual_type param.param_type
                    in
                    unify_argument param.param_type actual_type;
                    order rest_params rest named_mode
                      ({ name = None; value = checked_value } :: accumulated)
                | None ->
                    supply_default_or_fail param rest_params remaining
                      named_mode accumulated)
          else
            match find_positional remaining with
            | Some (argument, rest) ->
                let actual_type, checked_value =
                  S.check_expression ctx vars argument.value
                in
                let actual_type =
                  Check_context.coerce_lifetime_types
                    (func.func_lifetime_bounds
                   @ ctx.function_info.func_lifetime_bounds)
                    actual_type param.param_type
                in
                unify_argument param.param_type actual_type;
                order rest_params rest named_mode
                  ({ name = None; value = checked_value } :: accumulated)
            | None -> (
                match remaining with
                | argument :: _ when Option.is_some argument.name ->
                    order params remaining true accumulated
                | _ ->
                    supply_default_or_fail param rest_params remaining
                      named_mode accumulated))
    and supply_default_or_fail param rest_params remaining named_mode
        accumulated =
      match param.param_default with
      | Some default ->
          let actual_type, checked_value = S.check_expression ctx [] default in
          let actual_type =
            Check_context.coerce_lifetime_types
              (func.func_lifetime_bounds
             @ ctx.function_info.func_lifetime_bounds)
              actual_type param.param_type
          in
          unify_argument param.param_type actual_type;
          order rest_params remaining named_mode
            ({ name = None; value = checked_value } :: accumulated)
      | None ->
          fail ~code:"E_TYPE_ARITY"
            ~message:("missing argument `" ^ param.param_name ^ "`")
            ()
    in
    order func.func_params arguments named []

  and check_builtin_call (ctx : Check_context.t) vars callee name arguments =
    if name = "declassify" then check_declassify ctx vars callee arguments
    else check_builtin_call_regular ctx vars callee name arguments

  and check_declassify (ctx : Check_context.t) vars callee arguments =
    let value_type = fresh_var () in
    let optional_string name =
      {
        param_name = name;
        param_type = TStr;
        param_default = Some (Ast.Literal (Ast.StringLiteral ""));
      }
    in
    let synthetic_function =
      {
        func_qualified_name = "declassify";
        func_short_name = "declassify";
        func_module = ctx.module_name;
        func_type_params = [];
        func_type_constraints = [];
        func_type_constraint_args = [];
        func_scheme_vars = [];
        func_params =
          [
            {
              param_name = "value";
              param_type = value_type;
              param_default = None;
            };
            optional_string "reason";
            optional_string "authority";
          ];
        func_return = value_type;
        func_attributes = [];
        func_caps = None;
        func_effects = None;
        func_privileges = None;
        func_trust = [];
        func_secret_return = false;
        func_exposed = true;
        func_extern = None;
        func_lifetime_params = [];
        func_lifetime_bounds = [];
      }
    in
    let checked_arguments =
      check_arguments ctx vars synthetic_function arguments
    in
    (Check_types.strip_labels value_type, Ast.Call (callee, checked_arguments))

  and check_builtin_call_regular (ctx : Check_context.t) vars _callee name
      arguments =
    let checked_with_names = check_plain_args ctx vars arguments in
    let checked_arguments = List.map snd checked_with_names in
    let checked_types = List.map fst checked_with_names in
    let one name =
      check_arity name 1 arguments;
      List.hd checked_types
    in
    (* Spawn race guard: a thunk that captures a let mut variable (or
       a &mut reference, possibly nested in containers/records/enums)
       shares its cell with another thread with no synchronization —
       a data race on the PValue cell in C. Reject at
       spawn/spawn_value/pool_submit and when sending a closure over
       a channel, unless the module opts in with
       #[policy(allow_spawn_shared_mut)] for the join-synchronized
       signaling pattern (owner touches the cell only before spawn
       and after join). Thunks passed by variable are not inspected:
       captures are not tracked for closure values. *)
    let rec type_contains_mut_ref seen type_ =
      match Check_types.prune type_ with
      | TNamed (name, _args)
        when String.starts_with ~prefix:"&" name
             && String.ends_with ~suffix:" mut" name ->
          true
      | TNamed (name, args) ->
          List.exists (type_contains_mut_ref seen) args
          || (if List.mem name seen then false
              else
                match
                  Hashtbl.find_opt ctx.registry.Check_registry.types name
                with
                | Some info -> (
                    let seen = name :: seen in
                    match info.Check_registry.kind with
                    | Check_registry.RecordType fields ->
                        List.exists
                          (fun field ->
                            type_contains_mut_ref seen field.field_type)
                          fields
                    | Check_registry.EnumType cases ->
                        List.exists
                          (fun enum_case ->
                            List.exists (type_contains_mut_ref seen)
                              enum_case.enum_payload)
                          cases)
                | None -> false)
      | TList item | TOption item -> type_contains_mut_ref seen item
      | TTuple items -> List.exists (type_contains_mut_ref seen) items
      | TResult (ok, error) ->
          type_contains_mut_ref seen ok || type_contains_mut_ref seen error
      | TFun (params, return) ->
          List.exists (type_contains_mut_ref seen) params
          || type_contains_mut_ref seen return
      | TFunNamed (params, return) ->
          List.exists
            (fun (_, param_type, _) -> type_contains_mut_ref seen param_type)
            params
          || type_contains_mut_ref seen return
      | _ -> false
    in
    (* Conservative referenced-name collector over a closure body:
       closure_captures lists every in-scope variable (the runtime
       env captures all cells), but a race needs an actual reference
       to the mutable cell in the body. Over-approximates by name
       (shadowed inner bindings with the same name still count). *)
    let rec collect_refs_expr acc expression =
      match expression with
      | Ast.Variable name -> name :: acc
      | Ast.Literal _ | Ast.Constructor _ | Ast.ConstructorValue _ -> acc
      | Ast.List items | Ast.SetLiteral items | Ast.ArrayLiteral items
      | Ast.Tuple items ->
          List.fold_left collect_refs_expr acc items
      | Ast.MapLiteral entries ->
          List.fold_left
            (fun acc (key, value) ->
              collect_refs_expr (collect_refs_expr acc key) value)
            acc entries
      | Ast.Call (callee, arguments) | Ast.CallIndirect (callee, arguments) ->
          List.fold_left
            (fun acc (argument : Ast.argument) ->
              collect_refs_expr acc argument.Ast.value)
            (collect_refs_expr acc callee)
            arguments
      | Ast.Closure closure ->
          let acc =
            List.fold_left
              (fun acc (_, _, default) ->
                match default with
                | Some default -> collect_refs_expr acc default
                | None -> acc)
              acc closure.closure_params
          in
          collect_refs_block acc closure.closure_body
      | Ast.Field (record, _) -> collect_refs_expr acc record
      | Ast.Binary (_, left, right) ->
          collect_refs_expr (collect_refs_expr acc left) right
      | Ast.Unary (_, operand) -> collect_refs_expr acc operand
      | Ast.Conditional (condition, then_value, else_value) ->
          collect_refs_expr
            (collect_refs_expr (collect_refs_expr acc condition) then_value)
            else_value
      | Ast.Match (scrutinee, cases) ->
          List.fold_left (fun acc case -> collect_refs_case acc case)
            (collect_refs_expr acc scrutinee)
            cases
      | Ast.Raise exception_ -> collect_refs_expr acc exception_
      | Ast.Try (body, cases) ->
          List.fold_left (fun acc case -> collect_refs_case acc case)
            (collect_refs_block acc body)
            cases
      | Ast.TryFinally (body, cases, finalizer) ->
          collect_refs_block
            (List.fold_left (fun acc case -> collect_refs_case acc case)
               (collect_refs_block acc body)
               cases)
            finalizer
      | Ast.FString parts ->
          List.fold_left
            (fun acc part ->
              match part with
              | Ast.FExpression expression -> collect_refs_expr acc expression
              | Ast.FLiteral _ -> acc)
            acc parts
      | Ast.Index (collection, index) ->
          collect_refs_expr (collect_refs_expr acc collection) index
      | Ast.Propagate expression -> collect_refs_expr acc expression
    and collect_refs_case acc (case : Ast.case) =
      let acc =
        match case.guard with
        | Some guard -> collect_refs_expr acc guard
        | None -> acc
      in
      collect_refs_block acc case.body
    and collect_refs_block acc statements =
      List.fold_left collect_refs_stmt acc statements
    and collect_refs_stmt acc statement =
      match statement with
      | Ast.Expr expression -> collect_refs_expr acc expression
      | Ast.Let decl -> collect_refs_expr acc decl.let_value
      | Ast.Assign (name, value, _) -> collect_refs_expr (name :: acc) value
      | Ast.FieldAssign (name, _, value, _) ->
          collect_refs_expr (name :: acc) value
      | Ast.NestedFieldAssign (name, _, value, _) ->
          collect_refs_expr (name :: acc) value
      | Ast.IndexAssign (name, index, value, _) ->
          collect_refs_expr (collect_refs_expr (name :: acc) index) value
      | Ast.Return (Some value, _) -> collect_refs_expr acc value
      | Ast.Return (None, _) -> acc
      | Ast.If if_stmt ->
          let acc = collect_refs_expr acc if_stmt.condition in
          let acc = collect_refs_block acc if_stmt.then_body in
          let acc =
            List.fold_left
              (fun acc (condition, body) ->
                collect_refs_block (collect_refs_expr acc condition) body)
              acc if_stmt.elifs
          in
          (match if_stmt.else_body with
          | Some body -> collect_refs_block acc body
          | None -> acc)
      | Ast.While (condition, body, _) ->
          collect_refs_block (collect_refs_expr acc condition) body
      | Ast.For (_, iterable, body, _) ->
          collect_refs_block (collect_refs_expr acc iterable) body
      | Ast.With (_, body, _) -> collect_refs_block acc body
      | Ast.Borrow (_, _, _, body, _) -> collect_refs_block acc body
      | Ast.SpawnScope (body, _) -> collect_refs_block acc body
      | Ast.Select (cases, _) ->
          List.fold_left
            (fun acc case ->
              let acc =
                match case.Ast.select_expr with
                | Some expression -> collect_refs_expr acc expression
                | None -> acc
              in
              collect_refs_block acc case.Ast.select_body)
            acc cases
      | Ast.Errdefer body -> collect_refs_block acc body
      | Ast.Break | Ast.Continue -> acc
    in
    let closure_referenced_names (closure : Ast.closure_decl) =
      let from_defaults =
        List.fold_left
          (fun acc (_, _, default) ->
            match default with
            | Some default -> collect_refs_expr acc default
            | None -> acc)
          [] closure.closure_params
      in
      let referenced = collect_refs_block from_defaults closure.closure_body in
      List.filter
        (fun name -> List.mem name closure.closure_captures)
        referenced
    in
    let check_spawn_no_shared_mut expression =
      let allowed =
        match
          Hashtbl.find_opt ctx.registry.Check_registry.modules ctx.module_name
        with
        | Some info ->
            List.mem "allow_spawn_shared_mut"
              info.Check_registry.module_policy
        | None -> false
      in
      if not allowed then
        match expression with
        | Ast.Closure closure ->
            List.iter
              (fun name ->
                let violation =
                  (match List.assoc_opt name vars with
                   | Some (type_, mutable_, _) ->
                       mutable_ || type_contains_mut_ref [] type_
                   | None -> false)
                  || Check_context.innermost_borrow_mode ctx name
                     = Some Check_context.Mut
                in
                if violation then
                  fail ~code:"E_SPAWN_SHARED_MUT"
                    ~message:
                      ("spawned thunk captures mutable variable `" ^ name
                     ^ "`: the shared cell races across threads without \
                        synchronization; transfer values through channels \
                        or return them (spawn_value/await), or declare \
                        #[policy(allow_spawn_shared_mut)] for the \
                        join-synchronized signaling pattern")
                    ())
              (closure_referenced_names closure)
        | _ -> ()
    in
    (* Observational builtins borrow linear values instead of moving
       them: undo the use recorded for a direct variable argument. *)
    let release_borrowed index =
      match List.nth_opt checked_arguments index with
      | Some ({ value = Ast.Variable var_name; _ } : Ast.argument) -> (
          match List.assoc_opt var_name vars with
          | Some (type_, _, _) ->
              Check_context.linear_release ctx var_name type_
          | None -> ())
      | _ -> ()
    in
    (* The stdio primitives are library implementation details (the `write`
       under the `stdio`): only the `std_io` module may call them directly. *)
    (* Primitive access requires provenance, not just a name: the
       calling module must be the shipped stdlib module, i.e. its
       source file lives under a stdlib root (`…/stdlib/<allowed>.pia`
       or the installed `…/share/pia/<allowed>.pia` layout). A local
       file that merely shares the module name `std_crypto` (shadow
       module in a project directory) does not qualify — the shipped
       library is part of the TCB, a same-named local file is not. *)
    let shipped_stdlib_file allowed path =
      let rec fold accumulated = function
        | [] -> List.rev accumulated
        | "" :: rest | "." :: rest -> fold accumulated rest
        | ".." :: rest -> (
            match accumulated with
            | _ :: popped -> fold popped rest
            | [] -> fold [] rest)
        | component :: rest -> fold (component :: accumulated) rest
      in
      let components = fold [] (String.split_on_char '/' path) in
      (* Shipped layouts: <root>/stdlib/<allowed>.pia (flat file) or
         <root>/stdlib/<allowed>/*.pia (folder submodule of the shipped
         library), and the same under share/pia/. *)
      let is_allowed_suffix = function
        | [] -> false
        | first :: _ ->
            first = allowed ^ ".pia"
            || first = allowed
            (* Flat submodule files (std_net_socket.pia) ship next to
               the facade; the underscore prefix ties them to the
               same library. *)
            || String.starts_with ~prefix:(allowed ^ "_") first
               && String.ends_with ~suffix:".pia" first
      in
      let rec under_stdlib = function
        | [] -> false
        | "stdlib" :: rest -> is_allowed_suffix rest
        | _ :: rest -> under_stdlib rest
      in
      let rec under_share_pia = function
        | [] -> false
        | "share" :: "pia" :: rest -> is_allowed_suffix rest
        | _ :: rest -> under_share_pia rest
      in
      under_stdlib components || under_share_pia components
    in
    let assert_primitive_module ~allowed name public_name =
      let name_matches =
        ctx.module_name = allowed
        || String.starts_with ~prefix:(allowed ^ "::") ctx.module_name
        || String.starts_with ~prefix:(allowed ^ "_") ctx.module_name
      in
      let provenance_matches =
        match
          Hashtbl.find_opt ctx.registry.Check_registry.modules ctx.module_name
        with
        | Some info ->
            shipped_stdlib_file allowed info.Check_registry.module_path
        | None -> false
      in
      if not (name_matches && provenance_matches) then
        fail ~code:"E_TYPE_UNKNOWN"
          ~message:
            ("`" ^ name ^ "` is internal to the shipped `" ^ allowed
           ^ "` library module")
          ~hints:[ "from " ^ allowed ^ " import " ^ public_name ]
          ()
    in
    let assert_std_io_primitive name public_name =
      assert_primitive_module ~allowed:"std_io" name public_name
    in
    match name with
    | "__print" ->
        assert_std_io_primitive name "print";
        let print_arg_type = one "__print" in
        if Check_types.contains_confidential print_arg_type then
          fail ~code:"E_SECRET_PUBLIC"
            ~message:"secret data cannot flow to public sink `print`"
            ~hints:
              [ "use `secure_log` if authorized; `declassify` is explicit" ]
            ();
        if
          secret_expression ctx.module_name ctx.aliases ctx.registry []
            (List.hd arguments).value
        then
          fail ~code:"E_SECRET_PUBLIC"
            ~message:"secret data cannot flow to public sink `print`"
            ~hints:
              [ "use `secure_log` if authorized; `declassify` is explicit" ]
            ();
        (TUnit, Ast.Call (Ast.Variable "__print", [ List.hd checked_arguments ]))
    | "__secure_log" ->
        assert_std_io_primitive name "secure_log";
        let type_ = one "__secure_log" in
        unify type_ TStr;
        ( TUnit,
          Ast.Call (Ast.Variable "__secure_log", [ List.hd checked_arguments ])
        )
    | "__eprint" ->
        assert_std_io_primitive name "eprint";
        let print_arg_type = one "__eprint" in
        if Check_types.contains_confidential print_arg_type then
          fail ~code:"E_SECRET_PUBLIC"
            ~message:"secret data cannot flow to public sink `eprint`"
            ~hints:
              [ "use `secure_log` if authorized; `declassify` is explicit" ]
            ();
        if
          secret_expression ctx.module_name ctx.aliases ctx.registry []
            (List.hd arguments).value
        then
          fail ~code:"E_SECRET_PUBLIC"
            ~message:"secret data cannot flow to public sink `eprint`"
            ~hints:
              [ "use `secure_log` if authorized; `declassify` is explicit" ]
            ();
        ( TUnit,
          Ast.Call (Ast.Variable "__eprint", [ List.hd checked_arguments ]) )
    | "to_char" ->
        let type_ = one "to_char" in
        unify type_ TInt;
        ( TOption (TNamed ("char", [])),
          Ast.Call (Ast.Variable "to_char", checked_arguments) )
    | "char_code" ->
        let type_ = one "char_code" in
        let labels, base = Check_types.labels_of_type type_ in
        unify (TNamed ("char", [])) base;
        ( Check_types.wrap_labels labels TInt,
          Ast.Call (Ast.Variable "char_code", [ List.hd checked_arguments ]) )
    | "char_at" ->
        check_arity "char_at" 2 arguments;
        let text_labels, text_base =
          Check_types.labels_of_type (List.nth checked_types 0)
        in
        unify text_base TStr;
        unify (List.nth checked_types 1) TInt;
        ( Check_types.wrap_labels text_labels (TOption (TNamed ("char", []))),
          Ast.Call (Ast.Variable "char_at", checked_arguments) )
    | "chars" ->
        let type_ = one "chars" in
        let labels, base = Check_types.labels_of_type type_ in
        unify base TStr;
        ( Check_types.wrap_labels labels (TList (TNamed ("char", []))),
          Ast.Call (Ast.Variable "chars", [ List.hd checked_arguments ]) )
    | "char_lower" | "char_upper" ->
        let type_ = one name in
        let labels, base = Check_types.labels_of_type type_ in
        unify (TNamed ("char", [])) base;
        ( Check_types.wrap_labels labels (TNamed ("char", [])),
          Ast.Call (Ast.Variable name, [ List.hd checked_arguments ]) )
    | "to_array" ->
        check_arity "to_array" 1 arguments;
        let element_type =
          match prune (List.nth checked_types 0) with
          | TList element -> element
          | _ ->
              fail ~code:"E_TYPE_MISMATCH" ~message:"to_array requires list[T]"
                ()
        in
        ( TNamed ("array", [ element_type ]),
          Ast.Call (Ast.Variable "to_array", checked_arguments) )
    | "array_to_list" ->
        check_arity "array_to_list" 1 arguments;
        let element_type =
          match prune (List.nth checked_types 0) with
          | TNamed ("array", [ element ]) -> element
          | _ ->
              fail ~code:"E_TYPE_MISMATCH"
                ~message:"array_to_list requires array[T]" ()
        in
        ( TList element_type,
          Ast.Call (Ast.Variable "array_to_list", checked_arguments) )
    | "array_push" ->
        check_arity "array_push" 2 arguments;
        let element_type =
          match prune (List.nth checked_types 0) with
          | TNamed ("array", [ element ]) -> element
          | _ ->
              fail ~code:"E_TYPE_MISMATCH"
                ~message:"array_push requires array[T] as first argument" ()
        in
        unify (List.nth checked_types 1) element_type;
        ( TNamed ("array", [ element_type ]),
          Ast.Call (Ast.Variable "array_push", checked_arguments) )
    | "array_reserve" ->
        check_arity "array_reserve" 2 arguments;
        let element_type =
          match prune (List.nth checked_types 0) with
          | TNamed ("array", [ element ]) -> element
          | _ ->
              fail ~code:"E_TYPE_MISMATCH"
                ~message:"array_reserve requires array[T] as first argument" ()
        in
        unify (List.nth checked_types 1) TInt;
        ( TNamed ("array", [ element_type ]),
          Ast.Call (Ast.Variable "array_reserve", checked_arguments) )
    | "len" ->
        let type_ = one "len" in
        release_borrowed 0;
        let labels, base = Check_types.labels_of_type type_ in
        (match prune base with
        | TList _ | TStr | TBytes | TTuple _ | TVar _ -> ()
        | TNamed ("map", _) | TNamed ("set", _) | TNamed ("array", _) -> ()
        | _ ->
            fail ~code:"E_TYPE_MISMATCH"
              ~message:"len requires list/str/bytes/array/set/map" ());
        ( Check_types.wrap_labels labels TInt,
          Ast.Call (Ast.Variable "len", [ List.hd checked_arguments ]) )
    | "clone" -> (
        let type_ = one "clone" in
        release_borrowed 0;
        let type_param_name =
          match prune type_ with TVar var -> var.name | _ -> "clone"
        in
        check_type_satisfies ctx.registry ctx.function_info type_param_name
          "Clone" type_;
        let result_type = prune type_ in
        match
          S.checked_kind_dispatch ctx type_ "Clone" "clone"
            [ (List.hd checked_arguments).value ]
            result_type
        with
        | Some result -> result
        | None ->
            ( result_type,
              Ast.Call (Ast.Variable "clone", [ List.hd checked_arguments ]) ))
    | "to_str" -> (
        let type_ = one "to_str" in
        release_borrowed 0;
        (match prune type_ with
        | TVar var ->
            if
              List.exists
                (fun (scheme_var : tyvar) -> scheme_var.id = var.id)
                ctx.function_info.func_scheme_vars
            then
              check_type_satisfies ctx.registry ctx.function_info var.name
                "Show" type_
        | _ -> ());
        match
          S.checked_kind_dispatch ctx type_ "Show" "to_str"
            [ (List.hd checked_arguments).value ]
            TStr
        with
        | Some result -> result
        | None ->
            ( Check_types.wrap_labels
                (fst (Check_types.labels_of_type type_))
                TStr,
              Ast.Call (Ast.Variable "to_str", [ List.hd checked_arguments ]) ))
    | "__ref" | "__ref_mut" ->
        let is_mut = name = "__ref_mut" in
        check_arity name 2 arguments;
        let lifetime =
          match (List.nth checked_arguments 1).value with
          | Ast.Literal (Ast.StringLiteral text)
            when String.starts_with ~prefix:"'" text ->
              text
          | _ ->
              fail ~code:"E_BORROW"
                ~message:"reference creation requires a literal lifetime" ()
        in
        if not (List.mem lifetime ctx.function_info.func_lifetime_params) then
          fail ~code:"E_BORROW"
            ~message:
              ("unknown lifetime `" ^ lifetime
             ^ "` (not declared in the enclosing function)")
            ();
        let var_name, var_type =
          match (List.hd checked_arguments).value with
          | Ast.Variable var_name -> (
              match List.assoc_opt var_name vars with
              | Some (type_, _, _) -> (var_name, type_)
              | None ->
                  fail ~code:"E_BORROW"
                    ~message:
                      ("cannot reference unknown variable `" ^ var_name ^ "`")
                    ())
          | _ ->
              fail ~code:"E_BORROW" ~message:"references require a variable" ()
        in
        let innermost = Check_context.innermost_borrow_mode ctx var_name in
        if is_mut && innermost <> None then
          fail ~code:"E_BORROW"
            ~message:
              ("variable `" ^ var_name
             ^ "` is already borrowed; cannot create a mutable reference")
            ();
        (if is_mut then
           match
             List.find_opt
               (fun (binding, origin) ->
                 origin = var_name
                 &&
                 match List.assoc_opt binding vars with
                 | Some (TNamed (ref_name, _), _, _) ->
                     String.starts_with ~prefix:"&" ref_name
                     && String.ends_with ~suffix:" mut" ref_name
                 | _ -> false)
               !(ctx.ref_origins)
           with
           | Some (binding, _) ->
               fail ~code:"E_BORROW"
                 ~message:
                   ("variable `" ^ var_name
                  ^ "` is already mutably borrowed by `" ^ binding
                  ^ "`; only one live mutable reference is allowed")
                 ()
           | None -> ());
        if
          List.exists
            (fun (borrowed_name, _, region) ->
              borrowed_name = var_name
              &&
              match region with
              | Some region_name ->
                  String.starts_with ~prefix:"'" region_name
                  && not
                       (String.starts_with ~prefix:"'__elided" lifetime
                       || Check_context.lifetime_outlives
                            ctx.function_info.func_lifetime_bounds region_name
                            lifetime)
              | None -> false)
            ctx.borrows
        then
          fail ~code:"E_BORROW"
            ~message:
              ("variable `" ^ var_name
             ^ "` is borrowed under a lifetime that does not outlive `"
             ^ lifetime ^ "`")
            ();
        (* Creating a reference borrows the variable; it does not
           consume the move recorded for the argument variable. *)
        Check_context.linear_release ctx var_name var_type;
        let ref_name = "&" ^ lifetime ^ if is_mut then " mut" else "" in
        ( TNamed (ref_name, [ var_type ]),
          Ast.Call (Ast.Variable name, checked_arguments) )
    | "__deref" ->
        let type_ = one "__deref" in
        let element_type =
          match prune type_ with
          | TNamed (name, [ element ]) when String.starts_with ~prefix:"&" name
            ->
              element
          | _ ->
              fail ~code:"E_BORROW" ~message:"deref requires a reference value"
                ()
        in
        ( element_type,
          Ast.Call (Ast.Variable "__deref", [ List.hd checked_arguments ]) )
    | "__set_field" ->
        check_arity "__set_field" 3 arguments;
        (TUnit, Ast.Call (Ast.Variable "__set_field", checked_arguments))
    | "__set_index" ->
        check_arity "__set_index" 3 arguments;
        (TUnit, Ast.Call (Ast.Variable "__set_index", checked_arguments))
    | "__set_deref" ->
        check_arity "__set_deref" 2 arguments;
        (match prune (List.nth checked_types 0) with
        | TNamed (type_name, [ inner ])
          when String.starts_with ~prefix:"&" type_name ->
            if not (String.ends_with ~suffix:" mut" type_name) then
              fail ~code:"E_MUTABILITY"
                ~message:"cannot assign through a shared reference" ();
            unify inner (List.nth checked_types 1)
        | _ ->
            fail ~code:"E_BORROW"
              ~message:"deref assignment requires a mutable reference" ());
        Check_context.check_no_typed_borrow_escape ctx
          (List.nth checked_arguments 1).Ast.value ();
        (TUnit, Ast.Call (Ast.Variable "__set_deref", checked_arguments))
    | "serialize" ->
        let type_ = one "serialize" in
        let strict =
          match
            Hashtbl.find_opt ctx.registry.Check_registry.modules ctx.module_name
          with
          | Some info ->
              List.mem "no_unchecked_deserialization"
                info.Check_registry.module_policy
          | None -> false
        in
        Check_traits.check_serializable ~strict ctx.registry type_;
        ( TStr,
          Ast.Call (Ast.Variable "serialize", [ List.hd checked_arguments ]) )
    | "deserialize" ->
        check_arity "deserialize" 1 arguments;
        unify TStr (List.hd checked_types);
        let element_type = fresh_var () in
        ctx.pending_serializable := element_type :: !(ctx.pending_serializable);
        ( TOption element_type,
          Ast.Call (Ast.Variable "deserialize", [ List.hd checked_arguments ])
        )
    | "spawn" ->
        let type_ = one "spawn" in
        (match prune type_ with
        | TFun ([], TUnit) | TFunNamed ([], TUnit) -> ()
        | TFunGeneric _ ->
            fail ~code:"E_ASYNC" ~message:"spawn does not accept generic thunks"
              ()
        | _ ->
            fail ~code:"E_ASYNC" ~message:"spawn expects a () -> unit thunk" ());
        Check_context.check_no_typed_borrow_escape ctx
          (List.hd checked_arguments).Ast.value ();
        check_spawn_no_shared_mut (List.hd checked_arguments).Ast.value;
        (TInt, Ast.Call (Ast.Variable "spawn", [ List.hd checked_arguments ]))
    | "block_on" ->
        let type_ = one "block_on" in
        (match prune type_ with
        | TInt | TNamed ("future", _) -> ()
        | _ ->
            fail ~code:"E_ASYNC" ~message:"block_on expects a task id or future"
              ());
        ( TUnit,
          Ast.Call (Ast.Variable "block_on", [ List.hd checked_arguments ]) )
    | "spawn_value" ->
        let type_ = one "spawn_value" in
        let element_type =
          match prune type_ with
          | TFun ([], return_type) -> return_type
          | TFunNamed ([], return_type) -> return_type
          | TFunGeneric _ ->
              fail ~code:"E_ASYNC"
                ~message:"spawn_value does not accept generic thunks" ()
          | _ ->
              fail ~code:"E_ASYNC"
                ~message:"spawn_value expects a () -> T thunk" ()
        in
        Check_context.check_no_typed_borrow_escape ctx
          (List.hd checked_arguments).Ast.value ();
        check_spawn_no_shared_mut (List.hd checked_arguments).Ast.value;
        ( TNamed ("future", [ element_type ]),
          Ast.Call (Ast.Variable "spawn_value", [ List.hd checked_arguments ])
        )
    | "thread_pool" ->
        check_arity "thread_pool" 1 arguments;
        unify (List.nth checked_types 0) TInt;
        ( TNamed ("thread_pool", []),
          Ast.Call (Ast.Variable "thread_pool", checked_arguments) )
    | "pool_submit" ->
        check_arity "pool_submit" 2 arguments;
        unify (List.nth checked_types 0) (TNamed ("thread_pool", []));
        let element_type =
          match prune (List.nth checked_types 1) with
          | TFun ([], return_type) -> return_type
          | TFunNamed ([], return_type) -> return_type
          | TFunGeneric _ ->
              fail ~code:"E_ASYNC"
                ~message:"pool_submit does not accept generic thunks" ()
          | _ ->
              fail ~code:"E_ASYNC"
                ~message:"pool_submit expects a thread_pool and a () -> T thunk"
                ()
        in
        Check_context.check_no_typed_borrow_escape ctx
          (List.nth checked_arguments 1).Ast.value ();
        check_spawn_no_shared_mut (List.nth checked_arguments 1).Ast.value;
        ( TNamed ("future", [ element_type ]),
          Ast.Call (Ast.Variable "pool_submit", checked_arguments) )
    | "pool_shutdown" ->
        check_arity "pool_shutdown" 1 arguments;
        unify (List.nth checked_types 0) (TNamed ("thread_pool", []));
        (TUnit, Ast.Call (Ast.Variable "pool_shutdown", checked_arguments))
    | "channel" ->
        check_arity "channel" 0 arguments;
        ( TNamed ("channel", [ fresh_var () ]),
          Ast.Call (Ast.Variable "channel", []) )
    | "channel_with_capacity" ->
        check_arity "channel_with_capacity" 1 arguments;
        unify (List.nth checked_types 0) TInt;
        ( TNamed ("channel", [ fresh_var () ]),
          Ast.Call (Ast.Variable "channel_with_capacity", checked_arguments) )
    | "send" ->
        check_arity "send" 2 arguments;
        let element_type = fresh_var () in
        unify (List.nth checked_types 0) (TNamed ("channel", [ element_type ]));
        unify element_type (List.nth checked_types 1);
        Check_context.check_no_typed_borrow_escape ctx
          (List.nth checked_arguments 1).Ast.value ();
        check_spawn_no_shared_mut (List.nth checked_arguments 1).Ast.value;
        (TUnit, Ast.Call (Ast.Variable "send", checked_arguments))
    | "recv" ->
        let type_ = one "recv" in
        let element_type = fresh_var () in
        unify type_ (TNamed ("channel", [ element_type ]));
        ( TOption element_type,
          Ast.Call (Ast.Variable "recv", [ List.hd checked_arguments ]) )
    | "cancel" ->
        let type_ = one "cancel" in
        (match prune type_ with
        | TInt | TNamed ("future", _) -> ()
        | _ ->
            fail ~code:"E_ASYNC" ~message:"cancel expects a task id or future"
              ());
        (TUnit, Ast.Call (Ast.Variable "cancel", [ List.hd checked_arguments ]))
    | "recv_blocking" ->
        let type_ = one "recv_blocking" in
        let element_type = fresh_var () in
        unify type_ (TNamed ("channel", [ element_type ]));
        ( TOption element_type,
          Ast.Call (Ast.Variable "recv_blocking", [ List.hd checked_arguments ])
        )
    | "close" ->
        let type_ = one "close" in
        unify type_ (TNamed ("channel", [ fresh_var () ]));
        (TUnit, Ast.Call (Ast.Variable "close", [ List.hd checked_arguments ]))
    | "await" ->
        let type_ = one "await" in
        let element_type =
          match prune type_ with
          | TNamed ("future", [ element ]) -> element
          | _ ->
              fail ~code:"E_ASYNC" ~message:"await expects a future[T] value" ()
        in
        (match (List.hd checked_arguments).value with
        | Ast.Variable var_name ->
            Check_context.mark_future_awaited ctx var_name
        | _ -> ());
        ( element_type,
          Ast.Call (Ast.Variable "await", [ List.hd checked_arguments ]) )
    | "to_int" ->
        let type_ = one "to_int" in
        let labels, base = Check_types.labels_of_type type_ in
        (match prune base with
        | TStr | TInt | TFloat | TBool | TVar _ -> ()
        | _ ->
            fail ~code:"E_TYPE_MISMATCH"
              ~message:"to_int requires str/int/float/bool" ());
        ( Check_types.wrap_labels labels TInt,
          Ast.Call (Ast.Variable "to_int", [ List.hd checked_arguments ]) )
    | "to_float" ->
        let type_ = one "to_float" in
        let labels, base = Check_types.labels_of_type type_ in
        (match prune base with
        | TStr | TInt | TFloat | TVar _ -> ()
        | _ ->
            fail ~code:"E_TYPE_MISMATCH"
              ~message:"to_float requires str/int/float" ());
        ( Check_types.wrap_labels labels TFloat,
          Ast.Call (Ast.Variable "to_float", [ List.hd checked_arguments ]) )
    | "panic" ->
        let type_ = one "panic" in
        unify type_ TStr;
        ( fresh_var (),
          Ast.Call (Ast.Variable "panic", [ List.hd checked_arguments ]) )
    | "assert" ->
        if checked_types = [] || List.length checked_types > 2 then
          fail ~code:"E_TYPE_ARITY"
            ~message:"assert expects condition and optional message" ();
        unify (List.hd checked_types) TBool;
        if List.length checked_types = 2 then
          unify (List.nth checked_types 1) TStr;
        (TUnit, Ast.Call (Ast.Variable "assert", checked_arguments))
    | "__read_file" ->
        assert_primitive_module ~allowed:"std_fs" name "read_file";
        let type_ = one "__read_file" in
        unify type_ TStr;
        ( TResult (TStr, TStr),
          Ast.Call (Ast.Variable "__read_file", checked_arguments) )
    | "__read_file_safe" ->
        assert_primitive_module ~allowed:"std_fs" name "read_file_safe";
        let type_ = one "__read_file_safe" in
        unify type_ (TNamed ("FilePathSafe", []));
        ( TResult (TStr, TStr),
          Ast.Call (Ast.Variable "__read_file_safe", checked_arguments) )
    | "__read_file_chunks" ->
        assert_primitive_module ~allowed:"std_fs" name "read_chunks";
        check_arity "__read_file_chunks" 2 arguments;
        unify (List.nth checked_types 0) TStr;
        unify (List.nth checked_types 1) TInt;
        ( TResult (TList TStr, TStr),
          Ast.Call (Ast.Variable "__read_file_chunks", checked_arguments) )
    | "__file_exists" ->
        assert_primitive_module ~allowed:"std_fs" name "exists";
        let type_ = one "__file_exists" in
        unify type_ TStr;
        (TBool, Ast.Call (Ast.Variable "__file_exists", checked_arguments))
    | "__is_dir" ->
        assert_primitive_module ~allowed:"std_fs" name "is_dir";
        let type_ = one "__is_dir" in
        unify type_ TStr;
        (TBool, Ast.Call (Ast.Variable "__is_dir", checked_arguments))
    | "__list_dir" ->
        assert_primitive_module ~allowed:"std_fs" name "list_dir";
        let type_ = one "__list_dir" in
        unify type_ TStr;
        ( TResult (TList TStr, TStr),
          Ast.Call (Ast.Variable "__list_dir", checked_arguments) )
    | "__make_dir" ->
        assert_primitive_module ~allowed:"std_fs" name "make_dir";
        let type_ = one "__make_dir" in
        unify type_ TStr;
        ( TResult (TUnit, TStr),
          Ast.Call (Ast.Variable "__make_dir", checked_arguments) )
    | "__remove_path" ->
        assert_primitive_module ~allowed:"std_fs" name "remove";
        let type_ = one "__remove_path" in
        unify type_ TStr;
        ( TResult (TUnit, TStr),
          Ast.Call (Ast.Variable "__remove_path", checked_arguments) )
    | "__rename_path" ->
        assert_primitive_module ~allowed:"std_fs" name "rename";
        check_arity "__rename_path" 2 arguments;
        unify (List.nth checked_types 0) TStr;
        unify (List.nth checked_types 1) TStr;
        ( TResult (TUnit, TStr),
          Ast.Call (Ast.Variable "__rename_path", checked_arguments) )
    | "__append_file" ->
        assert_primitive_module ~allowed:"std_fs" name "append";
        check_arity "__append_file" 2 arguments;
        unify (List.nth checked_types 0) TStr;
        unify (List.nth checked_types 1) TStr;
        ( TResult (TUnit, TStr),
          Ast.Call (Ast.Variable "__append_file", checked_arguments) )
    | "__read_file_bytes" ->
        assert_primitive_module ~allowed:"std_fs" name "read_bytes";
        let type_ = one "__read_file_bytes" in
        unify type_ TStr;
        ( TResult (TBytes, TStr),
          Ast.Call (Ast.Variable "__read_file_bytes", checked_arguments) )
    | "__file_stat" ->
        assert_primitive_module ~allowed:"std_fs" name "stat";
        let type_ = one "__file_stat" in
        unify type_ TStr;
        ( TResult (TNamed ("std_fs::FileInfo", []), TStr),
          Ast.Call (Ast.Variable "__file_stat", checked_arguments) )
    | "__write_file" ->
        assert_primitive_module ~allowed:"std_fs" name "write_file";
        check_arity "__write_file" 2 arguments;
        unify (List.nth checked_types 0) TStr;
        unify (List.nth checked_types 1) TStr;
        ( TResult (TUnit, TStr),
          Ast.Call (Ast.Variable "__write_file", checked_arguments) )
    | "__write_file_safe" ->
        assert_primitive_module ~allowed:"std_fs" name "write_file_safe";
        check_arity "__write_file_safe" 2 arguments;
        unify (List.nth checked_types 0) (TNamed ("FilePathSafe", []));
        unify (List.nth checked_types 1) TStr;
        ( TResult (TUnit, TStr),
          Ast.Call (Ast.Variable "__write_file_safe", checked_arguments) )
    | "__get_env" ->
        assert_primitive_module ~allowed:"std_env" name "get_env";
        let type_ = one "__get_env" in
        unify type_ TStr;
        (TOption TStr, Ast.Call (Ast.Variable "__get_env", checked_arguments))
    | "__now" ->
        assert_primitive_module ~allowed:"std_time" name "now_unix";
        check_arity "__now" 0 arguments;
        (TInt, Ast.Call (Ast.Variable "__now", checked_arguments))
    | "__now_monotonic_ms" ->
        assert_primitive_module ~allowed:"std_time" name "now_monotonic_ms";
        check_arity "__now_monotonic_ms" 0 arguments;
        (TInt, Ast.Call (Ast.Variable "__now_monotonic_ms", checked_arguments))
    | "__sleep_ms" ->
        assert_primitive_module ~allowed:"std_time" name "sleep_ms";
        check_arity "__sleep_ms" 1 arguments;
        unify (List.nth checked_types 0) TInt;
        (TUnit, Ast.Call (Ast.Variable "__sleep_ms", checked_arguments))
    | "__random_int" ->
        assert_primitive_module ~allowed:"std_rng" name "random_int";
        check_arity "__random_int" 2 arguments;
        unify (List.nth checked_types 0) TInt;
        unify (List.nth checked_types 1) TInt;
        (TInt, Ast.Call (Ast.Variable "__random_int", checked_arguments))
    | "__tcp_connect" ->
        assert_primitive_module ~allowed:"std_net" name "tcp_connect";
        check_arity "__tcp_connect" 2 arguments;
        unify (List.nth checked_types 0) TStr;
        unify (List.nth checked_types 1) TInt;
        ( TResult (TNamed ("std_net_socket::Socket", []), TStr),
          Ast.Call (Ast.Variable "__tcp_connect", checked_arguments) )
    | "__tcp_connect_public" ->
        assert_primitive_module ~allowed:"std_net" name "tcp_connect_public";
        check_arity "__tcp_connect_public" 2 arguments;
        unify (List.nth checked_types 0) TStr;
        unify (List.nth checked_types 1) TInt;
        ( TResult (TNamed ("std_net_socket::Socket", []), TStr),
          Ast.Call (Ast.Variable "__tcp_connect_public", checked_arguments) )
    | "__tcp_listen" ->
        assert_primitive_module ~allowed:"std_net" name "tcp_listen";
        check_arity "__tcp_listen" 2 arguments;
        unify (List.nth checked_types 0) TStr;
        unify (List.nth checked_types 1) TInt;
        ( TResult (TNamed ("std_net_socket::Socket", []), TStr),
          Ast.Call (Ast.Variable "__tcp_listen", checked_arguments) )
    | "__tcp_accept" ->
        assert_primitive_module ~allowed:"std_net" name "tcp_accept";
        let type_ = one "__tcp_accept" in
        unify type_ (TNamed ("std_net_socket::Socket", []));
        ( TResult (TNamed ("std_net_socket::Socket", []), TStr),
          Ast.Call (Ast.Variable "__tcp_accept", checked_arguments) )
    | "__tcp_send" ->
        assert_primitive_module ~allowed:"std_net" name "tcp_send";
        check_arity "__tcp_send" 2 arguments;
        unify (List.nth checked_types 0) (TNamed ("std_net_socket::Socket", []));
        unify (List.nth checked_types 1) TStr;
        ( TResult (TInt, TStr),
          Ast.Call (Ast.Variable "__tcp_send", checked_arguments) )
    | "__tcp_recv" ->
        assert_primitive_module ~allowed:"std_net" name "tcp_recv";
        check_arity "__tcp_recv" 2 arguments;
        unify (List.nth checked_types 0) (TNamed ("std_net_socket::Socket", []));
        unify (List.nth checked_types 1) TInt;
        ( TResult (TStr, TStr),
          Ast.Call (Ast.Variable "__tcp_recv", checked_arguments) )
    | "__tcp_close" ->
        assert_primitive_module ~allowed:"std_net" name "tcp_close";
        let type_ = one "__tcp_close" in
        unify type_ (TNamed ("std_net_socket::Socket", []));
        ( TResult (TUnit, TStr),
          Ast.Call (Ast.Variable "__tcp_close", checked_arguments) )
    | "__tcp_local_port" ->
        assert_primitive_module ~allowed:"std_net" name "tcp_local_port";
        let type_ = one "__tcp_local_port" in
        unify type_ (TNamed ("std_net_socket::Socket", []));
        ( TResult (TInt, TStr),
          Ast.Call (Ast.Variable "__tcp_local_port", checked_arguments) )
    | "__udp_bind" ->
        assert_primitive_module ~allowed:"std_net" name "udp_bind";
        let type_ = one "__udp_bind" in
        unify type_ TInt;
        ( TResult (TNamed ("std_net_socket::Socket", []), TStr),
          Ast.Call (Ast.Variable "__udp_bind", checked_arguments) )
    | "__udp_send_to" ->
        assert_primitive_module ~allowed:"std_net" name "udp_send_to";
        check_arity "__udp_send_to" 4 arguments;
        unify (List.nth checked_types 0) (TNamed ("std_net_socket::Socket", []));
        unify (List.nth checked_types 1) TStr;
        unify (List.nth checked_types 2) TInt;
        unify (List.nth checked_types 3) TStr;
        ( TResult (TInt, TStr),
          Ast.Call (Ast.Variable "__udp_send_to", checked_arguments) )
    | "__udp_recv_from" ->
        assert_primitive_module ~allowed:"std_net" name "udp_recv_from";
        check_arity "__udp_recv_from" 2 arguments;
        unify (List.nth checked_types 0) (TNamed ("std_net_socket::Socket", []));
        unify (List.nth checked_types 1) TInt;
        ( TResult (TTuple [ TStr; TStr; TInt ], TStr),
          Ast.Call (Ast.Variable "__udp_recv_from", checked_arguments) )
    | "__udp_close" ->
        assert_primitive_module ~allowed:"std_net" name "udp_close";
        let type_ = one "__udp_close" in
        unify type_ (TNamed ("std_net_socket::Socket", []));
        ( TResult (TUnit, TStr),
          Ast.Call (Ast.Variable "__udp_close", checked_arguments) )
    | "__poll_readable" ->
        assert_primitive_module ~allowed:"std_net" name "poll_readable";
        check_arity "__poll_readable" 2 arguments;
        unify (List.nth checked_types 0)
          (TList (TNamed ("std_net_socket::Socket", [])));
        unify (List.nth checked_types 1) TInt;
        ( TResult (TList (TNamed ("std_net_socket::Socket", [])), TStr),
          Ast.Call (Ast.Variable "__poll_readable", checked_arguments) )
    | "__set_sock_timeout" ->
        assert_primitive_module ~allowed:"std_net" name "set_timeout";
        check_arity "__set_sock_timeout" 2 arguments;
        unify (List.nth checked_types 0) (TNamed ("std_net_socket::Socket", []));
        unify (List.nth checked_types 1) TInt;
        ( TResult (TUnit, TStr),
          Ast.Call (Ast.Variable "__set_sock_timeout", checked_arguments) )
    | "__tls_connect_verified" ->
        assert_primitive_module ~allowed:"std_net" name "tls_connect_verified";
        check_arity "__tls_connect_verified" 2 arguments;
        unify (List.nth checked_types 0) TStr;
        unify (List.nth checked_types 1) TInt;
        ( TResult (TNamed ("std_net_tls::TlsSocket", []), TStr),
          Ast.Call (Ast.Variable "__tls_connect_verified", checked_arguments) )
    | "__tls_send" ->
        assert_primitive_module ~allowed:"std_net" name "tls_send";
        check_arity "__tls_send" 2 arguments;
        unify (List.nth checked_types 0) (TNamed ("std_net_tls::TlsSocket", []));
        unify (List.nth checked_types 1) TStr;
        ( TResult (TInt, TStr),
          Ast.Call (Ast.Variable "__tls_send", checked_arguments) )
    | "__tls_recv" ->
        assert_primitive_module ~allowed:"std_net" name "tls_recv";
        check_arity "__tls_recv" 2 arguments;
        unify (List.nth checked_types 0) (TNamed ("std_net_tls::TlsSocket", []));
        unify (List.nth checked_types 1) TInt;
        ( TResult (TStr, TStr),
          Ast.Call (Ast.Variable "__tls_recv", checked_arguments) )
    | "__tls_close" ->
        assert_primitive_module ~allowed:"std_net" name "tls_close";
        let type_ = one "__tls_close" in
        unify type_ (TNamed ("std_net_tls::TlsSocket", []));
        ( TResult (TUnit, TStr),
          Ast.Call (Ast.Variable "__tls_close", checked_arguments) )
    | "__tls_listener_close" ->
        assert_primitive_module ~allowed:"std_net" name "tls_listener_close";
        let type_ = one "__tls_listener_close" in
        unify type_ (TNamed ("std_net_tls::TlsListener", []));
        ( TResult (TUnit, TStr),
          Ast.Call (Ast.Variable "__tls_listener_close", checked_arguments) )
    | "__tls_listen" ->
        assert_primitive_module ~allowed:"std_net" name "tls_listen";
        check_arity "__tls_listen" 3 arguments;
        unify (List.nth checked_types 0) TInt;
        unify (List.nth checked_types 1) TStr;
        unify (List.nth checked_types 2) TStr;
        ( TResult (TNamed ("std_net_tls::TlsListener", []), TStr),
          Ast.Call (Ast.Variable "__tls_listen", checked_arguments) )
    | "__tls_accept" ->
        assert_primitive_module ~allowed:"std_net" name "tls_accept";
        let type_ = one "__tls_accept" in
        unify type_ (TNamed ("std_net_tls::TlsListener", []));
        ( TResult (TNamed ("std_net_tls::TlsSocket", []), TStr),
          Ast.Call (Ast.Variable "__tls_accept", checked_arguments) )
    | "__sha256" ->
        assert_primitive_module ~allowed:"std_crypto" name "sha256";
        let type_ = one "__sha256" in
        unify type_ TStr;
        (TStr, Ast.Call (Ast.Variable "__sha256", checked_arguments))
    | "__hmac_sha256" ->
        assert_primitive_module ~allowed:"std_crypto" name "hmac_sha256";
        check_arity "__hmac_sha256" 2 arguments;
        unify (List.nth checked_types 0) TStr;
        unify (List.nth checked_types 1) TStr;
        (TStr, Ast.Call (Ast.Variable "__hmac_sha256", checked_arguments))
    | "__pbkdf2_sha256" ->
        assert_primitive_module ~allowed:"std_crypto" name "pbkdf2_sha256";
        check_arity "__pbkdf2_sha256" 4 arguments;
        unify (List.nth checked_types 0) TStr;
        unify (List.nth checked_types 1) TStr;
        unify (List.nth checked_types 2) TInt;
        unify (List.nth checked_types 3) TInt;
        ( TResult (TStr, TStr),
          Ast.Call (Ast.Variable "__pbkdf2_sha256", checked_arguments) )
    | "__random_bytes" ->
        assert_primitive_module ~allowed:"std_crypto" name "random_bytes";
        let type_ = one "__random_bytes" in
        unify type_ TInt;
        ( TResult (TStr, TStr),
          Ast.Call (Ast.Variable "__random_bytes", checked_arguments) )
    | "__secret_wrap" ->
        assert_primitive_module ~allowed:"std_security" name "secret";
        let type_ = one "__secret_wrap" in
        ( TNamed ("Secret", [ Check_types.strip_labels type_ ]),
          Ast.Call (Ast.Variable "__secret_wrap", checked_arguments) )
    | "__untrusted_wrap" ->
        assert_primitive_module ~allowed:"std_security" name "untrusted";
        let type_ = one "__untrusted_wrap" in
        ( TNamed ("Untrusted", [ Check_types.strip_labels type_ ]),
          Ast.Call (Ast.Variable "__untrusted_wrap", checked_arguments) )
    | "__tenant_wrap" ->
        assert_primitive_module ~allowed:"std_security" name "tenant_scoped";
        let type_ = one "__tenant_wrap" in
        ( TNamed ("TenantScoped", [ Check_types.strip_labels type_ ]),
          Ast.Call (Ast.Variable "__tenant_wrap", checked_arguments) )
    | "__scoped_wrap" ->
        assert_primitive_module ~allowed:"std_security" name "tenant_scoped_for";
        check_arity "__scoped_wrap" 2 arguments;
        let tenant_type = List.nth checked_types 0 in
        let value_type = List.nth checked_types 1 in
        ( TNamed ("Scoped", [ tenant_type; Check_types.strip_labels value_type ]),
          Ast.Call (Ast.Variable "__scoped_wrap", checked_arguments) )
    | "__trusted_wrap" ->
        assert_primitive_module ~allowed:"std_security" name "trusted";
        let type_ = one "__trusted_wrap" in
        ( TNamed ("Trusted", [ Check_types.strip_labels type_ ]),
          Ast.Call (Ast.Variable "__trusted_wrap", checked_arguments) )
    | "__html_escape" ->
        assert_primitive_module ~allowed:"std_html" name "escape_html";
        let type_ = one "__html_escape" in
        unify type_ TStr;
        ( TNamed ("SafeHtml", []),
          Ast.Call (Ast.Variable "__html_escape", checked_arguments) )
    | "__tenant_id" ->
        assert_primitive_module ~allowed:"std_security" name "tenant_id";
        let type_ = one "__tenant_id" in
        unify type_ TStr;
        ( TNamed ("TenantId", []),
          Ast.Call (Ast.Variable "__tenant_id", checked_arguments) )
    | "__has_grant" ->
        assert_primitive_module ~allowed:"std_security" name "has_grant";
        check_arity "__has_grant" 2 arguments;
        unify (List.nth checked_types 0) TStr;
        unify (List.nth checked_types 1) TStr;
        (TBool, Ast.Call (Ast.Variable "__has_grant", checked_arguments))
    | "__secure_eq" ->
        assert_primitive_module ~allowed:"std_crypto" name "secure_eq";
        check_arity "__secure_eq" 2 arguments;
        unify (List.nth checked_types 0) TStr;
        unify (List.nth checked_types 1) TStr;
        (TBool, Ast.Call (Ast.Variable "__secure_eq", checked_arguments))
    | "__tenant_id_text" ->
        assert_primitive_module ~allowed:"std_security" name "tenant_same";
        let type_ = one "__tenant_id_text" in
        unify type_ (TNamed ("TenantId", []));
        (TStr, Ast.Call (Ast.Variable "__tenant_id_text", checked_arguments))
    | "__sql_template" ->
        assert_primitive_module ~allowed:"std_sql" name "prepare";
        let type_ = one "__sql_template" in
        unify type_ TStr;
        ( TResult (TNamed ("TrustedSqlString", []), TStr),
          Ast.Call (Ast.Variable "__sql_template", checked_arguments) )
    | "__shell_command" ->
        assert_primitive_module ~allowed:"std_process" name "command";
        check_arity "__shell_command" 2 arguments;
        unify (List.nth checked_types 0) TStr;
        unify (List.nth checked_types 1) (TList TStr);
        ( TResult (TNamed ("ShellCommand", []), TStr),
          Ast.Call (Ast.Variable "__shell_command", checked_arguments) )
    | "__shell_command_with_cwd" ->
        assert_primitive_module ~allowed:"std_process" name "command_with_cwd";
        check_arity "__shell_command_with_cwd" 3 arguments;
        unify (List.nth checked_types 0) TStr;
        unify (List.nth checked_types 1) (TList TStr);
        unify (List.nth checked_types 2) TStr;
        ( TResult (TNamed ("ShellCommand", []), TStr),
          Ast.Call (Ast.Variable "__shell_command_with_cwd", checked_arguments)
        )
    | "__shell_command_with_env" ->
        assert_primitive_module ~allowed:"std_process" name "command_with_env";
        check_arity "__shell_command_with_env" 3 arguments;
        unify (List.nth checked_types 0) TStr;
        unify (List.nth checked_types 1) (TList TStr);
        unify (List.nth checked_types 2) (TList (TTuple [ TStr; TStr ]));
        ( TResult (TNamed ("ShellCommand", []), TStr),
          Ast.Call (Ast.Variable "__shell_command_with_env", checked_arguments)
        )
    | "__exec_argv" ->
        assert_primitive_module ~allowed:"std_process" name "run";
        let type_ = one "__exec_argv" in
        unify type_ (TNamed ("ShellCommand", []));
        ( TResult (TInt, TStr),
          Ast.Call (Ast.Variable "__exec_argv", checked_arguments) )
    | "__exec_argv_capture" ->
        assert_primitive_module ~allowed:"std_process" name "run_capture";
        let type_ = one "__exec_argv_capture" in
        unify type_ (TNamed ("ShellCommand", []));
        ( TResult (TTuple [ TInt; TStr ], TStr),
          Ast.Call (Ast.Variable "__exec_argv_capture", checked_arguments) )
    | "__trust_url" ->
        assert_primitive_module ~allowed:"std_net" name "trust_url";
        check_arity "__trust_url" 4 arguments;
        unify (List.nth checked_types 0) TStr;
        unify (List.nth checked_types 1) TInt;
        unify (List.nth checked_types 2) TStr;
        unify (List.nth checked_types 3) (TList TStr);
        ( TResult (TNamed ("UrlTrusted", []), TStr),
          Ast.Call (Ast.Variable "__trust_url", checked_arguments) )
    | "__url_trusted_text" ->
        assert_primitive_module ~allowed:"std_net" name "http_get_trusted";
        let type_ = one "__url_trusted_text" in
        unify type_ (TNamed ("UrlTrusted", []));
        (TStr, Ast.Call (Ast.Variable "__url_trusted_text", checked_arguments))
    | "__file_path_safe" ->
        assert_primitive_module ~allowed:"std_path" name "confine";
        check_arity "__file_path_safe" 2 arguments;
        unify (List.nth checked_types 0) TStr;
        unify (List.nth checked_types 1) TStr;
        ( TResult (TNamed ("FilePathSafe", []), TStr),
          Ast.Call (Ast.Variable "__file_path_safe", checked_arguments) )
    | "__file_path_text" ->
        assert_primitive_module ~allowed:"std_fs" name "read_file_safe";
        let type_ = one "__file_path_text" in
        unify type_ (TNamed ("FilePathSafe", []));
        (TStr, Ast.Call (Ast.Variable "__file_path_text", checked_arguments))
    | "__chacha20_poly1305_encrypt" ->
        assert_primitive_module ~allowed:"std_crypto" name "encrypt_with_nonce";
        check_arity "__chacha20_poly1305_encrypt" 4 arguments;
        unify (List.nth checked_types 0) TStr;
        unify (List.nth checked_types 1) TStr;
        unify (List.nth checked_types 2) TStr;
        unify (List.nth checked_types 3) TStr;
        ( TResult (TStr, TStr),
          Ast.Call
            (Ast.Variable "__chacha20_poly1305_encrypt", checked_arguments) )
    | "__chacha20_poly1305_decrypt" ->
        assert_primitive_module ~allowed:"std_crypto" name "decrypt_with_nonce";
        check_arity "__chacha20_poly1305_decrypt" 4 arguments;
        unify (List.nth checked_types 0) TStr;
        unify (List.nth checked_types 1) TStr;
        unify (List.nth checked_types 2) TStr;
        unify (List.nth checked_types 3) TStr;
        ( TResult (TStr, TStr),
          Ast.Call
            (Ast.Variable "__chacha20_poly1305_decrypt", checked_arguments) )
    | "__read_line" ->
        assert_std_io_primitive name "read_line";
        check_arity "__read_line" 0 arguments;
        (TOption TStr, Ast.Call (Ast.Variable "__read_line", checked_arguments))
    | "__read_all" ->
        assert_std_io_primitive name "read_all";
        check_arity "__read_all" 0 arguments;
        (TStr, Ast.Call (Ast.Variable "__read_all", checked_arguments))
    | "__try_parse_int" ->
        assert_primitive_module ~allowed:"std_string" name "try_parse_int";
        let type_ = one "__try_parse_int" in
        unify type_ TStr;
        ( TOption TInt,
          Ast.Call (Ast.Variable "__try_parse_int", checked_arguments) )
    | "__try_parse_float" ->
        assert_primitive_module ~allowed:"std_string" name "try_parse_float";
        let type_ = one "__try_parse_float" in
        unify type_ TStr;
        ( TOption TFloat,
          Ast.Call (Ast.Variable "__try_parse_float", checked_arguments) )
    | "__builder_new" ->
        assert_primitive_module ~allowed:"std_string" name "new_builder";
        check_arity "__builder_new" 0 arguments;
        ( TNamed ("std_string_builder::StringBuilder", []),
          Ast.Call (Ast.Variable "__builder_new", checked_arguments) )
    | "__builder_push" ->
        assert_primitive_module ~allowed:"std_string" name "builder_push";
        check_arity "__builder_push" 2 arguments;
        unify (List.nth checked_types 0)
          (TNamed ("std_string_builder::StringBuilder", []));
        unify (List.nth checked_types 1) TStr;
        (TUnit, Ast.Call (Ast.Variable "__builder_push", checked_arguments))
    | "__builder_build" ->
        assert_primitive_module ~allowed:"std_string" name "builder_build";
        let type_ = one "__builder_build" in
        unify type_ (TNamed ("std_string_builder::StringBuilder", []));
        (TStr, Ast.Call (Ast.Variable "__builder_build", checked_arguments))
    | "__builder_len" ->
        assert_primitive_module ~allowed:"std_string" name "builder_len";
        let type_ = one "__builder_len" in
        unify type_ (TNamed ("std_string_builder::StringBuilder", []));
        (TInt, Ast.Call (Ast.Variable "__builder_len", checked_arguments))
    | "__wipe_buffer" ->
        assert_primitive_module ~allowed:"std_crypto" name "wipe_text";
        let type_ = one "__wipe_buffer" in
        (match prune type_ with
        | TStr | TBytes -> ()
        | other ->
            fail ~code:"E_TYPE_MISMATCH"
              ~message:
                ("wipe requires str or bytes operand, got " ^ type_name other)
              ());
        (TUnit, Ast.Call (Ast.Variable "__wipe_buffer", checked_arguments))
    | "__ed25519_public" ->
        assert_primitive_module ~allowed:"std_crypto" name "ed25519_public";
        let type_ = one "__ed25519_public" in
        unify type_ TStr;
        ( TResult (TStr, TStr),
          Ast.Call (Ast.Variable "__ed25519_public", checked_arguments) )
    | "__ed25519_sign" ->
        assert_primitive_module ~allowed:"std_crypto" name "ed25519_sign";
        check_arity "__ed25519_sign" 2 arguments;
        unify (List.nth checked_types 0) TStr;
        unify (List.nth checked_types 1) TStr;
        ( TResult (TStr, TStr),
          Ast.Call (Ast.Variable "__ed25519_sign", checked_arguments) )
    | "__ed25519_verify" ->
        assert_primitive_module ~allowed:"std_crypto" name "ed25519_verify";
        check_arity "__ed25519_verify" 3 arguments;
        unify (List.nth checked_types 0) TStr;
        unify (List.nth checked_types 1) TStr;
        unify (List.nth checked_types 2) TStr;
        (TBool, Ast.Call (Ast.Variable "__ed25519_verify", checked_arguments))
    | "__x25519_public" ->
        assert_primitive_module ~allowed:"std_crypto" name "x25519_public";
        let type_ = one "__x25519_public" in
        unify type_ TStr;
        ( TResult (TStr, TStr),
          Ast.Call (Ast.Variable "__x25519_public", checked_arguments) )
    | "__x25519_shared" ->
        assert_primitive_module ~allowed:"std_crypto" name "x25519_shared";
        check_arity "__x25519_shared" 2 arguments;
        unify (List.nth checked_types 0) TStr;
        unify (List.nth checked_types 1) TStr;
        ( TResult (TStr, TStr),
          Ast.Call (Ast.Variable "__x25519_shared", checked_arguments) )
    | "__argon2id" ->
        assert_primitive_module ~allowed:"std_crypto" name "argon2id";
        check_arity "__argon2id" 5 arguments;
        unify (List.nth checked_types 0) TStr;
        unify (List.nth checked_types 1) TStr;
        unify (List.nth checked_types 2) TInt;
        unify (List.nth checked_types 3) TInt;
        unify (List.nth checked_types 4) TInt;
        ( TResult (TStr, TStr),
          Ast.Call (Ast.Variable "__argon2id", checked_arguments) )
    | "__sql_exec" ->
        assert_primitive_module ~allowed:"std_sql" name "execute";
        check_arity "__sql_exec" 3 arguments;
        unify (List.nth checked_types 0) TStr;
        unify (List.nth checked_types 1) (TNamed ("TrustedSqlString", []));
        unify (List.nth checked_types 2) (TList TStr);
        ( TResult (TInt, TStr),
          Ast.Call (Ast.Variable "__sql_exec", checked_arguments) )
    | "__sql_exec_typed" ->
        assert_primitive_module ~allowed:"std_sql" name "execute_typed";
        check_arity "__sql_exec_typed" 3 arguments;
        unify (List.nth checked_types 0) TStr;
        unify (List.nth checked_types 1) (TNamed ("TrustedSqlString", []));
        unify (List.nth checked_types 2)
          (TList (TNamed ("std_sql::SqlParam", [])));
        ( TResult (TInt, TStr),
          Ast.Call (Ast.Variable "__sql_exec_typed", checked_arguments) )
    | "__sql_query" ->
        assert_primitive_module ~allowed:"std_sql" name "query";
        check_arity "__sql_query" 3 arguments;
        unify (List.nth checked_types 0) TStr;
        unify (List.nth checked_types 1) (TNamed ("TrustedSqlString", []));
        unify (List.nth checked_types 2) (TList TStr);
        ( TResult (TList (TList TStr), TStr),
          Ast.Call (Ast.Variable "__sql_query", checked_arguments) )
    | "__sql_query_typed" ->
        assert_primitive_module ~allowed:"std_sql" name "query_typed";
        check_arity "__sql_query_typed" 3 arguments;
        unify (List.nth checked_types 0) TStr;
        unify (List.nth checked_types 1) (TNamed ("TrustedSqlString", []));
        unify (List.nth checked_types 2)
          (TList (TNamed ("std_sql::SqlParam", [])));
        ( TResult (TList (TList TStr), TStr),
          Ast.Call (Ast.Variable "__sql_query_typed", checked_arguments) )
    | "__sha256_new" ->
        assert_primitive_module ~allowed:"std_crypto" name "sha256_new";
        check_arity "__sha256_new" 0 arguments;
        ( TResult (TNamed ("std_crypto_hash::Sha256Ctx", []), TStr),
          Ast.Call (Ast.Variable "__sha256_new", checked_arguments) )
    | "__sha256_update" ->
        assert_primitive_module ~allowed:"std_crypto" name "sha256_update";
        check_arity "__sha256_update" 2 arguments;
        unify (List.nth checked_types 0)
          (TNamed ("std_crypto_hash::Sha256Ctx", []));
        unify (List.nth checked_types 1) TStr;
        ( TResult (TUnit, TStr),
          Ast.Call (Ast.Variable "__sha256_update", checked_arguments) )
    | "__sha256_final" ->
        assert_primitive_module ~allowed:"std_crypto" name "sha256_final";
        let type_ = one "__sha256_final" in
        unify type_ (TNamed ("std_crypto_hash::Sha256Ctx", []));
        ( TResult (TStr, TStr),
          Ast.Call (Ast.Variable "__sha256_final", checked_arguments) )
    | "__aead_enc_new" ->
        assert_primitive_module ~allowed:"std_crypto" name "aead_encrypt_new";
        check_arity "__aead_enc_new" 3 arguments;
        unify (List.nth checked_types 0) TStr;
        unify (List.nth checked_types 1) TStr;
        unify (List.nth checked_types 2) TStr;
        ( TResult (TNamed ("std_crypto_aead::AeadStream", []), TStr),
          Ast.Call (Ast.Variable "__aead_enc_new", checked_arguments) )
    | "__aead_dec_new" ->
        assert_primitive_module ~allowed:"std_crypto" name "aead_decrypt_new";
        check_arity "__aead_dec_new" 3 arguments;
        unify (List.nth checked_types 0) TStr;
        unify (List.nth checked_types 1) TStr;
        unify (List.nth checked_types 2) TStr;
        ( TResult (TNamed ("std_crypto_aead::AeadStream", []), TStr),
          Ast.Call (Ast.Variable "__aead_dec_new", checked_arguments) )
    | "__aead_stream_update" ->
        assert_primitive_module ~allowed:"std_crypto" name "aead_update";
        check_arity "__aead_stream_update" 2 arguments;
        unify (List.nth checked_types 0)
          (TNamed ("std_crypto_aead::AeadStream", []));
        unify (List.nth checked_types 1) TStr;
        ( TResult (TStr, TStr),
          Ast.Call (Ast.Variable "__aead_stream_update", checked_arguments) )
    | "__aead_enc_final" ->
        assert_primitive_module ~allowed:"std_crypto" name "aead_encrypt_final";
        let type_ = one "__aead_enc_final" in
        unify type_ (TNamed ("std_crypto_aead::AeadStream", []));
        ( TResult (TStr, TStr),
          Ast.Call (Ast.Variable "__aead_enc_final", checked_arguments) )
    | "__aead_dec_final" ->
        assert_primitive_module ~allowed:"std_crypto" name "aead_decrypt_final";
        check_arity "__aead_dec_final" 2 arguments;
        unify (List.nth checked_types 0)
          (TNamed ("std_crypto_aead::AeadStream", []));
        unify (List.nth checked_types 1) TStr;
        ( TResult (TUnit, TStr),
          Ast.Call (Ast.Variable "__aead_dec_final", checked_arguments) )
    | _ ->
        fail ~code:"E_TYPE_UNKNOWN"
          ~message:("unknown name `" ^ name ^ "`")
          ~hints:[ "check spelling, scope, imports, and #[expose]" ]
          ()
end
