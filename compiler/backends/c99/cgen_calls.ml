(* MIR call emission (direct, named and indirect/trait-dispatch calls
   plus dictionary rendering) as a service functor over the emission
   context, following Cgen_patterns.Make / Cgen_exceptions.Make and
   Cgen_driver.Make: general MIR expression emission is injected
   through the S module type and installed via a reference cell in
   the host module (cgen.ml), breaking the mutually recursive
   generation cluster without duplicating context plumbing. *)

module type S = sig
  val gen_mir_expression : Cgen_context.t -> Mir_types.mir_expression -> string
  val literal_string : Cgen_emitter.emitter -> string -> string
end

module Make (S : S) = struct
  open Cgen_emitter
  open Cgen_mono

  let rec gen_mir_named_call (ctx : Cgen_context.t) name
      (arguments : Mir_types.mir_argument list) =
    let render_plain_argument (argument : Mir_types.mir_argument) =
      S.gen_mir_expression ctx argument.value
    in
    let render_dictionary_argument (argument : Mir_types.mir_argument) =
      match argument.value.node with
      | Mir_types.Variable dict_name -> local_value dict_name
      | Mir_types.Literal (Ast.StringLiteral key) ->
          render_dictionary_from_key ctx key
      | _ -> render_plain_argument argument
    in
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
    let rendered_arguments =
      let checked_kind_dispatch =
        String.starts_with ~prefix:"__trait_dispatch_Ordered_" name
        || String.starts_with ~prefix:"__trait_dispatch_Eq_" name
        || String.starts_with ~prefix:"__trait_dispatch_Num_" name
        || String.starts_with ~prefix:"__trait_dispatch_Show_" name
        || String.starts_with ~prefix:"__trait_dispatch_Clone_" name
      in
      if name = "__ref" || name = "__ref_mut" then
        (* The lifetime string argument is phantom at runtime.
           References alias the referent's cell (pia_ref_cell), so
           whole-value writes through the ref reach the original
           variable: pass the cell itself for locals and parameters
           and the address for module globals, or the address of a
           rendered temporary for non-variable arguments. *)
        match arguments with
        | first :: _ ->
            [
              (match first.Mir_types.value.node with
              | Mir_types.Variable var_name ->
                  if String.contains var_name ':' then "&" ^ value_name var_name
                  else local_name var_name
              | _ -> "&" ^ render_plain_argument first);
            ]
        | [] -> []
      else if checked_kind_dispatch then
        let explicit_count = List.length arguments - 1 in
        let explicit = take explicit_count arguments in
        let dictionary = drop explicit_count arguments in
        List.map render_plain_argument explicit
        @ List.map render_dictionary_argument dictionary
      else
        let func =
          match find_in ctx.registry.Check_registry.functions name with
          | Some func -> Some func
          | None ->
              find_in ctx.registry.Check_registry.functions
                (constructor_key ctx.current_module name)
        in
        (* Trait dispatch callees are not registered functions: recover
           (explicit, dictionary) counts from the trait method matching
           this dispatch name so trailing dictionary arguments (receiver
           dictionary plus method-constraint dictionaries) are rendered
           through render_dictionary_argument like regular calls. *)
        let dispatch_info =
          if
            func <> None
            || not (String.starts_with ~prefix:"__trait_dispatch_" name)
          then None
          else
            let found = ref None in
            Hashtbl.iter
              (fun trait_key (trait : Check_registry.trait_info) ->
                List.iter
                  (fun (trait_method : Check_registry.trait_method_info) ->
                    let candidate_arg_sets =
                      []
                      @ List.concat_map
                          (fun impl ->
                            [ impl.Check_registry.impl_trait_type_args ])
                          (match
                             Hashtbl.find_opt ctx.registry.trait_impls trait_key
                           with
                          | Some impls -> impls
                          | None -> [])
                    in
                    List.iter
                      (fun type_args ->
                        if
                          Check_traits.trait_dispatch_name ~type_args trait_key
                            trait_method.trait_method_name
                          = name
                        then
                          let user_count =
                            List.fold_left
                              (fun acc (param, constraints) ->
                                List.fold_left
                                  (fun acc cname ->
                                    if
                                      List.mem cname
                                        Check_traits.known_type_constraints
                                    then acc
                                    else
                                      let arg_tys =
                                        match
                                          List.find_opt
                                            (fun (p, n, _) ->
                                              p = param && n = cname)
                                            trait_method
                                              .trait_method_type_constraint_args
                                        with
                                        | Some (_, _, tys) -> tys
                                        | None -> []
                                      in
                                      if
                                        List.exists
                                          Check_traits
                                          .trait_dictionary_type_has_vars
                                          arg_tys
                                      then acc + 1
                                      else acc)
                                  acc constraints)
                              0 trait_method.trait_method_type_constraints
                          in
                          let kind_count =
                            List.fold_left
                              (fun acc (_, constraints) ->
                                acc
                                + List.length
                                    (List.filter
                                       (fun cname ->
                                         List.mem cname
                                           Check_traits.known_type_constraints)
                                       constraints))
                              0 trait_method.trait_method_type_constraints
                          in
                          let receiver_count =
                            if
                              List.exists
                                Check_traits.trait_dictionary_type_has_vars
                                type_args
                              || Check_traits.impl_group_competes ctx.registry
                                   trait_key trait_method.trait_method_name
                                   (Check_traits.rendered_type_args type_args)
                            then 1
                            else 0
                          in
                          found :=
                            Some
                              ( List.length trait_method.trait_method_params,
                                receiver_count + user_count + kind_count ))
                      candidate_arg_sets)
                  trait.trait_methods)
              ctx.registry.traits;
            !found
        in
        match (func, dispatch_info) with
        | None, Some (explicit_count, dictionary_count)
          when dictionary_count > 0
               && List.length arguments = explicit_count + dictionary_count ->
            let explicit = take explicit_count arguments in
            let dictionary = drop explicit_count arguments in
            List.map render_plain_argument explicit
            @ List.map render_dictionary_argument dictionary
        | _, _ -> (
            match func with
            | Some func ->
                let explicit_count = List.length func.func_params in
                let dictionary_count =
                  List.length
                    (Check_traits.trait_dictionary_requirements ctx.registry
                       func)
                in
                let supplied_count = List.length arguments in
                if
                  dictionary_count > 0
                  && supplied_count = explicit_count + dictionary_count
                then
                  let explicit = take explicit_count arguments in
                  let dictionary = drop explicit_count arguments in
                  List.map render_plain_argument explicit
                  @ List.map render_dictionary_argument dictionary
                else List.map render_plain_argument arguments
            | None -> List.map render_plain_argument arguments)
    in
    emit_named_call_result ctx name rendered_arguments

  and gen_mir_call (ctx : Cgen_context.t) (callee : Mir_types.mir_expression)
      (arguments : Mir_types.mir_argument list) =
    match callee.node with
    | Mir_types.Constructor name ->
        let key = constructor_key ctx.current_module name in
        let argument_names =
          List.map
            (fun (argument : Mir_types.mir_argument) ->
              S.gen_mir_expression ctx argument.value)
            arguments
        in
        let result = temp ctx.emitter "call" in
        if key = "Some" then (
          let array = temp ctx.emitter "args" in
          emitf ctx.emitter "PValue %s[1] = { %s };" array
            (List.hd argument_names);
          emitf ctx.emitter "PValue %s = pia_enum_new(\"Some\", 1, %s);" result
            array)
        else if key = "None" then
          emitf ctx.emitter "PValue %s = pia_enum_new(\"None\", 0, NULL);"
            result
        else if key = "Ok" then (
          let array = temp ctx.emitter "args" in
          emitf ctx.emitter "PValue %s[1] = { %s };" array
            (List.hd argument_names);
          emitf ctx.emitter "PValue %s = pia_enum_new(\"Ok\", 1, %s);" result
            array)
        else if key = "Err" then (
          let array = temp ctx.emitter "args" in
          emitf ctx.emitter "PValue %s[1] = { %s };" array
            (List.hd argument_names);
          emitf ctx.emitter "PValue %s = pia_enum_new(\"Err\", 1, %s);" result
            array)
        else
          emitf ctx.emitter "PValue %s = %s(%s);" result (constructor_name key)
            (String.concat ", " argument_names);
        result
    | Mir_types.Variable name -> gen_mir_named_call ctx name arguments
    | _ -> gen_mir_indirect_call ctx callee arguments

  and gen_mir_indirect_call (ctx : Cgen_context.t)
      (callee : Mir_types.mir_expression)
      (arguments : Mir_types.mir_argument list) =
    let callee_name = S.gen_mir_expression ctx callee in
    let render_plain_argument (argument : Mir_types.mir_argument) =
      S.gen_mir_expression ctx argument.value
    in
    let render_dictionary_value (value : Mir_types.mir_expression) =
      match value.node with
      | Mir_types.Variable dict_name -> local_value dict_name
      | Mir_types.Literal (Ast.StringLiteral key) ->
          let result = temp ctx.emitter "dictionary" in
          emitf ctx.emitter "PValue %s = pia_dictionary_from_dispatch_name(%s);"
            result (c_string key);
          result
      | _ -> S.gen_mir_expression ctx value
    in
    let render_argument (argument : Mir_types.mir_argument) =
      if argument.name = Some "__pia_dictionary" then
        render_dictionary_value argument.value
      else render_plain_argument argument
    in
    let argument_names = List.map render_argument arguments in
    let result = temp ctx.emitter "indirect_call" in
    let count = List.length argument_names in
    (if count = 0 then
       emitf ctx.emitter "PValue %s = pia_indirect_call(%s, NULL);" result
         callee_name
     else
       let array = temp ctx.emitter "args" in
       emitf ctx.emitter "PValue %s[%d] = { %s };" array count
         (String.concat ", " argument_names);
       emitf ctx.emitter "PValue %s = pia_indirect_call(%s, %s);" result
         callee_name array);
    result

  and render_dictionary_from_key (ctx : Cgen_context.t) key =
    (* Keys may carry a "|<impl_type_key>" suffix selecting one
       impl among competing implementations sharing a dispatch
       name (specialization). *)
    let key, key_suffix =
      match String.rindex_opt key '|' with
      | Some index ->
          ( String.sub key 0 index,
            Some (String.sub key (index + 1) (String.length key - index - 1)) )
      | None -> (key, None)
    in
    let result = temp ctx.emitter "dictionary" in
    emitf ctx.emitter "PValue %s = pia_dictionary_from_dispatch_name(%s);"
      result (c_string key);
    let matching =
      Hashtbl.fold
        (fun trait_key impls accumulated ->
          if accumulated <> None then accumulated
          else
            let methods =
              match find_in ctx.registry.Check_registry.traits trait_key with
              | Some trait ->
                  List.map
                    (fun trait_method ->
                      trait_method.Check_registry.trait_method_name)
                    trait.trait_methods
              | None -> []
            in
            List.find_opt
              (fun impl ->
                (match key_suffix with
                | None -> true
                | Some suffix -> impl.Check_registry.impl_type_key = suffix)
                && List.exists
                     (fun method_name ->
                       Check_traits.trait_dispatch_name
                         ~type_args:impl.Check_registry.impl_trait_type_args
                         trait_key method_name
                       = key)
                     methods)
              impls
            |> Option.map (fun impl -> (trait_key, impl)))
        ctx.registry.Check_registry.trait_impls None
    in
    (match matching with
    | None -> ()
    | Some (trait_key, impl) ->
        emitf ctx.emitter "pia_dictionary_set_key(%s, %s);" result
          (c_string impl.Check_registry.impl_type_key);
        let methods =
          match find_in ctx.registry.Check_registry.traits trait_key with
          | Some trait ->
              List.map
                (fun trait_method ->
                  trait_method.Check_registry.trait_method_name)
                trait.trait_methods
          | None -> []
        in
        List.iter
          (fun method_name ->
            let target =
              Check_traits.trait_dispatch_name
                ~type_args:impl.Check_registry.impl_trait_type_args trait_key
                method_name
            in
            emitf ctx.emitter "pia_dictionary_add_target(%s, %s);" result
              (c_string target))
          methods;
        (* Associated-type mappings and nested Self:: dictionaries
           were recorded here but read nowhere (runtime or
           generated code), so they are no longer emitted. *)
        ());
    result

  and emit_named_call_result (ctx : Cgen_context.t) name argument_names =
    let result = temp ctx.emitter "call" in
    match name with
    | "__print" ->
        emitf ctx.emitter "PValue %s = pia_print(%s);" result
          (String.concat ", " argument_names);
        result
    | "__secure_log" ->
        emitf ctx.emitter "PValue %s = pia_secure_log(%s);" result
          (String.concat ", " argument_names);
        result
    | "__eprint" ->
        emitf ctx.emitter "PValue %s = pia_eprint(%s);" result
          (String.concat ", " argument_names);
        result
    | "__read_file" ->
        emitf ctx.emitter "PValue %s = pia_read_file(%s);" result
          (String.concat ", " argument_names);
        result
    | "__read_file_safe" ->
        emitf ctx.emitter "PValue %s = pia_read_file_safe(%s);" result
          (String.concat ", " argument_names);
        result
    | "__file_exists" ->
        emitf ctx.emitter "PValue %s = pia_file_exists(%s);" result
          (String.concat ", " argument_names);
        result
    | "__is_dir" ->
        emitf ctx.emitter "PValue %s = pia_is_dir(%s);" result
          (String.concat ", " argument_names);
        result
    | "__list_dir" ->
        emitf ctx.emitter "PValue %s = pia_list_dir(%s);" result
          (String.concat ", " argument_names);
        result
    | "__make_dir" ->
        emitf ctx.emitter "PValue %s = pia_make_dir(%s);" result
          (String.concat ", " argument_names);
        result
    | "__remove_path" ->
        emitf ctx.emitter "PValue %s = pia_remove_path(%s);" result
          (String.concat ", " argument_names);
        result
    | "__rename_path" ->
        emitf ctx.emitter "PValue %s = pia_rename_path(%s);" result
          (String.concat ", " argument_names);
        result
    | "__append_file" ->
        emitf ctx.emitter "PValue %s = pia_append_file(%s);" result
          (String.concat ", " argument_names);
        result
    | "__read_file_bytes" ->
        emitf ctx.emitter "PValue %s = pia_read_file_bytes(%s);" result
          (String.concat ", " argument_names);
        result
    | "__file_stat" ->
        emitf ctx.emitter "PValue %s = pia_file_stat(%s);" result
          (String.concat ", " argument_names);
        result
    | "__read_file_chunks" ->
        emitf ctx.emitter "PValue %s = pia_read_file_chunks(%s);" result
          (String.concat ", " argument_names);
        result
    | "__write_file" ->
        emitf ctx.emitter "PValue %s = pia_write_file(%s);" result
          (String.concat ", " argument_names);
        result
    | "__write_file_safe" ->
        emitf ctx.emitter "PValue %s = pia_write_file_safe(%s);" result
          (String.concat ", " argument_names);
        result
    | "__get_env" ->
        emitf ctx.emitter "PValue %s = pia_get_env(%s);" result
          (String.concat ", " argument_names);
        result
    | "__now" ->
        emitf ctx.emitter "PValue %s = pia_now(%s);" result
          (String.concat ", " argument_names);
        result
    | "__now_monotonic_ms" ->
        emitf ctx.emitter "PValue %s = pia_now_monotonic_ms(%s);" result
          (String.concat ", " argument_names);
        result
    | "__sleep_ms" ->
        emitf ctx.emitter "PValue %s = pia_sleep_ms(%s);" result
          (String.concat ", " argument_names);
        result
    | "__random_int" ->
        emitf ctx.emitter "PValue %s = pia_random_int(%s);" result
          (String.concat ", " argument_names);
        result
    | "__tcp_connect" ->
        emitf ctx.emitter "PValue %s = pia_tcp_connect(%s);" result
          (String.concat ", " argument_names);
        result
    | "__tcp_connect_public" ->
        emitf ctx.emitter "PValue %s = pia_tcp_connect_public(%s);" result
          (String.concat ", " argument_names);
        result
    | "__tcp_listen" ->
        emitf ctx.emitter "PValue %s = pia_tcp_listen(%s);" result
          (String.concat ", " argument_names);
        result
    | "__tcp_accept" ->
        emitf ctx.emitter "PValue %s = pia_tcp_accept(%s);" result
          (String.concat ", " argument_names);
        result
    | "__tcp_send" ->
        emitf ctx.emitter "PValue %s = pia_tcp_send(%s);" result
          (String.concat ", " argument_names);
        result
    | "__tcp_recv" ->
        emitf ctx.emitter "PValue %s = pia_tcp_recv(%s);" result
          (String.concat ", " argument_names);
        result
    | "__tcp_close" ->
        emitf ctx.emitter "PValue %s = pia_tcp_close(%s);" result
          (String.concat ", " argument_names);
        result
    | "__udp_bind" ->
        emitf ctx.emitter "PValue %s = pia_udp_bind(%s);" result
          (String.concat ", " argument_names);
        result
    | "__udp_send_to" ->
        emitf ctx.emitter "PValue %s = pia_udp_send_to(%s);" result
          (String.concat ", " argument_names);
        result
    | "__udp_recv_from" ->
        emitf ctx.emitter "PValue %s = pia_udp_recv_from(%s);" result
          (String.concat ", " argument_names);
        result
    | "__udp_close" ->
        emitf ctx.emitter "PValue %s = pia_tcp_close(%s);" result
          (String.concat ", " argument_names);
        result
    | "__poll_readable" ->
        emitf ctx.emitter "PValue %s = pia_poll_readable(%s);" result
          (String.concat ", " argument_names);
        result
    | "__set_sock_timeout" ->
        emitf ctx.emitter "PValue %s = pia_set_sock_timeout(%s);" result
          (String.concat ", " argument_names);
        result
    | "__tls_connect_verified" ->
        emitf ctx.emitter "PValue %s = pia_tls_connect_verified(%s);" result
          (String.concat ", " argument_names);
        result
    | "__tls_send" ->
        emitf ctx.emitter "PValue %s = pia_tls_send(%s);" result
          (String.concat ", " argument_names);
        result
    | "__tls_recv" ->
        emitf ctx.emitter "PValue %s = pia_tls_recv(%s);" result
          (String.concat ", " argument_names);
        result
    | "__tls_close" ->
        emitf ctx.emitter "PValue %s = pia_tls_close(%s);" result
          (String.concat ", " argument_names);
        result
    | "__tls_listener_close" ->
        emitf ctx.emitter "PValue %s = pia_tls_close(%s);" result
          (String.concat ", " argument_names);
        result
    | "__tls_listen" ->
        emitf ctx.emitter "PValue %s = pia_tls_listen(%s);" result
          (String.concat ", " argument_names);
        result
    | "__tls_accept" ->
        emitf ctx.emitter "PValue %s = pia_tls_accept(%s);" result
          (String.concat ", " argument_names);
        result
    | "__tcp_local_port" ->
        emitf ctx.emitter "PValue %s = pia_tcp_local_port(%s);" result
          (String.concat ", " argument_names);
        result
    | "__sha256" ->
        emitf ctx.emitter "PValue %s = pia_sha256(%s);" result
          (String.concat ", " argument_names);
        result
    | "__hmac_sha256" ->
        emitf ctx.emitter "PValue %s = pia_hmac_sha256(%s);" result
          (String.concat ", " argument_names);
        result
    | "__pbkdf2_sha256" ->
        emitf ctx.emitter "PValue %s = pia_pbkdf2_sha256(%s);" result
          (String.concat ", " argument_names);
        result
    | "__random_bytes" ->
        emitf ctx.emitter "PValue %s = pia_crypto_random_bytes(%s);" result
          (String.concat ", " argument_names);
        result
    | "__chacha20_poly1305_encrypt" ->
        emitf ctx.emitter "PValue %s = pia_chacha20_poly1305_encrypt(%s);"
          result
          (String.concat ", " argument_names);
        result
    | "__chacha20_poly1305_decrypt" ->
        emitf ctx.emitter "PValue %s = pia_chacha20_poly1305_decrypt(%s);"
          result
          (String.concat ", " argument_names);
        result
    | "__secret_wrap" ->
        emitf ctx.emitter "PValue %s = pia_secret_wrap(%s);" result
          (String.concat ", " argument_names);
        result
    | "__untrusted_wrap" ->
        emitf ctx.emitter "PValue %s = pia_untrusted_wrap(%s);" result
          (String.concat ", " argument_names);
        result
    | "__scoped_wrap" ->
        emitf ctx.emitter "PValue %s = pia_scoped_wrap(%s);" result
          (String.concat ", " argument_names);
        result
    | "__tenant_wrap" ->
        emitf ctx.emitter "PValue %s = pia_tenant_wrap(%s);" result
          (String.concat ", " argument_names);
        result
    | "__trusted_wrap" ->
        emitf ctx.emitter "PValue %s = pia_trusted_wrap(%s);" result
          (String.concat ", " argument_names);
        result
    | "__html_escape" ->
        emitf ctx.emitter "PValue %s = pia_html_escape(%s);" result
          (String.concat ", " argument_names);
        result
    | "__has_grant" ->
        emitf ctx.emitter "PValue %s = pia_has_grant(%s);" result
          (String.concat ", " argument_names);
        result
    | "__secure_eq" ->
        emitf ctx.emitter "PValue %s = pia_secure_eq(%s);" result
          (String.concat ", " argument_names);
        result
    | "__tenant_id" ->
        emitf ctx.emitter "PValue %s = pia_tenant_id(%s);" result
          (String.concat ", " argument_names);
        result
    | "__tenant_id_text" ->
        emitf ctx.emitter "PValue %s = pia_tenant_id_text(%s);" result
          (String.concat ", " argument_names);
        result
    | "__sql_template" ->
        emitf ctx.emitter "PValue %s = pia_sql_template(%s);" result
          (String.concat ", " argument_names);
        result
    | "__shell_command" ->
        emitf ctx.emitter "PValue %s = pia_shell_command(%s);" result
          (String.concat ", " argument_names);
        result
    | "__shell_command_with_cwd" ->
        emitf ctx.emitter "PValue %s = pia_shell_command_with_cwd(%s);" result
          (String.concat ", " argument_names);
        result
    | "__shell_command_with_env" ->
        emitf ctx.emitter "PValue %s = pia_shell_command_with_env(%s);" result
          (String.concat ", " argument_names);
        result
    | "__exec_argv" ->
        emitf ctx.emitter "PValue %s = pia_exec_argv(%s);" result
          (String.concat ", " argument_names);
        result
    | "__exec_argv_capture" ->
        emitf ctx.emitter "PValue %s = pia_exec_argv_capture(%s);" result
          (String.concat ", " argument_names);
        result
    | "__trust_url" ->
        emitf ctx.emitter "PValue %s = pia_trust_url(%s);" result
          (String.concat ", " argument_names);
        result
    | "__url_trusted_text" ->
        emitf ctx.emitter "PValue %s = pia_url_trusted_text(%s);" result
          (String.concat ", " argument_names);
        result
    | "__file_path_safe" ->
        emitf ctx.emitter "PValue %s = pia_file_path_safe(%s);" result
          (String.concat ", " argument_names);
        result
    | "__file_path_text" ->
        emitf ctx.emitter "PValue %s = pia_file_path_text(%s);" result
          (String.concat ", " argument_names);
        result
    | "__read_line" ->
        emitf ctx.emitter "PValue %s = pia_read_line(%s);" result
          (String.concat ", " argument_names);
        result
    | "__read_all" ->
        emitf ctx.emitter "PValue %s = pia_read_all(%s);" result
          (String.concat ", " argument_names);
        result
    | "__try_parse_int" ->
        emitf ctx.emitter "PValue %s = pia_try_parse_int(%s);" result
          (String.concat ", " argument_names);
        result
    | "__try_parse_float" ->
        emitf ctx.emitter "PValue %s = pia_try_parse_float(%s);" result
          (String.concat ", " argument_names);
        result
    | "__builder_new" ->
        emitf ctx.emitter "PValue %s = pia_builder_new(%s);" result
          (String.concat ", " argument_names);
        result
    | "__builder_push" ->
        emitf ctx.emitter "PValue %s = pia_builder_push(%s);" result
          (String.concat ", " argument_names);
        result
    | "__builder_build" ->
        emitf ctx.emitter "PValue %s = pia_builder_build(%s);" result
          (String.concat ", " argument_names);
        result
    | "__builder_len" ->
        emitf ctx.emitter "PValue %s = pia_builder_len(%s);" result
          (String.concat ", " argument_names);
        result
    | "__wipe_buffer" ->
        emitf ctx.emitter "PValue %s = pia_wipe_buffer(%s);" result
          (String.concat ", " argument_names);
        result
    | "__ed25519_public" ->
        emitf ctx.emitter "PValue %s = pia_ed25519_public(%s);" result
          (String.concat ", " argument_names);
        result
    | "__ed25519_sign" ->
        emitf ctx.emitter "PValue %s = pia_ed25519_sign(%s);" result
          (String.concat ", " argument_names);
        result
    | "__ed25519_verify" ->
        emitf ctx.emitter "PValue %s = pia_ed25519_verify(%s);" result
          (String.concat ", " argument_names);
        result
    | "__x25519_public" ->
        emitf ctx.emitter "PValue %s = pia_x25519_public(%s);" result
          (String.concat ", " argument_names);
        result
    | "__x25519_shared" ->
        emitf ctx.emitter "PValue %s = pia_x25519_shared(%s);" result
          (String.concat ", " argument_names);
        result
    | "__argon2id" ->
        emitf ctx.emitter "PValue %s = pia_argon2id(%s);" result
          (String.concat ", " argument_names);
        result
    | "__sql_exec" ->
        emitf ctx.emitter "PValue %s = pia_sql_exec(%s);" result
          (String.concat ", " argument_names);
        result
    | "__sql_exec_typed" ->
        emitf ctx.emitter "PValue %s = pia_sql_exec_typed(%s);" result
          (String.concat ", " argument_names);
        result
    | "__sql_query" ->
        emitf ctx.emitter "PValue %s = pia_sql_query(%s);" result
          (String.concat ", " argument_names);
        result
    | "__sql_query_typed" ->
        emitf ctx.emitter "PValue %s = pia_sql_query_typed(%s);" result
          (String.concat ", " argument_names);
        result
    | "__sha256_new" ->
        emitf ctx.emitter "PValue %s = pia_sha256_stream_new(%s);" result
          (String.concat ", " argument_names);
        result
    | "__sha256_update" ->
        emitf ctx.emitter "PValue %s = pia_sha256_stream_update(%s);" result
          (String.concat ", " argument_names);
        result
    | "__sha256_final" ->
        emitf ctx.emitter "PValue %s = pia_sha256_stream_final(%s);" result
          (String.concat ", " argument_names);
        result
    | "__aead_enc_new" ->
        emitf ctx.emitter "PValue %s = pia_aead_enc_new(%s);" result
          (String.concat ", " argument_names);
        result
    | "__aead_dec_new" ->
        emitf ctx.emitter "PValue %s = pia_aead_dec_new(%s);" result
          (String.concat ", " argument_names);
        result
    | "__aead_stream_update" ->
        emitf ctx.emitter "PValue %s = pia_aead_stream_update(%s);" result
          (String.concat ", " argument_names);
        result
    | "__aead_enc_final" ->
        emitf ctx.emitter "PValue %s = pia_aead_enc_final(%s);" result
          (String.concat ", " argument_names);
        result
    | "__aead_dec_final" ->
        emitf ctx.emitter "PValue %s = pia_aead_dec_final(%s);" result
          (String.concat ", " argument_names);
        result
    | "to_array" ->
        emitf ctx.emitter "PValue %s = pia_list_to_array(%s);" result
          (String.concat ", " argument_names);
        result
    | "array_to_list" ->
        emitf ctx.emitter "PValue %s = pia_array_to_list(%s);" result
          (String.concat ", " argument_names);
        result
    | "array_push" ->
        emitf ctx.emitter "PValue %s = pia_array_push(%s);" result
          (String.concat ", " argument_names);
        result
    | "array_reserve" ->
        emitf ctx.emitter "PValue %s = pia_array_reserve(%s);" result
          (String.concat ", " argument_names);
        result
    | "len" ->
        emitf ctx.emitter "PValue %s = pia_len_value(%s);" result
          (String.concat ", " argument_names);
        result
    | "to_char" ->
        emitf ctx.emitter "PValue %s = pia_to_char(%s);" result
          (String.concat ", " argument_names);
        result
    | "char_code" ->
        emitf ctx.emitter "PValue %s = pia_char_code(%s);" result
          (String.concat ", " argument_names);
        result
    | "char_at" ->
        emitf ctx.emitter "PValue %s = pia_char_at(%s);" result
          (String.concat ", " argument_names);
        result
    | "chars" ->
        emitf ctx.emitter "PValue %s = pia_chars(%s);" result
          (String.concat ", " argument_names);
        result
    | "char_lower" ->
        emitf ctx.emitter "PValue %s = pia_char_lower(%s);" result
          (String.concat ", " argument_names);
        result
    | "char_upper" ->
        emitf ctx.emitter "PValue %s = pia_char_upper(%s);" result
          (String.concat ", " argument_names);
        result
    | "pia_gc_safepoint" ->
        emitf ctx.emitter "pia_gc_safepoint();";
        emitf ctx.emitter "PValue %s = pia_unit();" result;
        result
    | "pia_iter_items" ->
        emitf ctx.emitter "PValue %s = pia_iter_items(%s);" result
          (String.concat ", " argument_names);
        result
    | "spawn" ->
        emitf ctx.emitter "PValue %s = pia_spawn(%s);" result
          (String.concat ", " argument_names);
        result
    | "block_on" ->
        emitf ctx.emitter "PValue %s = pia_block_on(%s);" result
          (String.concat ", " argument_names);
        result
    | "cancel" ->
        emitf ctx.emitter "PValue %s = pia_cancel(%s);" result
          (String.concat ", " argument_names);
        result
    | "spawn_value" ->
        emitf ctx.emitter "PValue %s = pia_spawn_value(%s);" result
          (String.concat ", " argument_names);
        result
    | "thread_pool" ->
        emitf ctx.emitter "PValue %s = pia_thread_pool_new(%s);" result
          (String.concat ", " argument_names);
        result
    | "pool_submit" ->
        emitf ctx.emitter "PValue %s = pia_pool_submit(%s);" result
          (String.concat ", " argument_names);
        result
    | "pool_shutdown" ->
        emitf ctx.emitter "PValue %s = pia_pool_shutdown(%s);" result
          (String.concat ", " argument_names);
        result
    | "channel" ->
        emitf ctx.emitter "PValue %s = pia_channel_new();" result;
        result
    | "channel_with_capacity" ->
        emitf ctx.emitter "PValue %s = pia_channel_new_bounded(%s);" result
          (String.concat ", " argument_names);
        result
    | "send" ->
        emitf ctx.emitter "PValue %s = pia_channel_send(%s);" result
          (String.concat ", " argument_names);
        result
    | "recv" ->
        emitf ctx.emitter "PValue %s = pia_channel_recv(%s);" result
          (String.concat ", " argument_names);
        result
    | "__ref" | "__ref_mut" ->
        emitf ctx.emitter "PValue %s = pia_ref_cell(%s);" result
          (List.nth argument_names 0);
        result
    | "__deref" ->
        emitf ctx.emitter "PValue %s = pia_deref(%s);" result
          (String.concat ", " argument_names);
        result
    | "__set_field" ->
        emitf ctx.emitter "PValue %s = pia_set_field(%s);" result
          (String.concat ", " argument_names);
        result
    | "__set_index" ->
        emitf ctx.emitter "PValue %s = pia_set_index(%s);" result
          (String.concat ", " argument_names);
        result
    | "__set_deref" ->
        emitf ctx.emitter "PValue %s = pia_set_deref(%s);" result
          (String.concat ", " argument_names);
        result
    | "recv_blocking" ->
        emitf ctx.emitter "PValue %s = pia_channel_recv_blocking(%s);" result
          (String.concat ", " argument_names);
        result
    | "close" ->
        emitf ctx.emitter "PValue %s = pia_channel_close(%s);" result
          (String.concat ", " argument_names);
        result
    | "await" ->
        emitf ctx.emitter "PValue %s = pia_await(%s);" result
          (String.concat ", " argument_names);
        result
    | "serialize" ->
        emitf ctx.emitter "PValue %s = pia_serialize(%s);" result
          (String.concat ", " argument_names);
        result
    | "deserialize" ->
        let schema_name =
          if List.length argument_names > 1 then List.nth argument_names 1
          else
            let unit_name = temp ctx.emitter "unit" in
            emitf ctx.emitter "PValue %s = pia_unit();" unit_name;
            unit_name
        in
        emitf ctx.emitter "PValue %s = pia_deserialize_with_schema(%s, %s);"
          result
          (List.nth argument_names 0)
          schema_name;
        result
    | name when String.starts_with ~prefix:"__trait_dispatch_" name ->
        emitf ctx.emitter "PValue %s = %s(%s);" result (mangle name)
          (String.concat ", " argument_names);
        result
    | "clone" ->
        emitf ctx.emitter "PValue %s = pia_clone(%s);" result
          (String.concat ", " argument_names);
        result
    | "to_str" ->
        emitf ctx.emitter "PValue %s = pia_to_str(%s);" result
          (String.concat ", " argument_names);
        result
    | "to_int" ->
        emitf ctx.emitter "PValue %s = pia_to_int(%s);" result
          (String.concat ", " argument_names);
        result
    | "to_float" ->
        emitf ctx.emitter "PValue %s = pia_to_float(%s);" result
          (String.concat ", " argument_names);
        result
    | "panic" ->
        emitf ctx.emitter "PValue %s = pia_panic(%s);" result
          (String.concat ", " argument_names);
        result
    | "assert" ->
        let condition = List.nth argument_names 0 in
        let message =
          if List.length argument_names = 2 then List.nth argument_names 1
          else S.literal_string ctx.emitter "assertion failed"
        in
        emitf ctx.emitter "PValue %s = pia_assert(%s, %s);" result condition
          message;
        result
    | "declassify" ->
        let value = List.nth argument_names 0 in
        let reason =
          if List.length argument_names >= 2 then List.nth argument_names 1
          else S.literal_string ctx.emitter ""
        in
        let authority =
          if List.length argument_names >= 3 then List.nth argument_names 2
          else S.literal_string ctx.emitter ""
        in
        emitf ctx.emitter "PValue %s = pia_declassify(%s, %s, %s);" result value
          reason authority;
        result
    | _ ->
        let key = constructor_key ctx.current_module name in
        if find_in ctx.registry.Check_registry.constructors key <> None then (
          emitf ctx.emitter "PValue %s = %s(%s);" result (constructor_name key)
            (String.concat ", " argument_names);
          result)
        else if find_in ctx.registry.Check_registry.functions key <> None then (
          let target =
            match find_in ctx.registry.Check_registry.functions key with
            | Some info -> (
                match info.Check_registry.func_extern with
                | Some symbol -> symbol
                | None -> func_name key)
            | None -> func_name key
          in
          emitf ctx.emitter "PValue %s = %s(%s);" result target
            (String.concat ", " argument_names);
          result)
        else if List.mem "mono" (String.split_on_char '_' key) then (
          emitf ctx.emitter "PValue %s = %s(%s);" result (func_name key)
            (String.concat ", " argument_names);
          result)
        else if key = "None" then (
          emitf ctx.emitter "PValue %s = pia_enum_new(\"None\", 0, NULL);"
            result;
          result)
        else if key = "Some" || key = "Ok" || key = "Err" then (
          let array = temp ctx.emitter "args" in
          emitf ctx.emitter "PValue %s[1] = { %s };" array
            (List.hd argument_names);
          emitf ctx.emitter "PValue %s = pia_enum_new(%s, 1, %s);" result
            (c_string (constructor_short key))
            array;
          result)
        else
          Check_error.fail ~code:"E_CODEGEN"
            ~message:("unknown call target `" ^ name ^ "`")
            ()
end
