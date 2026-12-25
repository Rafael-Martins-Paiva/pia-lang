(* MIR match/try/block/statement emission as a service functor over
   the emission context, following Cgen_patterns.Make /
   Cgen_exceptions.Make / Cgen_driver.Make / Cgen_calls.Make: general
   MIR expression emission and pattern emission are injected through
   the S module type (expression emission via a reference cell in the
   host module, pattern emission delegated directly), breaking the
   mutually recursive generation cluster in cgen.ml without
   duplicating context plumbing. *)

module type S = sig
  val gen_mir_expression : Cgen_context.t -> Mir_types.mir_expression -> string

  val emit_pattern :
    Cgen_emitter.emitter ->
    Check_registry.registry ->
    string ->
    Ast.pattern ->
    (unit -> unit) ->
    unit
end

module Make (S : S) = struct
  open Cgen_emitter
  open Cgen_mono

  let rec prepare_mir_cases (ctx : Cgen_context.t)
      (cases : Mir_types.mir_case list) =
    List.map
      (fun case ->
        let case = optimize_case_named ctx.emitter ctx.current_module case in
        let guard =
          Option.map
            (fun guard ->
              Mir_erase.erase_expression_types
                (Mir_ssa.ssa_rename_expression
                   (Mir_mono.rewrite_function_value_expression
                      (mono_clone_for ctx.emitter ctx.registry
                         ctx.current_module)
                      (optimize_expression_named ctx.emitter ctx.current_module
                         (Mir_mono.rewrite_expression
                            (mono_clone_for ctx.emitter ctx.registry
                               ctx.current_module)
                            guard)))))
            case.guard
        in
        let body =
          Mir_erase.erase_block_types
            (Mir_dce.eliminate_dead_code
               (Mir_ssa.ssa_rename_block
                  (Mir_mono.rewrite_aliased_function_values
                     (mono_clone_for ctx.emitter ctx.registry ctx.current_module)
                     (Mir_mono.rewrite_calls
                        (mono_clone_for ctx.emitter ctx.registry
                           ctx.current_module)
                        (optimize_block_named ctx.emitter ctx.current_module
                           (Mir_mono.rewrite_function_values
                              (mono_clone_for ctx.emitter ctx.registry
                                 ctx.current_module)
                              case.body))))))
        in
        { Cgen_match.pattern = case.pattern; guard; body; span = case.span })
      cases

  and gen_mir_match_cases (ctx : Cgen_context.t) scrut result done_name cases =
    let module Match_cases_mir = Cgen_match.MakeMirGuard (struct
      let emit = emit ctx.emitter
      let emitf fmt = Cgen_emitter.emitf ctx.emitter fmt

      let emit_pattern scrut pattern success =
        S.emit_pattern ctx.emitter ctx.registry scrut pattern success

      let emit_block_value statements result =
        emit_mir_block_value ctx statements result

      let gen_expression_mir expression = S.gen_mir_expression ctx expression
    end) in
    Match_cases_mir.gen_match_cases scrut result done_name cases

  and gen_match (ctx : Cgen_context.t) scrutinee cases =
    let scrutinee =
      Mir_erase.erase_expression_types
        (Mir_ssa.ssa_rename_expression
           (Mir_mono.rewrite_function_value_expression
              (mono_clone_for ctx.emitter ctx.registry ctx.current_module)
              (optimize_expression_named ctx.emitter ctx.current_module
                 (Mir_mono.rewrite_expression
                    (mono_clone_for ctx.emitter ctx.registry ctx.current_module)
                    (Mir_mono.lower_expression scrutinee)))))
    in
    let cases = prepare_mir_cases ctx (Mir_mono.lower_cases cases) in
    gen_match_ast ctx scrutinee cases

  and gen_match_ast (ctx : Cgen_context.t) scrutinee cases =
    let module Match_gen = Cgen_match.MakeGenMatch (struct
      let gen_expression expression = S.gen_mir_expression ctx expression
      let temp prefix = temp ctx.emitter prefix
      let emitf fmt = emitf ctx.emitter fmt

      let gen_match_cases scrut result done_name cases =
        gen_mir_match_cases ctx scrut result done_name cases
    end) in
    Match_gen.gen_match scrutinee cases

  and gen_try_finally_mir (ctx : Cgen_context.t) body cases finalizer =
    let result = temp ctx.emitter "try_finally" in
    let frame = temp ctx.emitter "exn_frame" in
    let caught = temp ctx.emitter "caught" in
    let saved_exn_frames = ctx.emitter.exn_frames in
    let saved_finalizers = ctx.emitter.finalizers in
    let scope = { frame; statements = finalizer } in
    emitf ctx.emitter "PValue %s = pia_unit();" result;
    emitf ctx.emitter "PiaExnFrame %s;" frame;
    emitf ctx.emitter "PValue %s = pia_unit();" caught;
    emitf ctx.emitter "%s.value = pia_unit();" frame;
    emitf ctx.emitter "%s.prev = pia_exn_top;" frame;
    emitf ctx.emitter "pia_exn_top = &%s;" frame;
    emitf ctx.emitter "if (setjmp(%s.env) == 0) {" frame;
    ctx.emitter.exn_frames <- frame :: ctx.emitter.exn_frames;
    ctx.emitter.finalizers <- scope :: ctx.emitter.finalizers;
    let inner =
      S.gen_mir_expression ctx
        { type_ = None; node = Mir_types.Try (body, cases) }
    in
    emitf ctx.emitter "%s = %s;" result inner;
    ctx.emitter.exn_frames <-
      (match ctx.emitter.exn_frames with _ :: rest -> rest | [] -> []);
    ctx.emitter.finalizers <-
      (match ctx.emitter.finalizers with _ :: rest -> rest | [] -> []);
    emit_finalizer_block ctx scope saved_finalizers;
    emit ctx.emitter "}";
    emit ctx.emitter "else {";
    emitf ctx.emitter "%s = %s.value;" caught frame;
    emitf ctx.emitter "pia_exn_top = %s.prev;" frame;
    ctx.emitter.exn_frames <- frame :: ctx.emitter.exn_frames;
    ctx.emitter.finalizers <- scope :: ctx.emitter.finalizers;
    emit_finalizer_block ctx scope saved_finalizers;
    emitf ctx.emitter "pia_raise(%s);" caught;
    (match ctx.emitter.exn_frames with
    | _ :: rest -> ctx.emitter.exn_frames <- rest
    | [] -> ());
    ctx.emitter.finalizers <-
      (match ctx.emitter.finalizers with _ :: rest -> rest | [] -> []);
    emit ctx.emitter "}";
    ctx.emitter.exn_frames <- saved_exn_frames;
    ctx.emitter.finalizers <- saved_finalizers;
    result

  and emit_finalizer_block (ctx : Cgen_context.t) scope rest =
    let module Finalizers = Cgen_exceptions.MakeFinalizers (struct
      let emitf fmt = emitf ctx.emitter fmt
      let emit_block = emit_mir_block_ast ctx
      let exn_frames () = ctx.emitter.exn_frames
      let finalizers () = ctx.emitter.finalizers
      let set_finalizers scopes = ctx.emitter.finalizers <- scopes
    end) in
    Finalizers.emit_finalizer_block scope rest

  and emit_return_restore (ctx : Cgen_context.t) =
    let module Finalizers = Cgen_exceptions.MakeFinalizers (struct
      let emitf fmt = emitf ctx.emitter fmt
      let emit_block _statements = ()
      let exn_frames () = ctx.emitter.exn_frames
      let finalizers () = ctx.emitter.finalizers
      let set_finalizers scopes = ctx.emitter.finalizers <- scopes
    end) in
    Finalizers.emit_return_restore ()

  and unwind_return (ctx : Cgen_context.t) scopes =
    let module Finalizers = Cgen_exceptions.MakeFinalizers (struct
      let emitf fmt = emitf ctx.emitter fmt
      let emit_block = emit_mir_block_ast ctx
      let exn_frames () = ctx.emitter.exn_frames
      let finalizers () = ctx.emitter.finalizers
      let set_finalizers finalizers = ctx.emitter.finalizers <- finalizers
    end) in
    Finalizers.unwind_return scopes

  and emit_return_cleanup (ctx : Cgen_context.t) =
    let module Finalizers = Cgen_exceptions.MakeFinalizers (struct
      let emitf fmt = emitf ctx.emitter fmt
      let emit_block = emit_mir_block_ast ctx
      let exn_frames () = ctx.emitter.exn_frames
      let finalizers () = ctx.emitter.finalizers
      let set_finalizers finalizers = ctx.emitter.finalizers <- finalizers
    end) in
    Finalizers.emit_return_cleanup ()

  and finish_mir_block (ctx : Cgen_context.t) statements =
    Mir_erase.erase_block_types
      (Mir_dce.eliminate_dead_code
         (Mir_ssa.ssa_rename_block
            (Mir_mono.rewrite_aliased_function_values
               (mono_clone_for ctx.emitter ctx.registry ctx.current_module)
               (Mir_mono.rewrite_function_values
                  (mono_clone_for ctx.emitter ctx.registry ctx.current_module)
                  (Mir_mono.rewrite_calls
                     (mono_clone_for ctx.emitter ctx.registry ctx.current_module)
                     (optimize_block_named ctx.emitter ctx.current_module
                        statements))))))

  and emit_block_value_hir (ctx : Cgen_context.t) statements result =
    (* Function-body path: statements arrive already lowered to typed Hir by
       the checker, so preparation skips Hir.lower (and its identity-table
       lookup) entirely. *)
    emit_mir_block_value ctx
      (finish_mir_block ctx (Mir_mono.lower_block statements))
      result

  and emit_mir_block_ast (ctx : Cgen_context.t) statements =
    emit ctx.emitter "{";
    List.iter (emit_mir_statement ctx) statements;
    emit ctx.emitter "}"

  and emit_mir_block_value (ctx : Cgen_context.t) statements result =
    emit ctx.emitter "{";
    let rec scan remaining =
      match remaining with
      | [] -> emitf ctx.emitter "%s = pia_unit();" result
      | [ Mir_types.Expr expression ] ->
          let value = S.gen_mir_expression ctx expression in
          emitf ctx.emitter "%s = %s;" result value
      | [ statement ] ->
          emit_mir_statement ctx statement;
          emitf ctx.emitter "%s = pia_unit();" result
      | statement :: rest ->
          emit_mir_statement ctx statement;
          scan rest
    in
    scan statements;
    emit ctx.emitter "}"

  and emit_mir_statement (ctx : Cgen_context.t) statement =
    (* MIR statement emission; Phi (SSA join) reads the phi target cell.
       Record the statement origin span before emitting so the sidecar
       source map can attribute generated lines to source statements. *)
    let stmt_span =
      match statement with
      | Mir_types.Let let_decl -> let_decl.Mir_types.let_span
      | Mir_types.Assign (_, _, span)
      | Mir_types.FieldAssign (_, _, _, span)
      | Mir_types.NestedFieldAssign (_, _, _, span)
      | Mir_types.IndexAssign (_, _, _, span) ->
          span
      | Mir_types.Return (_, span) -> span
      | Mir_types.If if_stmt -> if_stmt.Mir_types.if_span
      | Mir_types.While (_, _, span)
      | Mir_types.For (_, _, _, span)
      | Mir_types.With (_, _, span)
      | Mir_types.Borrow (_, _, _, _, span)
      | Mir_types.SpawnScope (_, span)
      | Mir_types.Select (_, span) ->
          span
      | Mir_types.Expr _ | Mir_types.Phi _ | Mir_types.Errdefer _
      | Mir_types.Break | Mir_types.Continue ->
          None
    in
    Option.iter (Cgen_emitter.record_span ctx.emitter) stmt_span;
    (* Debug hook (--debug builds): report this statement to the
       DAP adapter before executing it. Statements without spans
       (Expr/Phi/Errdefer/break/continue) are not hooked. *)
    (match stmt_span with
    | Some span when ctx.emitter.debug_hooks ->
        emitf ctx.emitter "pia_debug_stmt(%s, %d, %s);"
          (Cgen_names.c_string span.Span.file)
          span.Span.start_pos.line
          (Cgen_names.c_string
             (Option.value ~default:"" ctx.emitter.current_function_name))
    | _ -> ());
    match statement with
    | Mir_types.Phi phi ->
        let value =
          S.gen_mir_expression ctx
            { type_ = None; node = Mir_types.Variable phi.phi_target }
        in
        emitf ctx.emitter "(void)%s;" value
    | Mir_types.Expr expression ->
        let value = S.gen_mir_expression ctx expression in
        emitf ctx.emitter "(void)%s;" value
    | Mir_types.Let let_decl ->
        let cell = local_name let_decl.Mir_types.let_name in
        if let_decl.let_recursive then (
          emitf ctx.emitter "PValue *%s = pia_alloc();" cell;
          emitf ctx.emitter "*%s = pia_unit();" cell;
          let value = S.gen_mir_expression ctx let_decl.let_value in
          emitf ctx.emitter "*%s = %s;" cell value;
          emitf ctx.emitter "pia_gc_write_barrier(%s, sizeof(PValue));" cell)
        else
          let value = S.gen_mir_expression ctx let_decl.let_value in
          emitf ctx.emitter "PValue *%s = pia_alloc();" cell;
          emitf ctx.emitter "*%s = %s;" cell value;
          emitf ctx.emitter "pia_gc_write_barrier(%s, sizeof(PValue));" cell
    | Mir_types.Assign (name, value, _) ->
        let value_name = S.gen_mir_expression ctx value in
        emitf ctx.emitter "*%s = %s;" (local_name name) value_name;
        emitf ctx.emitter "pia_gc_write_barrier(%s, sizeof(PValue));"
          (local_name name)
    | Mir_types.FieldAssign (name, field, value, _) ->
        let value_name = S.gen_mir_expression ctx value in
        emitf ctx.emitter "pia_field_set(*%s, %s, %s);" (local_name name)
          (c_string field) value_name
    | Mir_types.NestedFieldAssign (name, field_path, value, _) -> (
        let value_name = S.gen_mir_expression ctx value in
        match List.rev field_path with
        | final_field :: reversed_parents ->
            let rec render_record rendered remaining =
              match remaining with
              | [] -> rendered
              | field :: rest ->
                  render_record
                    (Printf.sprintf "pia_field(%s, %s)" rendered
                       (c_string field))
                    rest
            in
            let record =
              render_record (local_value name) (List.rev reversed_parents)
            in
            emitf ctx.emitter "pia_field_set(%s, %s, %s);" record
              (c_string final_field) value_name
        | [] ->
            Check_error.fail ~code:"E_CODEGEN"
              ~message:"empty nested field path" ())
    | Mir_types.IndexAssign (name, index, value, _) ->
        let index_name = S.gen_mir_expression ctx index in
        let value_name = S.gen_mir_expression ctx value in
        emitf ctx.emitter "pia_index_set(*%s, %s, %s);" (local_name name)
          index_name value_name
    | Mir_types.Return (value, _) -> (
        (* Self tail calls (outside spawn_scope, in dictionary-free
           functions) become param reassignments + goto retry, so
           unbounded recursion in tail position runs in constant
           stack. Arguments are evaluated to temps and finalizers
           run before any parameter cell is overwritten. *)
        let tail_arguments =
          if ctx.emitter.no_tail_call_depth <> 0 then None
          else
            match ctx.emitter.current_function_name with
            | None -> None
            | Some fname -> (
                match value with
                | None -> None
                | Some value -> (
                    match value.Mir_types.node with
                    | Mir_types.Call (callee, arguments)
                      when List.length arguments
                           = List.length ctx.emitter.current_param_names -> (
                        match callee.Mir_types.node with
                        | Mir_types.Variable callee_name
                          when callee_name = fname ->
                            Some arguments
                        | _ -> None)
                    | _ -> None))
        in
        match tail_arguments with
        | Some arguments ->
            let arg_names =
              List.map
                (fun argument ->
                  S.gen_mir_expression ctx argument.Mir_types.value)
                arguments
            in
            emit_return_cleanup ctx;
            List.iter2
              (fun param_name arg_name ->
                emitf ctx.emitter "*%s = %s;" (local_name param_name) arg_name;
                emitf ctx.emitter "pia_gc_write_barrier(%s, sizeof(PValue));"
                  (local_name param_name))
              ctx.emitter.current_param_names arg_names;
            emit ctx.emitter "goto pia_tail_retry;"
        | None -> (
            match value with
            | None ->
                emit_return_cleanup ctx;
                emit ctx.emitter "return pia_unit();"
            | Some value ->
                let value_name = S.gen_mir_expression ctx value in
                emit_return_cleanup ctx;
                emitf ctx.emitter "return %s;" value_name))
    | Mir_types.If if_stmt ->
        let rec emit_if condition then_body elifs else_body =
          let condition_name = S.gen_mir_expression ctx condition in
          emitf ctx.emitter "if (pia_truth(%s))" condition_name;
          emit_mir_block_ast ctx then_body;
          match elifs with
          | [] -> (
              match else_body with
              | None -> ()
              | Some body ->
                  emit ctx.emitter "else";
                  emit_mir_block_ast ctx body)
          | (next_condition, next_body) :: rest ->
              emit ctx.emitter "else {";
              emit_if next_condition next_body rest else_body;
              emit ctx.emitter "}"
        in
        emit_if if_stmt.Mir_types.condition if_stmt.then_body if_stmt.elifs
          if_stmt.else_body
    | Mir_types.While (condition, body, _) ->
        emit ctx.emitter "for (;;) {";
        let condition_value = S.gen_mir_expression ctx condition in
        emitf ctx.emitter "if (!pia_truth(%s)) break;" condition_value;
        List.iter (emit_mir_statement ctx) body;
        emit ctx.emitter "}"
    | Mir_types.For (name, iterable, body, _) ->
        let list_name = S.gen_mir_expression ctx iterable in
        let index_name = temp ctx.emitter "index" in
        let count_name = temp ctx.emitter "count" in
        let iterated_name = temp ctx.emitter "iterated" in
        emitf ctx.emitter "PValue %s = pia_iter_items(%s);" iterated_name
          list_name;
        emitf ctx.emitter "size_t %s = %s.item_count;" count_name iterated_name;
        emitf ctx.emitter "for (size_t %s = 0; %s < %s; %s++) {" index_name
          index_name count_name index_name;
        let cell = local_name name in
        emitf ctx.emitter "PValue *%s = pia_alloc();" cell;
        emitf ctx.emitter "*%s = %s.items[%s];" cell iterated_name index_name;
        emitf ctx.emitter "pia_gc_write_barrier(%s, sizeof(PValue));" cell;
        emit_mir_block_ast ctx body;
        emit ctx.emitter "}"
    | Mir_types.With (_, body, _) | Mir_types.Borrow (_, _, _, body, _) ->
        emit_mir_block_ast ctx body
    | Mir_types.SpawnScope (body, _) ->
        emit ctx.emitter "pia_scope_enter();";
        ctx.emitter.no_tail_call_depth <- ctx.emitter.no_tail_call_depth + 1;
        emit_mir_block_ast ctx body;
        ctx.emitter.no_tail_call_depth <- ctx.emitter.no_tail_call_depth - 1;
        emit ctx.emitter "pia_scope_exit();"
    | Mir_types.Select (cases, _) ->
        let done_name = temp ctx.emitter "select_done" in
        emitf ctx.emitter "int %s = 0;" done_name;
        emitf ctx.emitter "while (!%s) {" done_name;
        emit ctx.emitter "pia_gc_safepoint();";
        let has_default =
          List.exists
            (fun (case : Mir_types.mir_select_case) ->
              case.Mir_types.select_kind = Ast.DefaultCase)
            cases
        in
        List.iter
          (fun (case : Mir_types.mir_select_case) ->
            match (case.Mir_types.select_kind, case.Mir_types.select_expr) with
            | Ast.RecvCase, Some expr ->
                let channel_name = S.gen_mir_expression ctx expr in
                let value_name = temp ctx.emitter "select_value" in
                emitf ctx.emitter "PValue %s;" value_name;
                emitf ctx.emitter "if (!%s && pia_channel_try_recv(%s, &%s)) {"
                  done_name channel_name value_name;
                (match case.Mir_types.select_name with
                | Some binding ->
                    let cell = local_name binding in
                    emitf ctx.emitter "PValue *%s = pia_alloc();" cell;
                    emitf ctx.emitter "*%s = %s;" cell value_name;
                    emitf ctx.emitter
                      "pia_gc_write_barrier(%s, sizeof(PValue));" cell
                | None -> ());
                emit_mir_block_ast ctx case.Mir_types.select_body;
                emitf ctx.emitter "%s = 1;" done_name;
                emit ctx.emitter "}"
            | Ast.AwaitCase, Some expr ->
                let future_name = S.gen_mir_expression ctx expr in
                emitf ctx.emitter "if (!%s && pia_future_ready(%s)) {" done_name
                  future_name;
                (match case.Mir_types.select_name with
                | Some binding ->
                    let cell = local_name binding in
                    emitf ctx.emitter "PValue *%s = pia_alloc();" cell;
                    emitf ctx.emitter "*%s = pia_future_result(%s);" cell
                      future_name;
                    emitf ctx.emitter
                      "pia_gc_write_barrier(%s, sizeof(PValue));" cell
                | None -> ());
                emit_mir_block_ast ctx case.Mir_types.select_body;
                emitf ctx.emitter "%s = 1;" done_name;
                emit ctx.emitter "}"
            | Ast.ReadableCase, Some expr ->
                let socket_name = S.gen_mir_expression ctx expr in
                emitf ctx.emitter "if (!%s && pia_socket_readable(%s, %d)) {"
                  done_name socket_name
                  (if has_default then 0 else 10);
                (match case.Mir_types.select_name with
                | Some binding ->
                    let cell = local_name binding in
                    emitf ctx.emitter "PValue *%s = pia_alloc();" cell;
                    emitf ctx.emitter "*%s = %s;" cell socket_name;
                    emitf ctx.emitter
                      "pia_gc_write_barrier(%s, sizeof(PValue));" cell
                | None -> ());
                emit_mir_block_ast ctx case.Mir_types.select_body;
                emitf ctx.emitter "%s = 1;" done_name;
                emit ctx.emitter "}"
            | Ast.DefaultCase, _ -> ()
            | _, _ -> ())
          cases;
        if has_default then (
          emitf ctx.emitter "if (!%s) {" done_name;
          List.iter
            (fun (case : Mir_types.mir_select_case) ->
              if case.Mir_types.select_kind = Ast.DefaultCase then
                emit_mir_block_ast ctx case.Mir_types.select_body)
            cases;
          emitf ctx.emitter "%s = 1;" done_name;
          emit ctx.emitter "}";
          emitf ctx.emitter "if (!%s) pia_select_wait();" done_name)
        else emitf ctx.emitter "if (!%s) pia_select_wait();" done_name;
        emit ctx.emitter "}"
    | Mir_types.Errdefer _ -> ()
    | Mir_types.Break -> emit ctx.emitter "break;"
    | Mir_types.Continue -> emit ctx.emitter "continue;"
end
