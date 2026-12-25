(* Central MIR expression and closure emission as a service functor
   over the emission context, following Cgen_patterns.Make /
   Cgen_exceptions.Make / Cgen_driver.Make / Cgen_calls.Make /
   Cgen_statements.Make: call emission, match/try/block/statement
   emission and literal rendering are sibling-functor services
   injected through the S module type and delegated directly in the
   host module (cgen.ml), breaking the last mutually recursive
   cluster in the generation core without duplicating context
   plumbing. *)

module type S = sig
  val gen_mir_named_call :
    Cgen_context.t -> string -> Mir_types.mir_argument list -> string

  val gen_mir_call :
    Cgen_context.t ->
    Mir_types.mir_expression ->
    Mir_types.mir_argument list ->
    string

  val gen_mir_indirect_call :
    Cgen_context.t ->
    Mir_types.mir_expression ->
    Mir_types.mir_argument list ->
    string

  val prepare_mir_cases :
    Cgen_context.t -> Mir_types.mir_case list -> Cgen_match.mir_guard_case list

  val gen_match_ast :
    Cgen_context.t ->
    Mir_types.mir_expression ->
    Cgen_match.mir_guard_case list ->
    string

  val gen_mir_match_cases :
    Cgen_context.t ->
    string ->
    string ->
    string ->
    Cgen_match.mir_guard_case list ->
    unit

  val emit_mir_block_value :
    Cgen_context.t -> Mir_types.mir_statement list -> string -> unit

  val gen_try_finally_mir :
    Cgen_context.t ->
    Mir_types.mir_statement list ->
    Mir_types.mir_case list ->
    Mir_types.mir_statement list ->
    string

  val finish_mir_block :
    Cgen_context.t ->
    Mir_types.mir_statement list ->
    Mir_types.mir_statement list

  val gen_literal : Cgen_emitter.emitter -> Ast.literal -> string
  val literal_string : Cgen_emitter.emitter -> string -> string
end

module Make (S : S) = struct
  open Cgen_emitter
  open Cgen_mono

  let rec gen_mir_expression (ctx : Cgen_context.t) expression =
    (* Direct emission from MIR nodes (typed-IR path): the common scrutinee
       shapes are emitted here without any Hir/Ast conversion; complex
       subtrees fall back to the established Ast ctx.emitter via conversion of
       just that subtree. Temp naming and runtime calls mirror
       the corresponding Ast arms exactly so generated C is unchanged. *)
    match expression.Mir_types.node with
    | Mir_types.Literal literal -> S.gen_literal ctx.emitter literal
    | Mir_types.Variable name ->
        let result = temp ctx.emitter "var" in
        let rendered_name =
          if
            find_in ctx.registry.Check_registry.functions name <> None
            || is_mono_clone ctx.emitter name
          then "pia_function(" ^ function_pointer_name name ^ ")"
          else if String.contains name ':' then value_name name
          else if name = "None" || name = "Some" || name = "Ok" || name = "Err"
          then
            Check_error.fail ~code:"E_CODEGEN"
              ~message:"constructor used without call" ()
          else local_value name
        in
        emitf ctx.emitter "PValue %s = %s;" result rendered_name;
        result
    | Mir_types.Constructor name -> S.gen_mir_named_call ctx name []
    | Mir_types.ConstructorValue _ ->
        Check_error.fail ~code:"E_CODEGEN"
          ~message:"unexpanded constructor value" ()
    | Mir_types.List items ->
        let item_names = List.map (gen_mir_expression ctx) items in
        let result = temp ctx.emitter "list" in
        let count = List.length item_names in
        (if count = 0 then
           emitf ctx.emitter "PValue %s = pia_list(0, NULL);" result
         else
           let array = temp ctx.emitter "items" in
           emitf ctx.emitter "PValue %s[%d] = { %s };" array count
             (String.concat ", " item_names);
           emitf ctx.emitter "PValue %s = pia_list(%d, %s);" result count array);
        result
    | Mir_types.ArrayLiteral items ->
        let item_names = List.map (gen_mir_expression ctx) items in
        let result = temp ctx.emitter "array" in
        let count = List.length item_names in
        (if count = 0 then
           emitf ctx.emitter "PValue %s = pia_array_new(0, NULL);" result
         else
           let array = temp ctx.emitter "items" in
           emitf ctx.emitter "PValue %s[%d] = { %s };" array count
             (String.concat ", " item_names);
           emitf ctx.emitter "PValue %s = pia_array_new(%d, %s);" result count
             array);
        result
    | Mir_types.SetLiteral items ->
        let item_names = List.map (gen_mir_expression ctx) items in
        let result = temp ctx.emitter "set" in
        let count = List.length item_names in
        (if count = 0 then
           emitf ctx.emitter "PValue %s = pia_set_new(0, NULL);" result
         else
           let array = temp ctx.emitter "items" in
           emitf ctx.emitter "PValue %s[%d] = { %s };" array count
             (String.concat ", " item_names);
           emitf ctx.emitter "PValue %s = pia_set_new(%d, %s);" result count
             array);
        result
    | Mir_types.MapLiteral entries ->
        let flat_names =
          List.concat_map
            (fun (key, value) ->
              [ gen_mir_expression ctx key; gen_mir_expression ctx value ])
            entries
        in
        let result = temp ctx.emitter "map" in
        let count = List.length entries in
        (if count = 0 then
           emitf ctx.emitter "PValue %s = pia_map_new(0, NULL);" result
         else
           let array = temp ctx.emitter "items" in
           emitf ctx.emitter "PValue %s[%d] = { %s };" array (count * 2)
             (String.concat ", " flat_names);
           emitf ctx.emitter "PValue %s = pia_map_new(%d, %s);" result count
             array);
        result
    | Mir_types.Tuple items ->
        let item_names = List.map (gen_mir_expression ctx) items in
        let result = temp ctx.emitter "tuple" in
        let count = List.length item_names in
        (if count = 0 then
           emitf ctx.emitter "PValue %s = pia_tuple(0, NULL);" result
         else
           let array = temp ctx.emitter "items" in
           emitf ctx.emitter "PValue %s[%d] = { %s };" array count
             (String.concat ", " item_names);
           emitf ctx.emitter "PValue %s = pia_tuple(%d, %s);" result count array);
        result
    | Mir_types.Field (record, field_name) ->
        let record_name = gen_mir_expression ctx record in
        let result = temp ctx.emitter "field" in
        emitf ctx.emitter "PValue %s = pia_field(%s, %s);" result record_name
          (c_string field_name);
        result
    | Mir_types.Binary (operator, left, right) ->
        gen_mir_binary ctx operator left right
    | Mir_types.Unary (operator, operand) ->
        let operand_name = gen_mir_expression ctx operand in
        let result = temp ctx.emitter "unary" in
        (match operator with
        | Ast.Not ->
            emitf ctx.emitter "PValue %s = pia_bool(!pia_truth(%s));" result
              operand_name
        | Ast.Negate ->
            emitf ctx.emitter "PValue %s = pia_neg(%s);" result operand_name
        | Ast.BitNot ->
            emitf ctx.emitter "PValue %s = pia_bitnot(%s);" result operand_name);
        result
    | Mir_types.Raise operand ->
        let operand_name = gen_mir_expression ctx operand in
        let result = temp ctx.emitter "raise" in
        emitf ctx.emitter "PValue %s = pia_raise(%s);" result operand_name;
        result
    | Mir_types.Index (collection, index) ->
        let collection_name = gen_mir_expression ctx collection in
        let index_name = gen_mir_expression ctx index in
        let result = temp ctx.emitter "index" in
        emitf ctx.emitter "PValue %s = pia_index(%s, %s);" result
          collection_name index_name;
        result
    | Mir_types.Call (callee, arguments) -> S.gen_mir_call ctx callee arguments
    | Mir_types.CallIndirect (callee, arguments) ->
        S.gen_mir_indirect_call ctx callee arguments
    | Mir_types.Conditional (condition, then_value, else_value) ->
        let condition_name = gen_mir_expression ctx condition in
        let result = temp ctx.emitter "conditional" in
        emitf ctx.emitter "PValue %s;" result;
        emitf ctx.emitter "if (pia_truth(%s)) {" condition_name;
        let then_name = gen_mir_expression ctx then_value in
        emitf ctx.emitter "%s = %s;" result then_name;
        emit ctx.emitter "}";
        emit ctx.emitter "else {";
        let else_name = gen_mir_expression ctx else_value in
        emitf ctx.emitter "%s = %s;" result else_name;
        emit ctx.emitter "}";
        result
    | Mir_types.Closure closure ->
        gen_closure ctx (Mir_convert.to_hir_mir_closure_decl closure)
    | Mir_types.Match (match_scrutinee, match_cases) ->
        S.gen_match_ast ctx match_scrutinee
          (S.prepare_mir_cases ctx match_cases)
    | Mir_types.Try (try_body, try_cases) ->
        let result = temp ctx.emitter "try" in
        let frame = temp ctx.emitter "exn_frame" in
        let caught = temp ctx.emitter "caught" in
        let catch_done = temp ctx.emitter "catch_done" in
        emitf ctx.emitter "PValue %s = pia_unit();" result;
        emitf ctx.emitter "PiaExnFrame %s;" frame;
        emitf ctx.emitter "PValue %s = pia_unit();" caught;
        emitf ctx.emitter "%s.value = pia_unit();" frame;
        emitf ctx.emitter "%s.prev = pia_exn_top;" frame;
        emitf ctx.emitter "pia_exn_top = &%s;" frame;
        emitf ctx.emitter "if (setjmp(%s.env) == 0) {" frame;
        ctx.emitter.exn_frames <- frame :: ctx.emitter.exn_frames;
        S.emit_mir_block_value ctx try_body result;
        (match ctx.emitter.exn_frames with
        | _ :: rest -> ctx.emitter.exn_frames <- rest
        | [] -> ());
        emitf ctx.emitter "pia_exn_top = %s.prev;" frame;
        emit ctx.emitter "}";
        emit ctx.emitter "else {";
        emitf ctx.emitter "%s = %s.value;" caught frame;
        emitf ctx.emitter "pia_exn_top = %s.prev;" frame;
        emitf ctx.emitter "int %s = 0;" catch_done;
        emitf ctx.emitter "if (pia_is_cancelled_exception(%s)) {} else {" caught;
        ctx.emitter.exn_frames <- frame :: ctx.emitter.exn_frames;
        S.gen_mir_match_cases ctx caught result catch_done
          (S.prepare_mir_cases ctx try_cases);
        (match ctx.emitter.exn_frames with
        | _ :: rest -> ctx.emitter.exn_frames <- rest
        | [] -> ());
        emit ctx.emitter "}";
        emitf ctx.emitter "if (!%s) pia_raise(%s);" catch_done caught;
        emit ctx.emitter "}";
        result
    | Mir_types.FString parts ->
        (* Linear assembly through the runtime string builder
           instead of repeated pia_add (quadratic copying). *)
        let result = temp ctx.emitter "fstring" in
        let builder = temp ctx.emitter "fstring_builder" in
        emitf ctx.emitter "PValue %s = pia_builder_new();" builder;
        List.iter
          (fun part ->
            let piece =
              match part with
              | Mir_types.FLiteral text -> S.literal_string ctx.emitter text
              | Mir_types.FExpression mir_expression ->
                  let value = gen_mir_expression ctx mir_expression in
                  let rendered = temp ctx.emitter "rendered" in
                  emitf ctx.emitter "PValue %s = pia_to_str(%s);" rendered value;
                  rendered
            in
            emitf ctx.emitter "pia_builder_push(%s, %s);" builder piece)
          parts;
        emitf ctx.emitter "PValue %s = pia_builder_build(%s);" result builder;
        result
    | Mir_types.TryFinally (try_body, try_cases, try_finalizer) ->
        S.gen_try_finally_mir ctx try_body try_cases try_finalizer

  and gen_mir_binary (ctx : Cgen_context.t) operator left right =
    match operator with
    | Ast.And ->
        let result = temp ctx.emitter "and" in
        let left_name = gen_mir_expression ctx left in
        emitf ctx.emitter "PValue %s = pia_bool(0);" result;
        emitf ctx.emitter "if (pia_truth(%s)) {" left_name;
        let right_name = gen_mir_expression ctx right in
        emitf ctx.emitter "%s = pia_bool(pia_truth(%s));" result right_name;
        emit ctx.emitter "}";
        result
    | Ast.Or ->
        let result = temp ctx.emitter "or" in
        let left_name = gen_mir_expression ctx left in
        emitf ctx.emitter "PValue %s = pia_bool(1);" result;
        emitf ctx.emitter "if (!pia_truth(%s)) {" left_name;
        let right_name = gen_mir_expression ctx right in
        emitf ctx.emitter "%s = pia_bool(pia_truth(%s));" result right_name;
        emit ctx.emitter "}";
        result
    | _ ->
        let left_name = gen_mir_expression ctx left in
        let right_name = gen_mir_expression ctx right in
        let result = temp ctx.emitter "binary" in
        let runtime =
          match operator with
          | Ast.Add -> Printf.sprintf "pia_add(%s, %s)" left_name right_name
          | Ast.Subtract ->
              Printf.sprintf "pia_arith(%s, %s, 2)" left_name right_name
          | Ast.Multiply ->
              Printf.sprintf "pia_arith(%s, %s, 3)" left_name right_name
          | Ast.Divide ->
              Printf.sprintf "pia_arith(%s, %s, 5)" left_name right_name
          | Ast.Modulo ->
              Printf.sprintf "pia_arith(%s, %s, 4)" left_name right_name
          | Ast.Equal ->
              Printf.sprintf "pia_bool(pia_equal(%s, %s))" left_name right_name
          | Ast.NotEqual ->
              Printf.sprintf "pia_bool(!pia_equal(%s, %s))" left_name right_name
          | Ast.Less ->
              Printf.sprintf "pia_bool(pia_compare(%s, %s) < 0)" left_name
                right_name
          | Ast.LessEqual ->
              Printf.sprintf "pia_bool(pia_compare(%s, %s) <= 0)" left_name
                right_name
          | Ast.Greater ->
              Printf.sprintf "pia_bool(pia_compare(%s, %s) > 0)" left_name
                right_name
          | Ast.GreaterEqual ->
              Printf.sprintf "pia_bool(pia_compare(%s, %s) >= 0)" left_name
                right_name
          | Ast.In -> Printf.sprintf "pia_in(%s, %s)" left_name right_name
          | Ast.BitAnd ->
              Printf.sprintf "pia_bitwise(%s, %s, 0)" left_name right_name
          | Ast.BitOr ->
              Printf.sprintf "pia_bitwise(%s, %s, 1)" left_name right_name
          | Ast.BitXor ->
              Printf.sprintf "pia_bitwise(%s, %s, 2)" left_name right_name
          | Ast.Shl ->
              Printf.sprintf "pia_bitwise(%s, %s, 3)" left_name right_name
          | Ast.Shr ->
              Printf.sprintf "pia_bitwise(%s, %s, 4)" left_name right_name
          | Ast.And | Ast.Or -> assert false
        in
        emitf ctx.emitter "PValue %s = %s;" result runtime;
        result

  and gen_closure (ctx : Cgen_context.t) closure =
    let converted =
      Mir_mono.convert_closure
        ~dictionary_captures:ctx.emitter.current_dictionary_params
        ~mono_resolver:
          (mono_clone_for ctx.emitter ctx.registry ctx.current_module)
        closure
    in
    emit_converted_closure ctx converted

  and emit_converted_closure (ctx : Cgen_context.t) converted =
    let closure_name = temp ctx.emitter "closure_fn" in
    let param_names =
      List.map (fun param -> param.Mir_types.name) converted.Mir_types.params
    in
    let captures = converted.Mir_types.environment in
    let saved_output = ctx.emitter.output in
    let saved_exn_frames = ctx.emitter.exn_frames in
    let saved_finalizers = ctx.emitter.finalizers in
    let saved_function_name = ctx.emitter.current_function_name in
    let saved_param_names = ctx.emitter.current_param_names in
    let saved_no_tail_depth = ctx.emitter.no_tail_call_depth in
    let generated_body = Buffer.create 1024 in
    ctx.emitter.output <- generated_body;
    let segment_state = Cgen_emitter.begin_aux_segment ctx.emitter in
    ctx.emitter.exn_frames <- [];
    ctx.emitter.finalizers <- [];
    ctx.emitter.current_function_name <- None;
    ctx.emitter.current_param_names <- [];
    ctx.emitter.no_tail_call_depth <- saved_no_tail_depth + 1;
    let result = temp ctx.emitter "closure_result" in
    emitf ctx.emitter "PValue %s = pia_unit();" result;
    S.emit_mir_block_value ctx
      (S.finish_mir_block ctx converted.Mir_types.body)
      result;
    let rendered_body = Buffer.contents generated_body in
    ctx.emitter.output <- saved_output;
    Cgen_emitter.end_aux_segment ctx.emitter segment_state;
    ctx.emitter.exn_frames <- saved_exn_frames;
    ctx.emitter.finalizers <- saved_finalizers;
    ctx.emitter.current_function_name <- saved_function_name;
    ctx.emitter.current_param_names <- saved_param_names;
    ctx.emitter.no_tail_call_depth <- saved_no_tail_depth;
    emitf_aux ctx.emitter
      "PIA_WEAK PValue %s(PValue *pia_args, void *pia_env) {" closure_name;
    emit_aux ctx.emitter "    pia_stack_check();";
    if captures = [] then emit_aux ctx.emitter "    (void)pia_env;"
    else emit_aux ctx.emitter "    PValue **pia_captures = (PValue **)pia_env;";
    if param_names = [] then emit_aux ctx.emitter "    (void)pia_args;";
    List.iteri
      (fun index name ->
        let cell = local_name name in
        let arg_name = Printf.sprintf "pia_args[%d]" index in
        emitf_aux ctx.emitter "    PValue *%s = pia_alloc();" cell;
        emitf_aux ctx.emitter "    *%s = %s;" cell arg_name;
        emitf_aux ctx.emitter "    pia_gc_write_barrier(%s, sizeof(PValue));"
          cell)
      param_names;
    List.iteri
      (fun index name ->
        emitf_aux ctx.emitter "    PValue *%s = pia_captures[%d];"
          (local_name name) index)
      captures;
    let segment_id =
      match segment_state with segment_id, _, _ -> segment_id
    in
    Cgen_emitter.append_aux_segment ctx.emitter segment_id rendered_body;
    emitf_aux ctx.emitter "    return %s;" result;
    emit_aux ctx.emitter "}";
    let result_name = temp ctx.emitter "closure" in
    let capture_array = temp ctx.emitter "closure_captures" in
    let count = List.length captures in
    emitf ctx.emitter "PValue %s(PValue *, void *);" closure_name;
    (if count = 0 then
       emitf ctx.emitter "PValue %s = pia_closure(%s, NULL, 0);" result_name
         closure_name
     else
       let rendered_captures =
         String.concat ", " (List.map local_name captures)
       in
       emitf ctx.emitter "PValue *%s[%d] = { %s };" capture_array count
         rendered_captures;
       emitf ctx.emitter "PValue %s = pia_closure(%s, %s, %d);" result_name
         closure_name capture_array count);
    result_name
end
