open Cgen_emitter
open Cgen_mono
open Cgen_decls

module Literals = Cgen_literals.Make (struct
  type nonrec emitter = emitter

  let temp = temp
  let emit = emit
end)

module Patterns = Cgen_patterns.Make (struct
  type nonrec emitter = emitter

  let temp = temp
  let emit = emit
  let literal_string = Literals.literal_string
end)

let rec gen_expression emitter registry current_module expression =
  let expression =
    Mir_erase.erase_expression_types
      (Mir_ssa.ssa_rename_expression
         (Mir_mono.rewrite_function_value_expression
            (mono_clone_for emitter registry current_module)
            (optimize_expression_named emitter current_module
               (Mir_mono.rewrite_expression
                  (mono_clone_for emitter registry current_module)
                  (Mir_mono.lower_expression expression)))))
  in
  gen_mir_expression emitter registry current_module expression

and gen_mir_expression emitter registry current_module expression =
  (* Direct emission from MIR nodes (typed-IR path): the common scrutinee
     shapes are emitted here without any Hir/Ast conversion; complex
     subtrees fall back to the established Ast emitter via conversion of
     just that subtree. Temp naming and runtime calls mirror
     the corresponding Ast arms exactly so generated C is unchanged. *)
  match expression.Mir_types.node with
  | Mir_types.Literal literal -> Literals.gen_literal emitter literal
  | Mir_types.Variable name ->
      let result = temp emitter "var" in
      let rendered_name =
        if
          find_in registry.Check_registry.functions name <> None
          || is_mono_clone emitter name
        then "pia_function(" ^ function_pointer_name name ^ ")"
        else if String.contains name ':' then value_name name
        else if name = "None" || name = "Some" || name = "Ok" || name = "Err"
        then
          Check_error.fail ~code:"E_CODEGEN" ~message:"constructor used without call"
            ()
        else local_value name
      in
      emitf emitter "PValue %s = %s;" result rendered_name;
      result
  | Mir_types.Constructor name ->
      gen_mir_named_call emitter registry current_module name []
  | Mir_types.ConstructorValue _ ->
      Check_error.fail ~code:"E_CODEGEN" ~message:"unexpanded constructor value" ()
  | Mir_types.List items ->
      let item_names = List.map (gen_mir_expression emitter registry current_module) items in
      let result = temp emitter "list" in
      let count = List.length item_names in
      (if count = 0 then emitf emitter "PValue %s = pia_list(0, NULL);" result
       else
         let array = temp emitter "items" in
         emitf emitter "PValue %s[%d] = { %s };" array count
           (String.concat ", " item_names);
         emitf emitter "PValue %s = pia_list(%d, %s);" result count array);
      result
  | Mir_types.Tuple items ->
      let item_names = List.map (gen_mir_expression emitter registry current_module) items in
      let result = temp emitter "tuple" in
      let count = List.length item_names in
      (if count = 0 then emitf emitter "PValue %s = pia_tuple(0, NULL);" result
       else
         let array = temp emitter "items" in
         emitf emitter "PValue %s[%d] = { %s };" array count
           (String.concat ", " item_names);
         emitf emitter "PValue %s = pia_tuple(%d, %s);" result count array);
      result
  | Mir_types.Field (record, field_name) ->
      let record_name = gen_mir_expression emitter registry current_module record in
      let result = temp emitter "field" in
      emitf emitter "PValue %s = pia_field(%s, %s);" result record_name
        (c_string field_name);
      result
  | Mir_types.Binary (operator, left, right) ->
      gen_mir_binary emitter registry current_module operator left right
  | Mir_types.Unary (operator, operand) ->
      let operand_name = gen_mir_expression emitter registry current_module operand in
      let result = temp emitter "unary" in
      (match operator with
      | Ast.Not ->
          emitf emitter "PValue %s = pia_bool(!pia_truth(%s));" result operand_name
      | Ast.Negate ->
          emitf emitter "PValue %s = pia_neg(%s);" result operand_name);
      result
  | Mir_types.Raise operand ->
      let operand_name = gen_mir_expression emitter registry current_module operand in
      let result = temp emitter "raise" in
      emitf emitter "PValue %s = pia_raise(%s);" result operand_name;
      result
  | Mir_types.Index (collection, index) ->
      let collection_name = gen_mir_expression emitter registry current_module collection in
      let index_name = gen_mir_expression emitter registry current_module index in
      let result = temp emitter "index" in
      emitf emitter "PValue %s = pia_index(%s, %s);" result collection_name index_name;
      result
  | Mir_types.Call (callee, arguments) ->
      gen_mir_call emitter registry current_module callee arguments
  | Mir_types.CallIndirect (callee, arguments) ->
      gen_mir_indirect_call emitter registry current_module callee arguments
  | Mir_types.Conditional (condition, then_value, else_value) ->
      let condition_name =
        gen_mir_expression emitter registry current_module condition
      in
      let result = temp emitter "conditional" in
      emitf emitter "PValue %s;" result;
      emitf emitter "if (pia_truth(%s)) {" condition_name;
      let then_name = gen_mir_expression emitter registry current_module then_value in
      emitf emitter "%s = %s;" result then_name;
      emit emitter "}";
      emit emitter "else {";
      let else_name = gen_mir_expression emitter registry current_module else_value in
      emitf emitter "%s = %s;" result else_name;
      emit emitter "}";
      result
  | Mir_types.Closure closure ->
      gen_closure emitter registry current_module
        (Mir_convert.to_hir_mir_closure_decl closure)
  | Mir_types.Match (match_scrutinee, match_cases) ->
      gen_match_ast emitter registry current_module match_scrutinee
        (prepare_mir_cases emitter registry current_module match_cases)
  | Mir_types.Try (try_body, try_cases) ->
      let result = temp emitter "try" in
      let frame = temp emitter "exn_frame" in
      let caught = temp emitter "caught" in
      let catch_done = temp emitter "catch_done" in
      emitf emitter "PValue %s = pia_unit();" result;
      emitf emitter "PiaExnFrame %s;" frame;
      emitf emitter "PValue %s = pia_unit();" caught;
      emitf emitter "%s.value = pia_unit();" frame;
      emitf emitter "%s.prev = pia_exn_top;" frame;
      emitf emitter "pia_exn_top = &%s;" frame;
      emitf emitter "if (setjmp(%s.env) == 0) {" frame;
      emitter.exn_frames <- frame :: emitter.exn_frames;
      emit_mir_block_value emitter registry current_module try_body result;
      (match emitter.exn_frames with
      | _ :: rest -> emitter.exn_frames <- rest
      | [] -> ());
      emitf emitter "pia_exn_top = %s.prev;" frame;
      emit emitter "}";
      emit emitter "else {";
      emitf emitter "%s = %s.value;" caught frame;
      emitf emitter "pia_exn_top = %s.prev;" frame;
      emitf emitter "int %s = 0;" catch_done;
      emitter.exn_frames <- frame :: emitter.exn_frames;
      gen_mir_match_cases emitter registry current_module caught result
        catch_done
        (prepare_mir_cases emitter registry current_module try_cases);
      (match emitter.exn_frames with
      | _ :: rest -> emitter.exn_frames <- rest
      | [] -> ());
      emitf emitter "if (!%s) pia_raise(%s);" catch_done caught;
      emit emitter "}";
      result
  | Mir_types.FString parts ->
      let result = temp emitter "fstring" in
      emitf emitter "PValue %s = pia_str(\"\");" result;
      List.iter
        (fun part ->
          let piece =
            match part with
            | Mir_types.FLiteral text -> Literals.literal_string emitter text
            | Mir_types.FExpression mir_expression ->
                let value =
                  gen_mir_expression emitter registry current_module mir_expression
                in
                let rendered = temp emitter "rendered" in
                emitf emitter "PValue %s = pia_to_str(%s);" rendered value;
                rendered
          in
          let appended = temp emitter "append" in
          emitf emitter "PValue %s = pia_add(%s, %s);" appended result piece;
          emitf emitter "%s = %s;" result appended)
        parts;
      result
  | Mir_types.TryFinally (try_body, try_cases, try_finalizer) ->
      gen_try_finally_mir emitter registry current_module try_body try_cases
        try_finalizer

and gen_mir_binary emitter registry current_module operator left right =
  match operator with
  | Ast.And ->
      let result = temp emitter "and" in
      let left_name = gen_mir_expression emitter registry current_module left in
      emitf emitter "PValue %s = pia_bool(0);" result;
      emitf emitter "if (pia_truth(%s)) {" left_name;
      let right_name = gen_mir_expression emitter registry current_module right in
      emitf emitter "%s = pia_bool(pia_truth(%s));" result right_name;
      emit emitter "}";
      result
  | Ast.Or ->
      let result = temp emitter "or" in
      let left_name = gen_mir_expression emitter registry current_module left in
      emitf emitter "PValue %s = pia_bool(1);" result;
      emitf emitter "if (!pia_truth(%s)) {" left_name;
      let right_name = gen_mir_expression emitter registry current_module right in
      emitf emitter "%s = pia_bool(pia_truth(%s));" result right_name;
      emit emitter "}";
      result
  | _ ->
      let left_name = gen_mir_expression emitter registry current_module left in
      let right_name = gen_mir_expression emitter registry current_module right in
      let result = temp emitter "binary" in
      let runtime =
        match operator with
        | Ast.Add -> Printf.sprintf "pia_add(%s, %s)" left_name right_name
        | Ast.Subtract -> Printf.sprintf "pia_arith(%s, %s, 2)" left_name right_name
        | Ast.Multiply -> Printf.sprintf "pia_arith(%s, %s, 3)" left_name right_name
        | Ast.Divide -> Printf.sprintf "pia_arith(%s, %s, 5)" left_name right_name
        | Ast.Modulo -> Printf.sprintf "pia_arith(%s, %s, 4)" left_name right_name
        | Ast.Equal -> Printf.sprintf "pia_bool(pia_equal(%s, %s))" left_name right_name
        | Ast.NotEqual ->
            Printf.sprintf "pia_bool(!pia_equal(%s, %s))" left_name right_name
        | Ast.Less ->
            Printf.sprintf "pia_bool(pia_compare(%s, %s) < 0)" left_name right_name
        | Ast.LessEqual ->
            Printf.sprintf "pia_bool(pia_compare(%s, %s) <= 0)" left_name right_name
        | Ast.Greater ->
            Printf.sprintf "pia_bool(pia_compare(%s, %s) > 0)" left_name right_name
        | Ast.GreaterEqual ->
            Printf.sprintf "pia_bool(pia_compare(%s, %s) >= 0)" left_name right_name
        | Ast.In -> Printf.sprintf "pia_in(%s, %s)" left_name right_name
        | Ast.And | Ast.Or -> assert false
      in
      emitf emitter "PValue %s = %s;" result runtime;
      result


and gen_mir_named_call emitter registry current_module name
    (arguments : Mir_types.mir_argument list) =
  let render_plain_argument (argument : Mir_types.mir_argument) =
    gen_mir_expression emitter registry current_module argument.value
  in
  let render_dictionary_argument (argument : Mir_types.mir_argument) =
    match argument.value.node with
    | Mir_types.Variable dict_name -> local_value dict_name
    | Mir_types.Literal (Ast.StringLiteral key) ->
        render_dictionary_from_key emitter registry key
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
    if checked_kind_dispatch then
      let explicit_count = List.length arguments - 1 in
      let explicit = take explicit_count arguments in
      let dictionary = drop explicit_count arguments in
      List.map render_plain_argument explicit
      @ List.map render_dictionary_argument dictionary
    else
      let func =
        match find_in registry.Check_registry.functions name with
        | Some func -> Some func
        | None ->
            find_in registry.Check_registry.functions
              (constructor_key current_module name)
      in
      match func with
      | Some func ->
          let explicit_count = List.length func.func_params in
          let dictionary_count =
            List.length (Check_traits.trait_dictionary_requirements registry func)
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
      | None -> List.map render_plain_argument arguments
  in
  emit_named_call_result emitter registry current_module name rendered_arguments

and gen_mir_call emitter registry current_module callee
    (arguments : Mir_types.mir_argument list) =
  match callee.node with
  | Mir_types.Constructor name ->
      let key = constructor_key current_module name in
      let argument_names =
        List.map
          (fun (argument : Mir_types.mir_argument) ->
            gen_mir_expression emitter registry current_module argument.value)
          arguments
      in
      let result = temp emitter "call" in
      if key = "Some" then (
        let array = temp emitter "args" in
        emitf emitter "PValue %s[1] = { %s };" array (List.hd argument_names);
        emitf emitter "PValue %s = pia_enum_new(\"Some\", 1, %s);" result array)
      else if key = "None" then
        emitf emitter "PValue %s = pia_enum_new(\"None\", 0, NULL);" result
      else if key = "Ok" then (
        let array = temp emitter "args" in
        emitf emitter "PValue %s[1] = { %s };" array (List.hd argument_names);
        emitf emitter "PValue %s = pia_enum_new(\"Ok\", 1, %s);" result array)
      else if key = "Err" then (
        let array = temp emitter "args" in
        emitf emitter "PValue %s[1] = { %s };" array (List.hd argument_names);
        emitf emitter "PValue %s = pia_enum_new(\"Err\", 1, %s);" result array)
      else
        emitf emitter "PValue %s = %s(%s);" result (constructor_name key)
          (String.concat ", " argument_names);
      result
  | Mir_types.Variable name ->
      gen_mir_named_call emitter registry current_module name arguments
  | _ -> gen_mir_indirect_call emitter registry current_module callee arguments

and gen_mir_indirect_call emitter registry current_module callee
    (arguments : Mir_types.mir_argument list) =
  let callee_name = gen_mir_expression emitter registry current_module callee in
  let render_plain_argument (argument : Mir_types.mir_argument) =
    gen_mir_expression emitter registry current_module argument.value
  in
  let render_dictionary_value (value : Mir_types.mir_expression) =
    match value.node with
    | Mir_types.Variable dict_name -> local_value dict_name
    | Mir_types.Literal (Ast.StringLiteral key) ->
        let result = temp emitter "dictionary" in
        emitf emitter "PValue %s = pia_dictionary_from_dispatch_name(%s);"
          result (c_string key);
        result
    | _ -> gen_mir_expression emitter registry current_module value
  in
  let render_argument (argument : Mir_types.mir_argument) =
    if argument.name = Some "__pia_dictionary" then
      render_dictionary_value argument.value
    else render_plain_argument argument
  in
  let argument_names = List.map render_argument arguments in
  let result = temp emitter "indirect_call" in
  let count = List.length argument_names in
  (if count = 0 then
     emitf emitter "PValue %s = pia_indirect_call(%s, NULL);" result callee_name
   else
     let array = temp emitter "args" in
     emitf emitter "PValue %s[%d] = { %s };" array count
       (String.concat ", " argument_names);
     emitf emitter "PValue %s = pia_indirect_call(%s, %s);" result callee_name
       array);
  result

and gen_closure emitter registry current_module closure =
  let converted =
    Mir_mono.convert_closure ~dictionary_captures:emitter.current_dictionary_params
      ~mono_resolver:(mono_clone_for emitter registry current_module)
      closure
  in
  emit_converted_closure emitter registry current_module converted

and emit_converted_closure emitter registry current_module converted =
  let closure_name = temp emitter "closure_fn" in
  let param_names =
    List.map (fun param -> param.Mir_types.name) converted.Mir_types.params
  in
  let captures = converted.Mir_types.environment in
  let saved_output = emitter.output in
  let saved_exn_frames = emitter.exn_frames in
  let saved_finalizers = emitter.finalizers in
  let generated_body = Buffer.create 1024 in
  emitter.output <- generated_body;
  emitter.exn_frames <- [];
  emitter.finalizers <- [];
  let result = temp emitter "closure_result" in
  emitf emitter "PValue %s = pia_unit();" result;
  emit_mir_block_value emitter registry current_module
    (finish_mir_block emitter registry current_module
       converted.Mir_types.body)
    result;
  let rendered_body = Buffer.contents generated_body in
  emitter.output <- saved_output;
  emitter.exn_frames <- saved_exn_frames;
  emitter.finalizers <- saved_finalizers;
  emitf_aux emitter "PIA_WEAK PValue %s(PValue *pia_args, void *pia_env) {" closure_name;
  if captures = [] then emit_aux emitter "    (void)pia_env;"
  else emit_aux emitter "    PValue **pia_captures = (PValue **)pia_env;";
  if param_names = [] then emit_aux emitter "    (void)pia_args;";
  List.iteri
    (fun index name ->
      let cell = local_name name in
      let arg_name = Printf.sprintf "pia_args[%d]" index in
      emitf_aux emitter "    PValue *%s = pia_alloc();" cell;
      emitf_aux emitter "    *%s = %s;" cell arg_name)
    param_names;
  List.iteri
    (fun index name ->
      emitf_aux emitter "    PValue *%s = pia_captures[%d];" (local_name name)
        index)
    captures;
  Buffer.add_string emitter.auxiliary rendered_body;
  if
    rendered_body = ""
    || rendered_body.[String.length rendered_body - 1] <> '\n'
  then Buffer.add_char emitter.auxiliary '\n';
  emitf_aux emitter "    return %s;" result;
  emit_aux emitter "}";
  let result_name = temp emitter "closure" in
  let capture_array = temp emitter "closure_captures" in
  let count = List.length captures in
  emitf emitter "PValue %s(PValue *, void *);" closure_name;
  (if count = 0 then
     emitf emitter "PValue %s = pia_closure(%s, NULL, 0);" result_name
       closure_name
   else
     let rendered_captures =
       String.concat ", " (List.map local_name captures)
     in
     emitf emitter "PValue *%s[%d] = { %s };" capture_array count
       rendered_captures;
     emitf emitter "PValue %s = pia_closure(%s, %s, %d);" result_name
       closure_name capture_array count);
  result_name

and render_dictionary_from_key emitter registry key =
        let result = temp emitter "dictionary" in
        emitf emitter "PValue %s = pia_dictionary_from_dispatch_name(%s);"
          result (c_string key);
        let matching =
          Hashtbl.fold
            (fun trait_key impls accumulated ->
              if accumulated <> None then accumulated
              else
                let methods =
                  match find_in registry.Check_registry.traits trait_key with
                  | Some trait ->
                      List.map
                        (fun trait_method ->
                          trait_method.Check_registry.trait_method_name)
                        trait.trait_methods
                  | None -> []
                in
                List.find_opt
                  (fun impl ->
                    List.exists
                      (fun method_name ->
                        Check_traits.trait_dispatch_name
                          ~type_args:impl.Check_registry.impl_trait_type_args trait_key
                          method_name
                        = key)
                      methods)
                  impls
                |> Option.map (fun impl -> (trait_key, impl)))
            registry.Check_registry.trait_impls None
        in
        (match matching with
        | None -> ()
        | Some (trait_key, impl) ->
            let rendered_type_args =
              Check_traits.rendered_type_args impl.Check_registry.impl_trait_type_args
            in
            emitf emitter "pia_dictionary_set_rendered_type_args(%s, %s);"
              result
              (c_string rendered_type_args);
            emitf emitter "pia_dictionary_set_key(%s, %s);" result
              (c_string impl.Check_registry.impl_type_key);
            let methods =
              match find_in registry.Check_registry.traits trait_key with
              | Some trait ->
                  List.map
                    (fun trait_method -> trait_method.Check_registry.trait_method_name)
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
                emitf emitter "pia_dictionary_add_target(%s, %s);" result
                  (c_string target))
              methods;
            List.iter
              (fun (name, type_) ->
                let rendered_type = Check_traits.trait_type_key type_ in
                emitf emitter "pia_dictionary_add_associated_type(%s, %s, %s);"
                  result (c_string name) (c_string rendered_type);
                let nested = temp emitter "nested_dictionary" in
                let nested_key = "Self::" ^ name in
                emitf emitter
                  "PValue %s = pia_dictionary_from_dispatch_name(%s);" nested
                  (c_string nested_key);
                emitf emitter "pia_dictionary_set_rendered_type_args(%s, %s);"
                  nested
                  (c_string rendered_type_args);
                emitf emitter "pia_dictionary_add_associated_type(%s, %s, %s);"
                  nested (c_string name) (c_string rendered_type);
                emitf emitter "pia_dictionary_add_nested(%s, %s);" result nested)
              impl.Check_registry.impl_associated_types);
        result


and emit_named_call_result emitter registry current_module name argument_names =
  let result = temp emitter "call" in
  match name with
  | "__print" ->
      emitf emitter "PValue %s = pia_print(%s);" result
        (String.concat ", " argument_names);
      result
  | "__secure_log" ->
      emitf emitter "PValue %s = pia_secure_log(%s);" result
        (String.concat ", " argument_names);
      result
  | "__read_file" ->
      emitf emitter "PValue %s = pia_read_file(%s);" result
        (String.concat ", " argument_names);
      result
  | "__write_file" ->
      emitf emitter "PValue %s = pia_write_file(%s);" result
        (String.concat ", " argument_names);
      result
  | "__get_env" ->
      emitf emitter "PValue %s = pia_get_env(%s);" result
        (String.concat ", " argument_names);
      result
  | "__now" ->
      emitf emitter "PValue %s = pia_now(%s);" result
        (String.concat ", " argument_names);
      result
  | "__random_int" ->
      emitf emitter "PValue %s = pia_random_int(%s);" result
        (String.concat ", " argument_names);
      result
  | "__read_line" ->
      emitf emitter "PValue %s = pia_read_line(%s);" result
        (String.concat ", " argument_names);
      result
  | "len" ->
      emitf emitter "PValue %s = pia_len_value(%s);" result
        (String.concat ", " argument_names);
      result
  | name when String.starts_with ~prefix:"__trait_dispatch_" name ->
      emitf emitter "PValue %s = %s(%s);" result (mangle name)
        (String.concat ", " argument_names);
      result
  | "clone" ->
      emitf emitter "PValue %s = pia_clone(%s);" result
        (String.concat ", " argument_names);
      result
  | "to_str" ->
      emitf emitter "PValue %s = pia_to_str(%s);" result
        (String.concat ", " argument_names);
      result
  | "to_int" ->
      emitf emitter "PValue %s = pia_to_int(%s);" result
        (String.concat ", " argument_names);
      result
  | "to_float" ->
      emitf emitter "PValue %s = pia_to_float(%s);" result
        (String.concat ", " argument_names);
      result
  | "panic" ->
      emitf emitter "PValue %s = pia_panic(%s);" result
        (String.concat ", " argument_names);
      result
  | "assert" ->
      let condition = List.nth argument_names 0 in
      let message =
        if List.length argument_names = 2 then List.nth argument_names 1
        else Literals.literal_string emitter "assertion failed"
      in
      emitf emitter "PValue %s = pia_assert(%s, %s);" result condition message;
      result
  | "declassify" ->
      let value = List.nth argument_names 0 in
      let reason =
        if List.length argument_names >= 2 then List.nth argument_names 1
        else Literals.literal_string emitter ""
      in
      let authority =
        if List.length argument_names >= 3 then List.nth argument_names 2
        else Literals.literal_string emitter ""
      in
      emitf emitter "PValue %s = pia_declassify(%s, %s, %s);" result value
        reason authority;
      result
  | _ ->
      let key = constructor_key current_module name in
      if find_in registry.Check_registry.constructors key <> None then (
        emitf emitter "PValue %s = %s(%s);" result (constructor_name key)
          (String.concat ", " argument_names);
        result)
      else if find_in registry.Check_registry.functions key <> None then (
        emitf emitter "PValue %s = %s(%s);" result (func_name key)
          (String.concat ", " argument_names);
        result)
      else if List.mem "mono" (String.split_on_char '_' key) then (
        emitf emitter "PValue %s = %s(%s);" result (func_name key)
          (String.concat ", " argument_names);
        result)
      else if key = "None" then (
        emitf emitter "PValue %s = pia_enum_new(\"None\", 0, NULL);" result;
        result)
      else if key = "Some" || key = "Ok" || key = "Err" then (
        let array = temp emitter "args" in
        emitf emitter "PValue %s[1] = { %s };" array (List.hd argument_names);
        emitf emitter "PValue %s = pia_enum_new(%s, 1, %s);" result
          (c_string (constructor_short key))
          array;
        result)
      else
        Check_error.fail ~code:"E_CODEGEN"
          ~message:("unknown call target `" ^ name ^ "`")
          ()


and prepare_mir_cases emitter registry current_module
    (cases : Mir_types.mir_case list) =
  List.map
    (fun case ->
      let case = optimize_case_named emitter current_module case in
      let guard =
        Option.map
          (fun guard ->
            Mir_erase.erase_expression_types
              (Mir_ssa.ssa_rename_expression
                 (Mir_mono.rewrite_function_value_expression
                    (mono_clone_for emitter registry current_module)
                    (optimize_expression_named emitter current_module
                       (Mir_mono.rewrite_expression
                          (mono_clone_for emitter registry current_module)
                          guard)))))
          case.guard
      in
      let body =
        Mir_erase.erase_block_types
          (Mir_dce.eliminate_dead_code
             (Mir_ssa.ssa_rename_block
                (Mir_mono.rewrite_aliased_function_values
                   (mono_clone_for emitter registry current_module)
                   (Mir_mono.rewrite_calls
                      (mono_clone_for emitter registry current_module)
                      (optimize_block_named emitter current_module
                         (Mir_mono.rewrite_function_values
                            (mono_clone_for emitter registry current_module)
                            case.body))))))
      in
      { Cgen_match.pattern = case.pattern; guard; body; span = case.span })
    cases

and gen_mir_match_cases emitter registry current_module scrut result done_name
    cases =
  let module Match_cases_mir = Cgen_match.MakeMirGuard (struct
    let emit = emit emitter
    let emitf fmt = Cgen_emitter.emitf emitter fmt

    let emit_pattern scrut pattern success =
      Patterns.emit_pattern emitter registry scrut pattern success

    let emit_block_value statements result =
      emit_mir_block_value emitter registry current_module statements result

    let gen_expression_mir expression =
      gen_mir_expression emitter registry current_module expression
  end) in
  Match_cases_mir.gen_match_cases scrut result done_name cases

and gen_match emitter registry current_module scrutinee cases =
  let scrutinee =
      Mir_erase.erase_expression_types
         (Mir_ssa.ssa_rename_expression
            (Mir_mono.rewrite_function_value_expression
               (mono_clone_for emitter registry current_module)
               (optimize_expression_named emitter current_module
                  (Mir_mono.rewrite_expression
                     (mono_clone_for emitter registry current_module)
                     (Mir_mono.lower_expression scrutinee)))))
  in
  let cases =
    prepare_mir_cases emitter registry current_module
      (Mir_mono.lower_cases cases)
  in
  gen_match_ast emitter registry current_module scrutinee cases

and gen_match_ast emitter registry current_module scrutinee cases =
  let module Match_gen = Cgen_match.MakeGenMatch (struct
    let gen_expression expression =
      gen_mir_expression emitter registry current_module expression

    let temp prefix = temp emitter prefix
    let emitf fmt = emitf emitter fmt

    let gen_match_cases scrut result done_name cases =
      gen_mir_match_cases emitter registry current_module scrut result done_name
        cases
  end) in
  Match_gen.gen_match scrutinee cases

and gen_try_finally_mir emitter registry current_module body cases finalizer =
  let result = temp emitter "try_finally" in
  let frame = temp emitter "exn_frame" in
  let caught = temp emitter "caught" in
  let saved_exn_frames = emitter.exn_frames in
  let saved_finalizers = emitter.finalizers in
  let scope = { frame; statements = finalizer } in
  emitf emitter "PValue %s = pia_unit();" result;
  emitf emitter "PiaExnFrame %s;" frame;
  emitf emitter "PValue %s = pia_unit();" caught;
  emitf emitter "%s.value = pia_unit();" frame;
  emitf emitter "%s.prev = pia_exn_top;" frame;
  emitf emitter "pia_exn_top = &%s;" frame;
  emitf emitter "if (setjmp(%s.env) == 0) {" frame;
  emitter.exn_frames <- frame :: emitter.exn_frames;
  emitter.finalizers <- scope :: emitter.finalizers;
  let inner =
    gen_mir_expression emitter registry current_module
      { type_ = None; node = Mir_types.Try (body, cases) }
  in
  emitf emitter "%s = %s;" result inner;
  emitter.exn_frames <-
    (match emitter.exn_frames with _ :: rest -> rest | [] -> []);
  emitter.finalizers <-
    (match emitter.finalizers with _ :: rest -> rest | [] -> []);
  emit_finalizer_block emitter registry current_module scope saved_finalizers;
  emit emitter "}";
  emit emitter "else {";
  emitf emitter "%s = %s.value;" caught frame;
  emitf emitter "pia_exn_top = %s.prev;" frame;
  emitter.exn_frames <- frame :: emitter.exn_frames;
  emitter.finalizers <- scope :: emitter.finalizers;
  emit_finalizer_block emitter registry current_module scope saved_finalizers;
  emitf emitter "pia_raise(%s);" caught;
  (match emitter.exn_frames with _ :: rest -> emitter.exn_frames <- rest | [] -> ());
  emitter.finalizers <-
    (match emitter.finalizers with _ :: rest -> rest | [] -> []);
  emit emitter "}";
  emitter.exn_frames <- saved_exn_frames;
  emitter.finalizers <- saved_finalizers;
  result

and emit_finalizer_block emitter registry current_module scope rest =
  let module Finalizers = Cgen_exceptions.MakeFinalizers (struct
    let emitf fmt = emitf emitter fmt
    let emit_block = emit_mir_block_ast emitter registry current_module
    let exn_frames () = emitter.exn_frames
    let finalizers () = emitter.finalizers
    let set_finalizers scopes = emitter.finalizers <- scopes
  end) in
  Finalizers.emit_finalizer_block scope rest

and emit_return_restore emitter =
  let module Finalizers = Cgen_exceptions.MakeFinalizers (struct
    let emitf fmt = emitf emitter fmt
    let emit_block _statements = ()
    let exn_frames () = emitter.exn_frames
    let finalizers () = emitter.finalizers
    let set_finalizers scopes = emitter.finalizers <- scopes
  end) in
  Finalizers.emit_return_restore ()

and unwind_return emitter registry current_module scopes =
  let module Finalizers = Cgen_exceptions.MakeFinalizers (struct
    let emitf fmt = emitf emitter fmt
    let emit_block = emit_mir_block_ast emitter registry current_module
    let exn_frames () = emitter.exn_frames
    let finalizers () = emitter.finalizers
    let set_finalizers finalizers = emitter.finalizers <- finalizers
  end) in
  Finalizers.unwind_return scopes

and emit_return_cleanup emitter registry current_module =
  let module Finalizers = Cgen_exceptions.MakeFinalizers (struct
    let emitf fmt = emitf emitter fmt
    let emit_block = emit_mir_block_ast emitter registry current_module
    let exn_frames () = emitter.exn_frames
    let finalizers () = emitter.finalizers
    let set_finalizers finalizers = emitter.finalizers <- finalizers
  end) in
  Finalizers.emit_return_cleanup ()

and finish_mir_block emitter registry current_module statements =
  Mir_erase.erase_block_types
    (Mir_dce.eliminate_dead_code
       (Mir_ssa.ssa_rename_block
          (Mir_mono.rewrite_aliased_function_values
             (mono_clone_for emitter registry current_module)
             (Mir_mono.rewrite_function_values
                (mono_clone_for emitter registry current_module)
                (Mir_mono.rewrite_calls
                   (mono_clone_for emitter registry current_module)
                   (optimize_block_named emitter current_module
                      statements))))))

and emit_block_value_hir emitter registry current_module statements result =
  (* Function-body path: statements arrive already lowered to typed Hir by
     the checker, so preparation skips Hir.lower (and its identity-table
     lookup) entirely. *)
  emit_mir_block_value emitter registry current_module
    (finish_mir_block emitter registry current_module
       (Mir_mono.lower_block statements))
    result

and emit_mir_block_ast emitter registry current_module statements =
  emit emitter "{";
  List.iter (emit_mir_statement emitter registry current_module) statements;
  emit emitter "}"

and emit_mir_block_value emitter registry current_module statements result =
  emit emitter "{";
  let rec scan remaining =
    match remaining with
    | [] -> emitf emitter "%s = pia_unit();" result
    | [ Mir_types.Expr expression ] ->
        let value = gen_mir_expression emitter registry current_module expression in
        emitf emitter "%s = %s;" result value
    | [ statement ] ->
        emit_mir_statement emitter registry current_module statement;
        emitf emitter "%s = pia_unit();" result
    | statement :: rest ->
        emit_mir_statement emitter registry current_module statement;
        scan rest
  in
  scan statements;
  emit emitter "}"

and emit_mir_statement emitter registry current_module statement =
  (* MIR statement emission; Phi (SSA join) reads the phi target cell. *)
  match statement with
  | Mir_types.Phi phi ->
      let value =
        gen_mir_expression emitter registry current_module
          { type_ = None; node = Mir_types.Variable phi.phi_target }
      in
      emitf emitter "(void)%s;" value
  | Mir_types.Expr expression ->
      let value = gen_mir_expression emitter registry current_module expression in
      emitf emitter "(void)%s;" value
  | Mir_types.Let let_decl ->
      let cell = local_name let_decl.Mir_types.let_name in
      if let_decl.let_recursive then (
        emitf emitter "PValue *%s = pia_alloc();" cell;
        emitf emitter "*%s = pia_unit();" cell;
        let value =
          gen_mir_expression emitter registry current_module let_decl.let_value
        in
        emitf emitter "*%s = %s;" cell value)
      else
        let value =
          gen_mir_expression emitter registry current_module let_decl.let_value
        in
        emitf emitter "PValue *%s = pia_alloc();" cell;
        emitf emitter "*%s = %s;" cell value
  | Mir_types.Assign (name, value, _) ->
      let value_name = gen_mir_expression emitter registry current_module value in
      emitf emitter "*%s = %s;" (local_name name) value_name
  | Mir_types.FieldAssign (name, field, value, _) ->
      let value_name = gen_mir_expression emitter registry current_module value in
      emitf emitter "pia_field_set(*%s, %s, %s);" (local_name name)
        (c_string field) value_name
  | Mir_types.NestedFieldAssign (name, field_path, value, _) -> (
      let value_name = gen_mir_expression emitter registry current_module value in
      match List.rev field_path with
      | final_field :: reversed_parents ->
          let rec render_record rendered remaining =
            match remaining with
            | [] -> rendered
            | field :: rest ->
                render_record
                  (Printf.sprintf "pia_field(%s, %s)" rendered (c_string field))
                  rest
          in
          let record = render_record (local_value name) (List.rev reversed_parents) in
          emitf emitter "pia_field_set(%s, %s, %s);" record
            (c_string final_field) value_name
      | [] -> Check_error.fail ~code:"E_CODEGEN" ~message:"empty nested field path" ()
      )
  | Mir_types.IndexAssign (name, index, value, _) ->
      let index_name = gen_mir_expression emitter registry current_module index in
      let value_name = gen_mir_expression emitter registry current_module value in
      emitf emitter "pia_index_set(*%s, %s, %s);" (local_name name) index_name value_name
  | Mir_types.Return (value, _) -> (
      match value with
      | None ->
          emit_return_cleanup emitter registry current_module;
          emit emitter "return pia_unit();"
      | Some value ->
          let value_name = gen_mir_expression emitter registry current_module value in
          emit_return_cleanup emitter registry current_module;
          emitf emitter "return %s;" value_name)
  | Mir_types.If if_stmt ->
      let rec emit_if condition then_body elifs else_body =
        let condition_name = gen_mir_expression emitter registry current_module condition in
        emitf emitter "if (pia_truth(%s))" condition_name;
        emit_mir_block_ast emitter registry current_module then_body;
        match elifs with
        | [] -> (
            match else_body with
            | None -> ()
            | Some body ->
                emit emitter "else";
                emit_mir_block_ast emitter registry current_module body)
        | (next_condition, next_body) :: rest ->
            emit emitter "else {";
            emit_if next_condition next_body rest else_body;
            emit emitter "}"
      in
      emit_if if_stmt.Mir_types.condition if_stmt.then_body if_stmt.elifs
        if_stmt.else_body
  | Mir_types.While (condition, body, _) ->
      emit emitter "for (;;) {";
      let condition_value = gen_mir_expression emitter registry current_module condition in
      emitf emitter "if (!pia_truth(%s)) break;" condition_value;
      List.iter (emit_mir_statement emitter registry current_module) body;
      emit emitter "}"
  | Mir_types.For (name, iterable, body, _) ->
      let list_name = gen_mir_expression emitter registry current_module iterable in
      let index_name = temp emitter "index" in
      let count_name = temp emitter "count" in
      emitf emitter "if (%s.tag != P_LIST) pia_fail(\"`for` requires list iterable\");"
        list_name;
      emitf emitter "size_t %s = %s.item_count;" count_name list_name;
      emitf emitter "for (size_t %s = 0; %s < %s; %s++) {" index_name index_name
        count_name index_name;
      let cell = local_name name in
      emitf emitter "PValue *%s = pia_alloc();" cell;
      emitf emitter "*%s = %s.items[%s];" cell list_name index_name;
      emit_mir_block_ast emitter registry current_module body;
      emit emitter "}"
  | Mir_types.With (_, body, _) ->
      emit_mir_block_ast emitter registry current_module body
  | Mir_types.Errdefer _ -> ()

let emit_pattern = Patterns.emit_pattern
let _ = emit_pattern
let literal_string = Literals.literal_string
let gen_literal = Literals.gen_literal
let _ = (literal_string, gen_literal)


let checked_kind_dispatch_name kind method_name =
  "__trait_dispatch_" ^ kind ^ "_" ^ method_name

let checked_kind_concrete_dispatch_name name key = name ^ "_concrete_" ^ key

let emit_concrete_dispatch emitter name arity body =
  let rendered_dispatch_name = mangle name in
  let args = List.init arity (fun index -> Printf.sprintf "a%d" index) in
  let rendered_dispatch_params =
    if args = [] then "void"
    else String.concat ", " (List.map (fun name -> "PValue " ^ name) args)
  in
  emitf emitter "PValue %s(%s);" rendered_dispatch_name rendered_dispatch_params;
  emitf emitter "PIA_WEAK PValue %s(%s) {" rendered_dispatch_name
    rendered_dispatch_params;
  emitf emitter "return %s;" body;
  emit emitter "}"

let emit_checked_dispatch emitter name arity body keys =
  let rendered_dispatch_name = mangle name in
  let args = List.init arity (fun index -> Printf.sprintf "a%d" index) in
  let dispatch_args = args @ [ "pia_dict_key" ] in
  let rendered_dispatch_params =
    String.concat ", " (List.map (fun name -> "PValue " ^ name) dispatch_args)
  in
  let rendered_call_args = String.concat ", " args in
  let key_match key =
    "pia_dictionary_key_is(pia_dict_key, " ^ c_string key ^ ")"
  in
  List.iter
    (fun key ->
      let concrete_name = checked_kind_concrete_dispatch_name name key in
      emit_concrete_dispatch emitter concrete_name arity body)
    keys;
  emitf emitter "PValue %s(%s);" rendered_dispatch_name rendered_dispatch_params;
  emitf emitter "PIA_WEAK PValue %s(%s) {" rendered_dispatch_name
    rendered_dispatch_params;
  (* Synthetic stubs may have no keys/impls referencing every parameter;
     void casts keep generated C warning-free under -Wextra. *)
  List.iter (fun param -> emitf emitter "(void)%s;" param) dispatch_args;
  List.iter
    (fun key ->
      let concrete_name = checked_kind_concrete_dispatch_name name key in
      let rendered_concrete_name = mangle concrete_name in
      let call = rendered_concrete_name ^ "(" ^ rendered_call_args ^ ")" in
      emitf emitter "if (%s) return %s;" (key_match key) call)
    keys;
  emitf emitter "pia_fail(%s);" (c_string "no checked trait implementation");
  emit emitter "return pia_unit();";
  emit emitter "}"

let pattern_bound_names = Cgen_checked_kinds.pattern_bound_names
let drop_checked = Cgen_checked_kinds.drop_checked

let checked_kind_dictionary_keys =
  Cgen_checked_kinds.checked_kind_dictionary_keys

let checked_kind_keys_for keys kind =
  List.filter_map
    (fun (keyed_kind, key) -> if keyed_kind = kind then Some key else None)
    keys

let emit_checked_kind_dispatch emitter keys =
  let keys_for kind = checked_kind_keys_for keys kind in
  let emit kind method_name arity body =
    let name = checked_kind_dispatch_name kind method_name in
    emit_checked_dispatch emitter name arity body (keys_for kind)
  in
  let ordered method_name operator =
    emit "Ordered" method_name 2
      ("pia_bool(pia_compare(a0, a1) " ^ operator ^ " 0)")
  in
  ordered "less" "<";
  ordered "less_equal" "<=";
  ordered "greater" ">";
  ordered "greater_equal" ">=";
  emit "Eq" "equal" 2 "pia_bool(pia_equal(a0, a1))";
  emit "Eq" "not_equal" 2 "pia_bool(!pia_equal(a0, a1))";
  emit "Num" "add" 2 "pia_add(a0, a1)";
  emit "Num" "subtract" 2 "pia_arith(a0, a1, 2)";
  emit "Num" "multiply" 2 "pia_arith(a0, a1, 3)";
  emit "Num" "divide" 2 "pia_arith(a0, a1, 5)";
  emit "Num" "negate" 1 "pia_neg(a0)";
  emit "Show" "to_str" 1 "pia_to_str(a0)";
  emit "Clone" "clone" 1 "pia_clone(a0)"

let emit_trait_dispatch emitter registry =
  let dispatches =
    Hashtbl.fold
      (fun trait_key trait accumulated ->
        List.fold_left
          (fun accumulated (trait_method : Check_registry.trait_method_info) ->
            let method_impls =
              match Hashtbl.find_opt registry.Check_registry.trait_impls trait_key with
              | Some impls ->
                  List.filter
                    (fun impl ->
                      impl.Check_registry.impl_method_name
                      = trait_method.trait_method_name)
                    impls
              | None -> []
            in
            let requested_type_args =
              let from_impls =
                List.map
                  (fun impl -> impl.Check_registry.impl_trait_type_args)
                  method_impls
              in
              let from_functions =
                Hashtbl.fold
                  (fun _ func accumulated ->
                    List.filter_map
                      (fun (_, name, type_args) ->
                        if name = trait_key then Some type_args else None)
                      func.Check_registry.func_type_constraint_args
                    @ accumulated)
                  registry.Check_registry.functions []
              in
              ([] :: from_impls) @ from_functions
            in
            let rendered_requested =
              List.map Check_traits.rendered_type_args requested_type_args
            in
            let rendered_requested =
              List.sort_uniq String.compare rendered_requested
            in
            let rendered_requested =
              if List.mem "" rendered_requested then rendered_requested
              else "" :: rendered_requested
            in
            List.fold_left
              (fun accumulated rendered_args ->
                let type_args =
                  match
                    List.find_opt
                      (fun type_args ->
                        Check_traits.rendered_type_args type_args = rendered_args)
                      requested_type_args
                  with
                  | Some type_args -> type_args
                  | None -> []
                in
                let dispatch_name =
                  Check_traits.trait_dispatch_name ~type_args trait_key
                    trait_method.trait_method_name
                in
                let impls =
                  List.filter
                    (fun impl ->
                      impl.Check_registry.impl_method_name
                      = trait_method.trait_method_name
                      && Check_traits.rendered_type_args
                           impl.Check_registry.impl_trait_type_args
                         = rendered_args)
                    method_impls
                in
                let dictionary_enabled =
                  List.exists Check_traits.trait_dictionary_type_has_vars type_args
                in
                let dictionary_impls =
                  if dictionary_enabled then
                    List.map
                      (fun impl ->
                        ( Check_traits.trait_dispatch_name
                            ~type_args:impl.Check_registry.impl_trait_type_args trait_key
                            trait_method.trait_method_name,
                          impl ))
                      method_impls
                  else []
                in
                ( dispatch_name,
                  List.length trait_method.trait_method_params,
                  impls,
                  dictionary_impls,
                  dictionary_enabled )
                :: accumulated)
              accumulated rendered_requested)
          accumulated trait.Check_registry.trait_methods)
      registry.Check_registry.traits []
    |> List.sort (fun (left, _, _, _, _) (right, _, _, _, _) ->
           compare left right)
  in
  List.iter
    (fun (dispatch_name, arity, impls, dictionary_impls, dictionary_enabled) ->
      let rendered_dispatch_name = mangle dispatch_name in
      let rendered_args = c_args arity in
      let rendered_call_args = rendered_args in
      let dispatch_arg_names =
        List.init arity (fun index -> Printf.sprintf "a%d" index)
        @ if dictionary_enabled then [ "pia_dict_key" ] else []
      in
      let rendered_dispatch_params =
        if dispatch_arg_names = [] then "void"
        else
          String.concat ", "
            (List.map (fun name -> "PValue " ^ name) dispatch_arg_names)
      in
      emitf emitter "PValue %s(%s);" rendered_dispatch_name
        rendered_dispatch_params;
      emitf emitter "PIA_WEAK PValue %s(%s) {" rendered_dispatch_name
        rendered_dispatch_params;
      List.iter
        (fun param -> emitf emitter "(void)%s;" param)
        dispatch_arg_names;
      let emit_impl_call impl =
        let call =
          func_name impl.Check_registry.impl_func_name ^ "(" ^ rendered_call_args ^ ")"
        in
        match impl.Check_registry.impl_runtime_tag with
        | "P_RECORD" | "P_ENUM" | "P_EXCEPTION" ->
            emitf emitter
              "if (a0.tag == %s && strcmp(a0.name, %s) == 0) return %s;"
              impl.Check_registry.impl_runtime_tag
              (c_string impl.Check_registry.impl_runtime_name)
              call
        | tag ->
            if tag = "" then emitf emitter "return %s;" call
            else emitf emitter "if (a0.tag == %s) return %s;" tag call
      in
      let emit_dictionary_impl_call (concrete_dispatch_name, impl) =
        let call =
          func_name impl.Check_registry.impl_func_name ^ "(" ^ rendered_call_args ^ ")"
        in
        emitf emitter
          "if (pia_dictionary_has_target(pia_dict_key, %s)) return %s;"
          (c_string concrete_dispatch_name)
          call
      in
      List.iter emit_impl_call impls;
      List.iter emit_dictionary_impl_call dictionary_impls;
      emitf emitter "pia_fail(%s);" (c_string "no checked trait implementation");
      emit emitter "return pia_unit();";
      emit emitter "}")
    dispatches

let emit_function_ptr_wrappers emitter registry =
  let functions =
    Hashtbl.fold
      (fun _ func accumulated -> func :: accumulated)
      registry.Check_registry.functions []
    |> List.sort (fun left right ->
           compare left.Check_registry.func_qualified_name
             right.Check_registry.func_qualified_name)
  in
  List.iter
    (fun func ->
      let name = func.Check_registry.func_qualified_name in
      let count = List.length func.func_params in
      let dictionary_count =
        List.length (Check_traits.trait_dictionary_requirements registry func)
      in
      let total_count = count + dictionary_count in
      let wrapper_name = function_pointer_name name in
      emitf emitter "PIA_WEAK PValue %s(PValue *pia_args, void *pia_env) {" wrapper_name;
      emit emitter "    (void)pia_env;";
      if total_count = 0 then emit emitter "    (void)pia_args;";
      let arguments =
        List.init total_count (fun index -> Printf.sprintf "pia_args[%d]" index)
      in
      emitf emitter "    return %s(%s);" (func_name name)
        (String.concat ", " arguments);
      emit emitter "}";
      List.iter
        (fun suffix ->
          let clone_name = name ^ "__mono_" ^ suffix in
          if Hashtbl.mem emitter.mono_value_clones clone_name then (
            emitf emitter "PIA_WEAK PValue %s(PValue *pia_args, void *pia_env) {"
              (function_pointer_name clone_name);
            emit emitter "    (void)pia_env;";
            if total_count = 0 then emit emitter "    (void)pia_args;";
            emitf emitter "    return %s(%s);" (func_name clone_name)
              (String.concat ", " arguments);
            emit emitter "}"))
        (clone_suffixes_for emitter name))
    functions

let emit_function_named emitter registry current_module ~name checked_function =
  let info = checked_function.Checker.checked_function_info in
  let dictionary_requirements =
    Check_traits.trait_dictionary_requirements registry info
  in
  let rendered_params =
    List.map
      (fun param ->
        Printf.sprintf "PValue %s" (local_name param.Check_registry.param_name ^ "_arg"))
      info.func_params
    @ List.map
        (fun requirement ->
          Printf.sprintf "PValue %s"
            (local_name requirement.Check_registry.dictionary_param_name ^ "_arg"))
        dictionary_requirements
  in
  let params =
    if rendered_params = [] then "void" else String.concat ", " rendered_params
  in
  emitf emitter "PIA_WEAK PValue %s(%s) {" (func_name name) params;
  List.iter
    (fun param ->
      let cell = local_name param.Check_registry.param_name in
      emitf emitter "PValue *%s = pia_alloc();" cell;
      emitf emitter "*%s = %s;" cell (cell ^ "_arg"))
    info.func_params;
  List.iter
    (fun requirement ->
      let cell = local_name requirement.Check_registry.dictionary_param_name in
      emitf emitter "PValue *%s = pia_alloc();" cell;
      emitf emitter "*%s = %s;" cell (cell ^ "_arg"))
    dictionary_requirements;
  let result = temp emitter "result" in
  let previous_dictionary_params = emitter.current_dictionary_params in
  emitter.current_dictionary_params <-
    List.map
      (fun requirement -> requirement.Check_registry.dictionary_param_name)
      dictionary_requirements;
  emitf emitter "PValue %s = pia_unit();" result;
  emit_block_value_hir emitter registry current_module
    checked_function.checked_function_body_hir result;
  emitf emitter "return %s;" result;
  emit emitter "}";
  emitter.current_dictionary_params <- previous_dictionary_params

let emit_function emitter registry current_module checked_function =
  let info = checked_function.Checker.checked_function_info in
  emit_function_named emitter registry current_module
    ~name:info.Check_registry.func_qualified_name checked_function;
  List.iter
    (fun suffix ->
      emit_function_named emitter registry current_module
        ~name:(info.Check_registry.func_qualified_name ^ "__mono_" ^ suffix)
        checked_function)
    (clone_suffixes_for emitter info.Check_registry.func_qualified_name)

let emit_module_values emitter (checked_module : Checker.checked_module) =
  List.iter
    (fun checked_value ->
      let info = checked_value.Checker.checked_value_info in
      emitf emitter "PValue %s;" (value_name info.value_qualified_name))
    checked_module.Checker.checked_values

let emit_module_value_prototypes emitter
    (checked_module : Checker.checked_module) =
  List.iter
    (fun checked_value ->
      let info = checked_value.Checker.checked_value_info in
      emitf emitter "extern PValue %s;" (value_name info.value_qualified_name))
    checked_module.checked_values

let emit_module_init emitter registry current_module
    (checked_module : Checker.checked_module) =
  let init_name = "pia_init_" ^ mangle current_module in
  emitf emitter "void %s(void);" init_name;
  emitf emitter "PIA_WEAK void %s(void) {" init_name;
  List.iter
    (fun checked_value ->
      let info = checked_value.Checker.checked_value_info in
      let value_name = value_name info.value_qualified_name in
      emit emitter "{";
      let rendered =
        gen_expression emitter registry current_module
          checked_value.checked_value_hir
      in
      emitf emitter "%s = %s;" value_name rendered;
      emit emitter "}")
    checked_module.checked_values;
  emit emitter "}"

let find_main checked_modules =
  List.find_opt
    (fun checked_function ->
      checked_function.Checker.checked_function_info.func_short_name
      = "main")
    (List.concat_map
       (fun checked_module -> checked_module.Checker.checked_functions)
       checked_modules)

let emit_c_main emitter checked_modules =
  let inits =
    List.map
      (fun checked_module ->
        "pia_init_"
        ^ mangle checked_module.Checker.checked_module_name
        ^ "();")
      checked_modules
  in
  let main_call =
    match find_main checked_modules with
    | None -> [ "return 0;" ]
    | Some checked_main -> (
        let info = checked_main.Checker.checked_function_info in
        let params = info.func_params in
        let call_name = func_name info.func_qualified_name in
        match Check_types.prune info.func_return with
        | Check_types.TUnit -> (
            match params with
            | [] -> [ call_name ^ "();"; "return 0;" ]
            | [ param ] -> (
                match Check_types.prune param.param_type with
                | Check_types.TList Check_types.TStr ->
                    let rendered =
                      [
                        "PValue *pia_argv_values = (PValue \
                         *)pia_xmalloc(sizeof(PValue) * (size_t)(argc - 1));";
                        "for (int pia_argv_index = 1; pia_argv_index < argc; \
                         pia_argv_index++) pia_argv_values[pia_argv_index - 1] \
                         = pia_str(argv[pia_argv_index]);";
                        "PValue pia_argv_list = pia_list((size_t)(argc - 1), \
                         pia_argv_values);";
                        "pia_gc_register_root(&pia_argv_list, sizeof(PValue));";
                        call_name ^ "(pia_argv_list);";
                        "return 0;";
                      ]
                    in
                    rendered
                | _ ->
                    Check_error.fail ~code:"E_TYPE_RETURN"
                      ~message:"`main` parameter must be `list[str]`" ())
            | _ ->
                Check_error.fail ~code:"E_TYPE_ARITY"
                  ~message:"`main` expects no arguments or `argv: list[str]`" ()
            )
        | _ ->
            Check_error.fail ~code:"E_TYPE_RETURN" ~message:"`main` must return unit"
              ())
  in
  emit emitter "int main(int argc, char **argv) {";
  emit emitter "pia_gc_init();";
  List.iter
    (fun checked_module ->
      List.iter
        (fun checked_value ->
          emitf emitter "pia_gc_register_root(&%s, sizeof(PValue));"
            (value_name
               checked_value.Checker.checked_value_info.value_qualified_name))
        checked_module.Checker.checked_values)
    checked_modules;
  List.iter (emit emitter) inits;
  let argc_used =
    match find_main checked_modules with
    | Some checked_main ->
        checked_main.Checker.checked_function_info.func_params <> []
    | None -> false
  in
  if not argc_used then emit emitter "(void)argc; (void)argv;";
  List.iter (emit emitter) main_call;
  emit emitter "}"

let is_contract_module (checked_module : Checker.checked_module) =
  String.ends_with ~suffix:".piai" checked_module.Checker.checked_module_path

let generate checked ~object_mode =
  let registry = checked.Checker.registry in
  let checked_modules = checked.modules in
  let contract_prefixes =
    List.filter_map
      (fun checked_module ->
        if is_contract_module checked_module then
          Some (checked_module.Checker.checked_module_name ^ "::")
        else None)
      checked_modules
  in
  let emitter = create_emitter () in
  collect_monomorphization_clones emitter registry checked_modules;
  collect_inline_functions emitter checked_modules;
  emit emitter "#include \"pia_runtime.h\"";
  emit_constructor_definitions emitter registry ~skip_prefixes:contract_prefixes;
  emit_function_prototypes emitter registry;
  emit_checked_kind_dispatch emitter
    (checked_kind_dictionary_keys registry checked_modules);
  emit_trait_dispatch emitter registry;
  emit_function_ptr_wrappers emitter registry;
  List.iter (emit_module_value_prototypes emitter) checked_modules;
  List.iter
    (fun checked_module ->
      emitf emitter "void pia_init_%s(void);"
        (mangle checked_module.Checker.checked_module_name))
    checked_modules;
  List.iter
    (fun checked_module ->
      if not (is_contract_module checked_module) then
        emit_module_values emitter checked_module)
    checked_modules;
  List.iter
    (fun checked_module ->
      if not (is_contract_module checked_module) then
        let current_module = checked_module.Checker.checked_module_name in
        List.iter
          (emit_function emitter registry current_module)
          checked_module.checked_functions)
    checked_modules;
  List.iter
    (fun checked_module ->
      if not (is_contract_module checked_module) then
        emit_module_init emitter registry
          checked_module.Checker.checked_module_name checked_module)
    checked_modules;
  emit emitter (Buffer.contents emitter.auxiliary);
  if not object_mode then emit_c_main emitter checked_modules;
  Buffer.contents emitter.output

let write_file path contents =
  let channel = open_out_bin path in
  Fun.protect
    ~finally:(fun () -> close_out_noerr channel)
    (fun () -> output_string channel contents)

let read_file path =
  try
    let channel = open_in_bin path in
    let contents =
      Fun.protect
        ~finally:(fun () -> close_in_noerr channel)
        (fun () -> really_input_string channel (in_channel_length channel))
    in
    Some contents
  with Sys_error _ -> None

let shell_quote = Filename.quote

let find_runtime_dir () =
  let has_runtime dir =
    Sys.file_exists (Filename.concat dir "pia_runtime.c")
    && Sys.file_exists (Filename.concat dir "pia_runtime.h")
  in
  match Sys.getenv_opt "PIA_RUNTIME_DIR" with
  | Some dir when dir <> "" && has_runtime dir -> Some dir
  | _ ->
      let executable_dir = Filename.dirname Sys.executable_name in
      let canonical_executable_dir =
        if Filename.is_relative executable_dir then
          Filename.concat (Sys.getcwd ()) executable_dir
        else executable_dir
      in
      let repo_root =
        Filename.dirname
          (Filename.dirname (Filename.dirname canonical_executable_dir))
      in
      let candidates =
        [
          Filename.concat (Sys.getcwd ()) "runtime";
          Filename.concat repo_root "runtime";
          Filename.concat canonical_executable_dir "runtime";
          Filename.concat (Filename.dirname canonical_executable_dir) "runtime";
          Filename.concat canonical_executable_dir "share/pia/runtime";
          Filename.concat
            (Filename.dirname canonical_executable_dir)
            "share/pia/runtime";
          Filename.concat
            (Filename.dirname canonical_executable_dir)
            "share/pia";
          "/usr/local/share/pia/runtime";
          "/usr/share/pia/runtime";
        ]
      in
      List.find_opt has_runtime candidates

let build checked ~output_path ~object_mode ~extra_objects =
  let generated_c = output_path ^ ".c" in
  let log_path = output_path ^ ".build.log" in
  let c_source = generate checked ~object_mode in
  (try write_file generated_c c_source
   with Sys_error message ->
     Check_error.fail ~code:"E_BUILD"
       ~message:("cannot write generated C: " ^ message)
       ());
  let c_compiler =
    match Sys.getenv_opt "CC" with
    | Some compiler when compiler <> "" -> compiler
    | _ -> "cc"
  in
  let runtime_dir =
    match find_runtime_dir () with
    | Some dir -> dir
    | None ->
        Check_error.fail ~code:"E_BUILD"
          ~message:
            "pia C runtime not found (pia_runtime.c/pia_runtime.h); set \
             PIA_RUNTIME_DIR to the runtime directory"
          ()
  in
  let runtime_c = Filename.concat runtime_dir "pia_runtime.c" in
  let runtime_gc_c = Filename.concat runtime_dir "pia_runtime_gc.c" in
  let runtime_dict_c = Filename.concat runtime_dir "pia_runtime_dict.c" in
  let runtime_values_c = Filename.concat runtime_dir "pia_runtime_values.c" in
  let runtime_strings_c = Filename.concat runtime_dir "pia_runtime_strings.c" in
  let extra_objects_text =
    String.concat " " (List.map shell_quote extra_objects)
  in
  let command =
    if object_mode then
      Printf.sprintf "%s -std=c99 -O2 -I%s -c %s -o %s 2>%s"
        (shell_quote c_compiler) (shell_quote runtime_dir)
        (shell_quote generated_c) (shell_quote output_path)
        (shell_quote log_path)
    else
      Printf.sprintf "%s -std=c99 -O2 -I%s -o %s %s %s %s %s %s %s %s -lm 2>%s"
        (shell_quote c_compiler) (shell_quote runtime_dir)
        (shell_quote output_path) (shell_quote generated_c)
        (shell_quote runtime_c) (shell_quote runtime_gc_c)
        (shell_quote runtime_dict_c) (shell_quote runtime_values_c)
        (shell_quote runtime_strings_c)
        extra_objects_text (shell_quote log_path)
  in
  let status = Sys.command command in
  (if status <> 0 then
     let log = match read_file log_path with Some log -> log | None -> "" in
     Check_error.fail ~code:"E_BUILD"
       ~message:("C compiler rejected generated program\n" ^ log)
       ~hints:[ "generated C retained at `" ^ generated_c ^ "`" ]
       ()
   else
     match read_file log_path with
     | Some _ -> ( try Sys.remove log_path with Sys_error _ -> ())
     | None -> ());
  output_path
