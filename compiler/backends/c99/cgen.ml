type finalizer_scope = Cgen_exceptions.finalizer_scope = {
  frame : string;
  statements : Ast.statement list;
}

type emitter = {
  mutable output : Buffer.t;
  auxiliary : Buffer.t;
  mutable temp_counter : int;
  mutable exn_frames : string list;
  mutable finalizers : finalizer_scope list;
  mutable current_dictionary_params : string list;
  mono_clones : (string, string) Hashtbl.t;
  mono_value_clones : (string, unit) Hashtbl.t;
  mutable inline_functions : (string * Mir.inline_candidate) list;
}

let create_emitter () =
  {
    output = Buffer.create 8192;
    auxiliary = Buffer.create 8192;
    temp_counter = 0;
    exn_frames = [];
    finalizers = [];
    current_dictionary_params = [];
    mono_clones = Hashtbl.create 16;
    mono_value_clones = Hashtbl.create 16;
    inline_functions = [];
  }

let emit emitter text =
  Buffer.add_string emitter.output text;
  Buffer.add_char emitter.output '\n'

let emitf emitter format = Printf.ksprintf (emit emitter) format

let emit_aux emitter text =
  Buffer.add_string emitter.auxiliary text;
  Buffer.add_char emitter.auxiliary '\n'

let emitf_aux emitter format = Printf.ksprintf (emit_aux emitter) format

let temp emitter prefix =
  let number = emitter.temp_counter in
  emitter.temp_counter <- emitter.temp_counter + 1;
  Printf.sprintf "pia_t%d_%s" number prefix

let mangle = Cgen_names.mangle
let func_name = Cgen_names.func_name
let function_pointer_name = Cgen_names.function_pointer_name
let value_name = Cgen_names.value_name
let constructor_name = Cgen_names.constructor_name
let local_name = Cgen_names.local_name
let local_value = Cgen_names.local_value
let constructor_short = Cgen_names.constructor_short
let constructor_key = Cgen_names.constructor_key
let c_string = Cgen_names.c_string
let c_bytes = Cgen_names.c_bytes
let clean_number = Cgen_names.clean_number

let find_in table name =
  if Hashtbl.mem table name then Some (Hashtbl.find table name) else None

let rec mono_type_suffix type_ =
  match Check.prune type_ with
  | Check.TUnit -> "unit"
  | Check.TBool -> "bool"
  | Check.TInt -> "int"
  | Check.TFloat -> "float"
  | Check.TStr -> "str"
  | Check.TBytes -> "bytes"
  | Check.TError -> "error"
  | Check.TVar var -> "var_" ^ var.Check_types.name
  | Check.TList element -> "list__" ^ mono_type_suffix element
  | Check.TTuple elements ->
      "tuple__" ^ String.concat "__" (List.map mono_type_suffix elements)
  | Check.TOption element -> "option__" ^ mono_type_suffix element
  | Check.TResult (ok, error) ->
      "result__" ^ mono_type_suffix ok ^ "__" ^ mono_type_suffix error
  | Check.TNamed (name, args) ->
      mangle name
      ^
      if args = [] then ""
      else "__" ^ String.concat "__" (List.map mono_type_suffix args)
  | Check.TFun (params, return_type) ->
      "fun__"
      ^ String.concat "__" (List.map mono_type_suffix params)
      ^ "__ret__"
      ^ mono_type_suffix return_type
  | Check.TFunNamed (params, return_type) ->
      "fun__"
      ^ String.concat "__"
          (List.map
             (fun (_, param_type, _) -> mono_type_suffix param_type)
             params)
      ^ "__ret__"
      ^ mono_type_suffix return_type

let mono_suffix type_args =
  String.concat "_" (List.map mono_type_suffix type_args)

let rec extract_type_bindings bindings param_type argument_type =
  match (Check.prune param_type, Check.prune argument_type) with
  | Check.TVar var, argument ->
      if List.mem_assoc var.Check_types.name bindings then bindings
      else (var.Check_types.name, argument) :: bindings
  | Check.TList param, Check.TList argument ->
      extract_type_bindings bindings param argument
  | Check.TTuple params, Check.TTuple arguments ->
      List.fold_left2 extract_type_bindings bindings params arguments
  | Check.TOption param, Check.TOption argument ->
      extract_type_bindings bindings param argument
  | Check.TResult (param_ok, param_error), Check.TResult (ok, error) ->
      extract_type_bindings
        (extract_type_bindings bindings param_ok ok)
        param_error error
  | Check.TNamed (_, params), Check.TNamed (_, arguments) ->
      if List.length params = List.length arguments then
        List.fold_left2 extract_type_bindings bindings params arguments
      else bindings
  | ( ((Check.TFun _ | Check.TFunNamed _) as param_function),
      ((Check.TFun _ | Check.TFunNamed _) as argument_function) ) ->
      let param_parts =
        match param_function with
        | Check.TFun (params, return_type) -> (params, return_type)
        | Check.TFunNamed (params, return_type) ->
            (List.map (fun (_, param_type, _) -> param_type) params, return_type)
        | _ -> ([], Check.TUnit)
      in
      let argument_parts =
        match argument_function with
        | Check.TFun (params, return_type) -> (params, return_type)
        | Check.TFunNamed (params, return_type) ->
            (List.map (fun (_, param_type, _) -> param_type) params, return_type)
        | _ -> ([], Check.TUnit)
      in
      let param_types, param_return = param_parts in
      let argument_types, argument_return = argument_parts in
      let bindings =
        if List.length param_types = List.length argument_types then
          List.fold_left2 extract_type_bindings bindings param_types
            argument_types
        else bindings
      in
      extract_type_bindings bindings param_return argument_return
  | _ -> bindings

let rec contains_type_var type_ =
  match Check.prune type_ with
  | Check.TVar _ -> true
  | Check.TList item -> contains_type_var item
  | Check.TTuple items -> List.exists contains_type_var items
  | Check.TOption item -> contains_type_var item
  | Check.TResult (ok, error) -> contains_type_var ok || contains_type_var error
  | Check.TNamed (_, args) -> List.exists contains_type_var args
  | Check.TFun (params, return_type) ->
      List.exists contains_type_var params || contains_type_var return_type
  | Check.TFunNamed (params, return_type) ->
      List.exists
        (fun (_, param_type, _) -> contains_type_var param_type)
        params
      || contains_type_var return_type
  | Check.TUnit | Check.TBool | Check.TInt | Check.TFloat | Check.TStr
  | Check.TBytes | Check.TError ->
      false

let monomorphization_type_args func argument_types =
  if List.length argument_types <> List.length func.Check.func_params then None
  else
    let bindings =
      List.fold_left2
        (fun bindings param argument_type ->
          extract_type_bindings bindings param.Check.param_type argument_type)
        [] func.Check.func_params argument_types
    in
    let rec lookup = function
      | [] -> Some []
      | name :: rest -> (
          match List.assoc_opt name bindings with
          | None -> None
          | Some type_ -> (
              match lookup rest with
              | None -> None
              | Some types -> Some (type_ :: types)))
    in
    match lookup func.Check.func_type_params with
    | Some types when not (List.exists contains_type_var types) -> Some types
    | _ -> None

let resolve_unconstrained_generic registry current_module name =
  let func =
    match find_in registry.Check.functions name with
    | Some func -> Some func
    | None ->
        find_in registry.Check.functions (constructor_key current_module name)
  in
  match func with
  | Some func
    when func.Check.func_type_params <> []
         && func.Check.func_type_constraints = []
         && func.Check.func_type_constraint_args = [] ->
      Some func
  | _ -> None

let mono_clone_for emitter registry current_module callee_name argument_types =
  match resolve_unconstrained_generic registry current_module callee_name with
  | None -> None
  | Some func -> (
      match monomorphization_type_args func argument_types with
      | None -> None
      | Some type_args ->
          Hashtbl.find_opt emitter.mono_clones
            (func.Check.func_qualified_name ^ "\x00" ^ mono_suffix type_args))

let clone_suffixes_for emitter qualified_name =
  let prefix = qualified_name ^ "\x00" in
  let suffixes = ref [] in
  Hashtbl.iter
    (fun key _ ->
      if String.starts_with ~prefix key then
        suffixes :=
          String.sub key (String.length prefix)
            (String.length key - String.length prefix)
          :: !suffixes)
    emitter.mono_clones;
  List.sort_uniq String.compare !suffixes

let is_mono_clone emitter name =
  Hashtbl.fold
    (fun _ clone found -> found || String.equal clone name)
    emitter.mono_clones false

let collect_monomorphization_clones emitter registry checked_modules =
  let consider current_module mir_block =
    List.iter
      (fun (inst : Mir.call_instantiation) ->
        match
          resolve_unconstrained_generic registry current_module inst.callee
        with
        | None -> ()
        | Some func -> (
            match monomorphization_type_args func inst.argument_types with
            | None -> ()
            | Some type_args ->
                let suffix = mono_suffix type_args in
                Hashtbl.replace emitter.mono_clones
                  (func.Check.func_qualified_name ^ "\x00" ^ suffix)
                  (func.Check.func_qualified_name ^ "__mono_" ^ suffix)))
      (Mir.call_instantiations mir_block);
    List.iter
      (fun (inst : Mir.call_instantiation) ->
        match
          resolve_unconstrained_generic registry current_module inst.callee
        with
        | None -> ()
        | Some func -> (
            match monomorphization_type_args func inst.argument_types with
            | None -> ()
            | Some type_args ->
                let suffix = mono_suffix type_args in
                let clone_name =
                  func.Check.func_qualified_name ^ "__mono_" ^ suffix
                in
                Hashtbl.replace emitter.mono_value_clones clone_name ();
                Hashtbl.replace emitter.mono_clones
                  (func.Check.func_qualified_name ^ "\x00" ^ suffix)
                  clone_name))
      (Mir.function_value_instantiations mir_block);
    List.iter
      (fun (inst : Mir.call_instantiation) ->
        match
          resolve_unconstrained_generic registry current_module inst.callee
        with
        | None -> ()
        | Some func -> (
            match monomorphization_type_args func inst.argument_types with
            | None -> ()
            | Some type_args ->
                let suffix = mono_suffix type_args in
                let clone_name =
                  func.Check.func_qualified_name ^ "__mono_" ^ suffix
                in
                Hashtbl.replace emitter.mono_value_clones clone_name ();
                Hashtbl.replace emitter.mono_clones
                  (func.Check.func_qualified_name ^ "\x00" ^ suffix)
                  clone_name))
      (List.map
         (fun (source, param_types) ->
           { Mir.callee = source; argument_types = param_types })
         (Mir.aliased_function_values mir_block))
  in
  List.iter
    (fun checked_module ->
      let current_module = checked_module.Check_driver.checked_module_name in
      List.iter
        (fun checked_function ->
          consider current_module
            (Mir.lower_block
               (List.map Hir.lower_statement
                  checked_function.Check_driver.checked_function_body)))
        checked_module.Check_driver.checked_functions;
      List.iter
        (fun checked_value ->
          consider current_module
            (Mir.lower_block
               [
                 Hir.lower_statement
                   (Ast.Expr checked_value.Check_driver.checked_value_expression);
               ]))
        checked_module.Check_driver.checked_values)
    checked_modules

let collect_inline_functions emitter checked_modules =
  emitter.inline_functions <-
    List.concat_map
      (fun checked_module ->
        List.filter_map
          (fun checked_function ->
            let info = checked_function.Check_driver.checked_function_info in
            if
              info.Check.func_type_params <> []
              || List.exists
                   (fun (param : Check.param_info) ->
                     Option.is_some param.Check.param_default)
                   info.Check.func_params
            then None
            else
              let params =
                List.map
                  (fun (param : Check.param_info) -> param.Check.param_name)
                  info.Check.func_params
              in
              match
                Mir.single_return_inline params
                  (Mir.optimize_block
                     (Mir.lower_block
                        (List.map Hir.lower_statement
                           checked_function.Check_driver.checked_function_body)))
              with
              | Some candidate ->
                  Some (info.Check.func_qualified_name, candidate)
              | None -> None)
          checked_module.Check_driver.checked_functions)
      checked_modules

let optimize_expression_named emitter current_module expression =
  Mir.inline_named_expression ~current_module emitter.inline_functions
    (Mir.optimize_expression expression)

let optimize_block_named emitter current_module block =
  Mir.inline_named_calls ~current_module emitter.inline_functions
    (Mir.optimize_block block)

let optimize_case_named emitter current_module case =
  Mir.inline_named_case ~current_module emitter.inline_functions
    (Mir.optimize_case case)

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
    Mir.to_hir_mir_expression
      (Mir.erase_expression_types
         (Mir.ssa_rename_expression
            (Mir.rewrite_function_value_expression
               (mono_clone_for emitter registry current_module)
               (optimize_expression_named emitter current_module
                  (Mir.rewrite_expression
                     (mono_clone_for emitter registry current_module)
                     (Mir.lower_expression expression))))))
  in
  gen_expression_ast emitter registry current_module (Hir.to_ast expression)

and gen_expression_ast emitter registry current_module expression =
  let expression =
    Hir.to_ast
      (Mir.to_hir_mir_expression
         (Mir.erase_expression_types
            (Mir.ssa_rename_expression
               (Mir.rewrite_function_value_expression
                  (mono_clone_for emitter registry current_module)
                  (optimize_expression_named emitter current_module
                     (Mir.rewrite_expression
                        (mono_clone_for emitter registry current_module)
                        (Mir.lower_expression (Hir.lower expression))))))))
  in
  match expression with
  | Ast.Literal literal -> Literals.gen_literal emitter literal
  | Ast.Variable name ->
      let result = temp emitter "var" in
      let rendered_name =
        if
          find_in registry.Check.functions name <> None
          || is_mono_clone emitter name
        then "pia_function(" ^ function_pointer_name name ^ ")"
        else if String.contains name ':' then value_name name
        else if name = "None" || name = "Some" || name = "Ok" || name = "Err"
        then
          Check.fail ~code:"E_CODEGEN" ~message:"constructor used without call"
            ()
        else local_value name
      in
      emitf emitter "PValue %s = %s;" result rendered_name;
      result
  | Ast.Constructor name ->
      gen_named_call emitter registry current_module name []
  | Ast.ConstructorValue _ ->
      Check.fail ~code:"E_CODEGEN" ~message:"unexpanded constructor value" ()
  | Ast.List items ->
      let item_names =
        List.map (gen_expression_ast emitter registry current_module) items
      in
      let result = temp emitter "list" in
      let count = List.length item_names in
      (if count = 0 then emitf emitter "PValue %s = pia_list(0, NULL);" result
       else
         let array = temp emitter "items" in
         emitf emitter "PValue %s[%d] = { %s };" array count
           (String.concat ", " item_names);
         emitf emitter "PValue %s = pia_list(%d, %s);" result count array);
      result
  | Ast.Tuple items ->
      let item_names =
        List.map (gen_expression_ast emitter registry current_module) items
      in
      let result = temp emitter "tuple" in
      let count = List.length item_names in
      (if count = 0 then emitf emitter "PValue %s = pia_tuple(0, NULL);" result
       else
         let array = temp emitter "items" in
         emitf emitter "PValue %s[%d] = { %s };" array count
           (String.concat ", " item_names);
         emitf emitter "PValue %s = pia_tuple(%d, %s);" result count array);
      result
  | Ast.Call (callee, arguments) ->
      gen_call emitter registry current_module callee arguments
  | Ast.CallIndirect (callee, arguments) ->
      gen_indirect_call emitter registry current_module callee arguments
  | Ast.Closure closure ->
      gen_closure emitter registry current_module (Hir.lower_closure closure)
  | Ast.Field (record, field_name) ->
      let record_name =
        gen_expression_ast emitter registry current_module record
      in
      let result = temp emitter "field" in
      emitf emitter "PValue %s = pia_field(%s, %s);" result record_name
        (c_string field_name);
      result
  | Ast.Binary (operator, left, right) ->
      gen_binary emitter registry current_module operator left right
  | Ast.Unary (operator, operand) ->
      let operand_name =
        gen_expression_ast emitter registry current_module operand
      in
      let result = temp emitter "unary" in
      (match operator with
      | Ast.Not ->
          emitf emitter "PValue %s = pia_bool(!pia_truth(%s));" result
            operand_name
      | Ast.Negate ->
          emitf emitter "PValue %s = pia_neg(%s);" result operand_name);
      result
  | Ast.Conditional (condition, then_value, else_value) ->
      let condition_name =
        gen_expression_ast emitter registry current_module condition
      in
      let result = temp emitter "conditional" in
      emitf emitter "PValue %s;" result;
      emitf emitter "if (pia_truth(%s)) {" condition_name;
      let then_name =
        gen_expression_ast emitter registry current_module then_value
      in
      emitf emitter "%s = %s;" result then_name;
      emit emitter "}";
      emit emitter "else {";
      let else_name =
        gen_expression_ast emitter registry current_module else_value
      in
      emitf emitter "%s = %s;" result else_name;
      emit emitter "}";
      result
  | Ast.Match (scrutinee, cases) ->
      gen_match emitter registry current_module (Hir.lower scrutinee)
        (List.map Hir.lower_case cases)
  | Ast.Raise exception_ ->
      let exception_name =
        gen_expression_ast emitter registry current_module exception_
      in
      let result = temp emitter "raise" in
      emitf emitter "PValue %s = pia_raise(%s);" result exception_name;
      result
  | Ast.Try (body, cases) ->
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
      emit_block_value emitter registry current_module body result;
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
      gen_match_cases emitter registry current_module caught result catch_done
        cases;
      (match emitter.exn_frames with
      | _ :: rest -> emitter.exn_frames <- rest
      | [] -> ());
      emitf emitter "if (!%s) pia_raise(%s);" catch_done caught;
      emit emitter "}";
      result
  | Ast.TryFinally (body, cases, finalizer) ->
      gen_try_finally emitter registry current_module body cases finalizer
  | Ast.FString parts ->
      let result = temp emitter "fstring" in
      emitf emitter "PValue %s = pia_str(\"\");" result;
      List.iter
        (fun part ->
          let piece =
            match part with
            | Ast.FLiteral text -> Literals.literal_string emitter text
            | Ast.FExpression expression ->
                let value =
                  gen_expression_ast emitter registry current_module expression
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
  | Ast.Index (collection, index) ->
      let collection_name =
        gen_expression_ast emitter registry current_module collection
      in
      let index_name =
        gen_expression_ast emitter registry current_module index
      in
      let result = temp emitter "index" in
      emitf emitter "PValue %s = pia_index(%s, %s);" result collection_name
        index_name;
      result

and gen_binary emitter registry current_module operator left right =
  match operator with
  | Ast.And ->
      let result = temp emitter "and" in
      let left_name = gen_expression_ast emitter registry current_module left in
      emitf emitter "PValue %s = pia_bool(0);" result;
      emitf emitter "if (pia_truth(%s)) {" left_name;
      let right_name =
        gen_expression_ast emitter registry current_module right
      in
      emitf emitter "%s = pia_bool(pia_truth(%s));" result right_name;
      emit emitter "}";
      result
  | Ast.Or ->
      let result = temp emitter "or" in
      let left_name = gen_expression_ast emitter registry current_module left in
      emitf emitter "PValue %s = pia_bool(1);" result;
      emitf emitter "if (!pia_truth(%s)) {" left_name;
      let right_name =
        gen_expression_ast emitter registry current_module right
      in
      emitf emitter "%s = pia_bool(pia_truth(%s));" result right_name;
      emit emitter "}";
      result
  | _ ->
      let left_name = gen_expression_ast emitter registry current_module left in
      let right_name =
        gen_expression_ast emitter registry current_module right
      in
      let result = temp emitter "binary" in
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
        | Ast.And | Ast.Or -> assert false
      in
      emitf emitter "PValue %s = %s;" result runtime;
      result

and gen_closure emitter registry current_module closure =
  let converted =
    Mir.convert_closure ~dictionary_captures:emitter.current_dictionary_params
      ~mono_resolver:(mono_clone_for emitter registry current_module)
      closure
  in
  emit_converted_closure emitter registry current_module converted

and emit_converted_closure emitter registry current_module converted =
  let closure_name = temp emitter "closure_fn" in
  let param_names =
    List.map (fun param -> param.Mir.name) converted.Mir.params
  in
  let captures = converted.Mir.environment in
  let saved_output = emitter.output in
  let saved_exn_frames = emitter.exn_frames in
  let saved_finalizers = emitter.finalizers in
  let generated_body = Buffer.create 1024 in
  emitter.output <- generated_body;
  emitter.exn_frames <- [];
  emitter.finalizers <- [];
  let result = temp emitter "closure_result" in
  emitf emitter "PValue %s = pia_unit();" result;
  emit_block_value emitter registry current_module
    (List.map
       (fun statement ->
         Hir.to_ast_statement (Mir.to_hir_mir_statement statement))
       converted.Mir.body)
    result;
  let rendered_body = Buffer.contents generated_body in
  emitter.output <- saved_output;
  emitter.exn_frames <- saved_exn_frames;
  emitter.finalizers <- saved_finalizers;
  emitf_aux emitter "PValue %s(PValue *pia_args, void *pia_env) {" closure_name;
  if captures = [] then emit_aux emitter "    (void)pia_env;"
  else emit_aux emitter "    PValue **pia_captures = (PValue **)pia_env;";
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

and gen_indirect_call emitter registry current_module callee
    (arguments : Ast.argument list) =
  let callee_name = gen_expression_ast emitter registry current_module callee in
  let render_plain_argument (argument : Ast.argument) =
    gen_expression_ast emitter registry current_module argument.value
  in
  let render_dictionary_value value =
    match value with
    | Ast.Variable name -> local_value name
    | Ast.Literal (Ast.StringLiteral key) ->
        let result = temp emitter "dictionary" in
        emitf emitter "PValue %s = pia_dictionary_from_dispatch_name(%s);"
          result (c_string key);
        result
    | _ -> gen_expression_ast emitter registry current_module value
  in
  let render_argument (argument : Ast.argument) =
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

and gen_call emitter registry current_module callee
    (arguments : Ast.argument list) =
  match callee with
  | Ast.Constructor name ->
      let key = constructor_key current_module name in
      let argument_names =
        List.map
          (fun (argument : Ast.argument) ->
            gen_expression_ast emitter registry current_module argument.value)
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
  | Ast.Variable name ->
      gen_named_call emitter registry current_module name arguments
  | callee -> gen_indirect_call emitter registry current_module callee arguments

and gen_named_call emitter registry current_module name
    (arguments : Ast.argument list) =
  let render_plain_argument (argument : Ast.argument) =
    gen_expression_ast emitter registry current_module argument.value
  in
  let render_dictionary_argument (argument : Ast.argument) =
    match argument.value with
    | Ast.Variable name -> local_value name
    | Ast.Literal (Ast.StringLiteral key) ->
        let result = temp emitter "dictionary" in
        emitf emitter "PValue %s = pia_dictionary_from_dispatch_name(%s);"
          result (c_string key);
        let matching =
          Hashtbl.fold
            (fun trait_key impls accumulated ->
              if accumulated <> None then accumulated
              else
                let methods =
                  match find_in registry.Check.traits trait_key with
                  | Some trait ->
                      List.map
                        (fun trait_method ->
                          trait_method.Check.trait_method_name)
                        trait.trait_methods
                  | None -> []
                in
                List.find_opt
                  (fun impl ->
                    List.exists
                      (fun method_name ->
                        Check.trait_dispatch_name
                          ~type_args:impl.Check.impl_trait_type_args trait_key
                          method_name
                        = key)
                      methods)
                  impls
                |> Option.map (fun impl -> (trait_key, impl)))
            registry.Check.trait_impls None
        in
        (match matching with
        | None -> ()
        | Some (trait_key, impl) ->
            let rendered_type_args =
              Check.rendered_type_args impl.Check.impl_trait_type_args
            in
            emitf emitter "pia_dictionary_set_rendered_type_args(%s, %s);"
              result
              (c_string rendered_type_args);
            emitf emitter "pia_dictionary_set_key(%s, %s);" result
              (c_string impl.Check.impl_type_key);
            let methods =
              match find_in registry.Check.traits trait_key with
              | Some trait ->
                  List.map
                    (fun trait_method -> trait_method.Check.trait_method_name)
                    trait.trait_methods
              | None -> []
            in
            List.iter
              (fun method_name ->
                let target =
                  Check.trait_dispatch_name
                    ~type_args:impl.Check.impl_trait_type_args trait_key
                    method_name
                in
                emitf emitter "pia_dictionary_add_target(%s, %s);" result
                  (c_string target))
              methods;
            List.iter
              (fun (name, type_) ->
                let rendered_type = Check.trait_type_key type_ in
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
              impl.Check.impl_associated_types);
        result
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
        match find_in registry.Check.functions name with
        | Some func -> Some func
        | None ->
            find_in registry.Check.functions
              (constructor_key current_module name)
      in
      match func with
      | Some func ->
          let explicit_count = List.length func.Check.func_params in
          let dictionary_count =
            List.length (Check.trait_dictionary_requirements registry func)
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
  let argument_names = rendered_arguments in
  let result = temp emitter "call" in
  match name with
  | "print" ->
      emitf emitter "PValue %s = pia_print(%s);" result
        (String.concat ", " argument_names);
      result
  | "secure_log" ->
      emitf emitter "PValue %s = pia_secure_log(%s);" result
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
      if find_in registry.Check.constructors key <> None then (
        emitf emitter "PValue %s = %s(%s);" result (constructor_name key)
          (String.concat ", " argument_names);
        result)
      else if find_in registry.Check.functions key <> None then (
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
        Check.fail ~code:"E_CODEGEN"
          ~message:("unknown call target `" ^ name ^ "`")
          ()

and gen_match emitter registry current_module scrutinee cases =
  let scrutinee =
    Mir.to_hir_mir_expression
      (Mir.erase_expression_types
         (Mir.ssa_rename_expression
            (Mir.rewrite_function_value_expression
               (mono_clone_for emitter registry current_module)
               (optimize_expression_named emitter current_module
                  (Mir.rewrite_expression
                     (mono_clone_for emitter registry current_module)
                     (Mir.lower_expression scrutinee))))))
  in
  let cases =
    List.map Mir.to_hir_mir_case
      (List.map Mir.erase_case_types
         (List.map
            (fun case ->
              let case = optimize_case_named emitter current_module case in
              let guard =
                Option.map
                  (fun guard ->
                    Mir.rewrite_function_value_expression
                      (mono_clone_for emitter registry current_module)
                      (Mir.rewrite_expression
                         (mono_clone_for emitter registry current_module)
                         guard))
                  case.guard
              in
              {
                case with
                guard;
                body =
                  Mir.rewrite_function_values
                    (mono_clone_for emitter registry current_module)
                    case.body;
              })
            (Mir.lower_cases cases)))
  in
  gen_match_ast emitter registry current_module (Hir.to_ast scrutinee)
    (List.map Hir.to_ast_case cases)

and gen_match_ast emitter registry current_module scrutinee cases =
  let module Match_gen = Cgen_match.MakeGenMatch (struct
    let gen_expression expression =
      gen_expression emitter registry current_module (Hir.lower expression)

    let temp prefix = temp emitter prefix
    let emitf fmt = emitf emitter fmt

    let gen_match_cases scrut result done_name cases =
      gen_match_cases emitter registry current_module scrut result done_name
        cases
  end) in
  Match_gen.gen_match scrutinee cases

and gen_match_cases emitter registry current_module scrut result done_name cases
    =
  let module Match_cases = Cgen_match.Make (struct
    let emit = emit emitter
    let emitf fmt = emitf emitter fmt

    let emit_pattern scrut pattern success =
      Patterns.emit_pattern emitter registry scrut pattern success

    let emit_block_value statements result =
      emit_block_value emitter registry current_module statements result

    let gen_expression expression =
      gen_expression emitter registry current_module (Hir.lower expression)
  end) in
  Match_cases.gen_match_cases scrut result done_name cases

and gen_try_finally emitter registry current_module body cases finalizer =
  let module Exceptions = Cgen_exceptions.Make (struct
    let emit = emit emitter
    let emitf fmt = emitf emitter fmt
    let temp prefix = temp emitter prefix

    let gen_expression expression =
      gen_expression emitter registry current_module (Hir.lower expression)

    let gen_match_cases scrut result done_name cases =
      gen_match_cases emitter registry current_module scrut result done_name
        cases

    let emit_block_value statements result =
      emit_block_value emitter registry current_module statements result

    let emit_finalizer_block scope rest =
      emit_finalizer_block emitter registry current_module scope rest

    let emit_return_restore () = emit_return_restore emitter

    let unwind_return scopes =
      unwind_return emitter registry current_module scopes

    let emit_return_cleanup () =
      emit_return_cleanup emitter registry current_module

    let exn_frames () = emitter.exn_frames
    let set_exn_frames frames = emitter.exn_frames <- frames
    let finalizers () = emitter.finalizers
    let set_finalizers scopes = emitter.finalizers <- scopes
  end) in
  Exceptions.gen_try_finally body cases finalizer

and emit_finalizer_block emitter registry current_module scope rest =
  let module Finalizers = Cgen_exceptions.MakeFinalizers (struct
    let emitf fmt = emitf emitter fmt
    let emit_block = emit_block_ast emitter registry current_module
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
    let emit_block = emit_block_ast emitter registry current_module
    let exn_frames () = emitter.exn_frames
    let finalizers () = emitter.finalizers
    let set_finalizers finalizers = emitter.finalizers <- finalizers
  end) in
  Finalizers.unwind_return scopes

and emit_return_cleanup emitter registry current_module =
  let module Finalizers = Cgen_exceptions.MakeFinalizers (struct
    let emitf fmt = emitf emitter fmt
    let emit_block = emit_block_ast emitter registry current_module
    let exn_frames () = emitter.exn_frames
    let finalizers () = emitter.finalizers
    let set_finalizers finalizers = emitter.finalizers <- finalizers
  end) in
  Finalizers.emit_return_cleanup ()

and emit_block_ast emitter registry current_module statements =
  emit emitter "{";
  List.iter (emit_statement_ast emitter registry current_module) statements;
  emit emitter "}"

and emit_block_value emitter registry current_module statements result =
  let statements =
    List.map Hir.to_ast_statement
      (List.map Mir.to_hir_mir_statement
         (Mir.erase_block_types
            (Mir.eliminate_dead_code
               (Mir.ssa_rename_block
                  (Mir.rewrite_aliased_function_values
                     (mono_clone_for emitter registry current_module)
                     (Mir.rewrite_function_values
                        (mono_clone_for emitter registry current_module)
                        (Mir.rewrite_calls
                           (mono_clone_for emitter registry current_module)
                           (optimize_block_named emitter current_module
                              (Mir.lower_block
                                 (List.map Hir.lower_statement
                                    statements))))))))))
  in
  emit emitter "{";
  let rec scan remaining =
    match remaining with
    | [] -> emitf emitter "%s = pia_unit();" result
    | [ Ast.Expr expression ] ->
        let value =
          gen_expression_ast emitter registry current_module expression
        in
        emitf emitter "%s = %s;" result value
    | [ statement ] ->
        emit_statement_ast emitter registry current_module statement;
        emitf emitter "%s = pia_unit();" result
    | statement :: rest ->
        emit_statement_ast emitter registry current_module statement;
        scan rest
  in
  scan statements;
  emit emitter "}"

and emit_statement_ast emitter registry current_module statement =
  match statement with
  | Ast.Expr expression ->
      ignore (gen_expression_ast emitter registry current_module expression)
  | Ast.Let let_decl ->
      let cell = local_name let_decl.let_name in
      if let_decl.let_recursive then (
        emitf emitter "PValue *%s = pia_alloc();" cell;
        emitf emitter "*%s = pia_unit();" cell;
        let value =
          gen_expression_ast emitter registry current_module let_decl.let_value
        in
        emitf emitter "*%s = %s;" cell value)
      else
        let value =
          gen_expression_ast emitter registry current_module let_decl.let_value
        in
        emitf emitter "PValue *%s = pia_alloc();" cell;
        emitf emitter "*%s = %s;" cell value
  | Ast.Assign (name, value, _) ->
      let value_name =
        gen_expression_ast emitter registry current_module value
      in
      emitf emitter "*%s = %s;" (local_name name) value_name
  | Ast.FieldAssign (name, field, value, _) ->
      let value_name =
        gen_expression_ast emitter registry current_module value
      in
      emitf emitter "pia_field_set(*%s, %s, %s);" (local_name name)
        (c_string field) value_name
  | Ast.NestedFieldAssign (name, field_path, value, _) -> (
      let value_name =
        gen_expression_ast emitter registry current_module value
      in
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
          let record =
            render_record (local_value name) (List.rev reversed_parents)
          in
          emitf emitter "pia_field_set(%s, %s, %s);" record
            (c_string final_field) value_name
      | [] -> Check.fail ~code:"E_CODEGEN" ~message:"empty nested field path" ()
      )
  | Ast.IndexAssign (name, index, value, _) ->
      let index_name =
        gen_expression_ast emitter registry current_module index
      in
      let value_name =
        gen_expression_ast emitter registry current_module value
      in
      emitf emitter "pia_index_set(*%s, %s, %s);" (local_name name) index_name
        value_name
  | Ast.Return (value, _) -> (
      match value with
      | None ->
          emit_return_cleanup emitter registry current_module;
          emit emitter "return pia_unit();"
      | Some value ->
          let value_name =
            gen_expression_ast emitter registry current_module value
          in
          emit_return_cleanup emitter registry current_module;
          emitf emitter "return %s;" value_name)
  | Ast.If if_stmt ->
      let rec emit_if condition then_body elifs else_body =
        let condition_name =
          gen_expression_ast emitter registry current_module condition
        in
        emitf emitter "if (pia_truth(%s))" condition_name;
        emit_block_ast emitter registry current_module then_body;
        match elifs with
        | [] -> (
            match else_body with
            | None -> ()
            | Some body ->
                emit emitter "else";
                emit_block_ast emitter registry current_module body)
        | (next_condition, next_body) :: rest ->
            emit emitter "else {";
            emit_if next_condition next_body rest else_body;
            emit emitter "}"
      in
      emit_if if_stmt.condition if_stmt.then_body if_stmt.elifs
        if_stmt.else_body
  | Ast.While (condition, body, _) ->
      emit emitter "for (;;) {";
      let condition_value =
        gen_expression_ast emitter registry current_module condition
      in
      emitf emitter "if (!pia_truth(%s)) break;" condition_value;
      List.iter (emit_statement_ast emitter registry current_module) body;
      emit emitter "}"
  | Ast.For (name, iterable, body, _) ->
      let list_name =
        gen_expression_ast emitter registry current_module iterable
      in
      let index_name = temp emitter "index" in
      let count_name = temp emitter "count" in
      emitf emitter
        "if (%s.tag != P_LIST) pia_fail(\"`for` requires list iterable\");"
        list_name;
      emitf emitter "size_t %s = %s.item_count;" count_name list_name;
      emitf emitter "for (size_t %s = 0; %s < %s; %s++) {" index_name index_name
        count_name index_name;
      let cell = local_name name in
      emitf emitter "PValue *%s = pia_alloc();" cell;
      emitf emitter "*%s = %s.items[%s];" cell list_name index_name;
      emit_block_ast emitter registry current_module body;
      emit emitter "}"
  | Ast.With (_, body, _) -> emit_block_ast emitter registry current_module body
  | Ast.Errdefer _ -> ()

let emit_pattern = Patterns.emit_pattern
let _ = emit_pattern
let literal_string = Literals.literal_string
let gen_literal = Literals.gen_literal
let _ = (literal_string, gen_literal)

let c_params count =
  if count = 0 then "void"
  else
    String.concat ", "
      (List.init count (fun index -> Printf.sprintf "PValue a%d" index))

let c_args count =
  String.concat ", " (List.init count (fun index -> Printf.sprintf "a%d" index))

let constructor_arity registry constructor =
  match constructor.Check.ctor_kind with
  | Check.RecordConstructor -> (
      match find_in registry.Check.types constructor.ctor_type with
      | Some { kind = Check.RecordType fields; _ } -> List.length fields
      | _ -> 0)
  | Check.EnumConstructor -> (
      match find_in registry.Check.types constructor.ctor_type with
      | Some { kind = Check.EnumType cases; _ } -> (
          match
            List.find_opt
              (fun case ->
                case.Check.enum_case_name = constructor.ctor_short_name)
              cases
          with
          | Some case -> List.length case.enum_payload
          | None -> 0)
      | _ -> 0)
  | Check.ExceptionConstructor -> (
      match
        find_in registry.Check.exception_payloads
          constructor.ctor_qualified_name
      with
      | Some payload -> List.length payload
      | None -> 0)

let emit_constructor_definitions emitter registry =
  let constructors =
    Hashtbl.fold
      (fun _ constructor accumulated -> constructor :: accumulated)
      registry.Check.constructors []
    |> List.sort (fun left right ->
           compare left.Check.ctor_qualified_name
             right.Check.ctor_qualified_name)
  in
  List.iter
    (fun constructor ->
      let name = constructor_name constructor.Check.ctor_qualified_name in
      let count = constructor_arity registry constructor in
      let short_name = constructor.ctor_short_name in
      emitf emitter "PValue %s(%s);" name (c_params count);
      match constructor.ctor_kind with
      | Check.RecordConstructor ->
          let field_names =
            match find_in registry.Check.types constructor.ctor_type with
            | Some { kind = Check.RecordType fields; _ } ->
                List.map (fun field -> field.Check.field_name) fields
            | _ -> []
          in
          let type_short_name = constructor.ctor_short_name in
          emitf emitter "PValue %s(%s) {" name (c_params count);
          (if count = 0 then
             emitf emitter "return pia_record_new(%s, 0, NULL, NULL);"
               (c_string type_short_name)
           else
             let rendered_field_names =
               String.concat ", " (List.map c_string field_names)
             in
             let rendered_args =
               String.concat ", "
                 (List.init count (fun index -> Printf.sprintf "a%d" index))
             in
             emitf emitter "PValue items[%d] = { %s };" count rendered_args;
             emitf emitter "const char *field_names[%d] = { %s };" count
               rendered_field_names;
             emitf emitter "return pia_record_new(%s, %d, field_names, items);"
               (c_string type_short_name) count);
          emit emitter "}"
      | Check.EnumConstructor ->
          emitf emitter "PValue %s(%s) {" name (c_params count);
          if count = 0 then
            emitf emitter "return pia_enum_new(%s, 0, NULL);"
              (c_string short_name)
          else (
            emitf emitter "PValue items[%d] = { %s };" count (c_args count);
            emitf emitter "return pia_enum_new(%s, %d, items);"
              (c_string short_name) count);
          emit emitter "}"
      | Check.ExceptionConstructor ->
          emitf emitter "PValue %s(%s) {" name (c_params count);
          if count = 0 then
            emitf emitter "return pia_exception_new(%s, 0, NULL);"
              (c_string short_name)
          else (
            emitf emitter "PValue items[%d] = { %s };" count (c_args count);
            emitf emitter "return pia_exception_new(%s, %d, items);"
              (c_string short_name) count);
          emit emitter "}")
    constructors

let emit_function_prototypes emitter registry =
  let functions =
    Hashtbl.fold
      (fun _ func accumulated -> func :: accumulated)
      registry.Check.functions []
    |> List.sort (fun left right ->
           compare left.Check.func_qualified_name
             right.Check.func_qualified_name)
  in
  List.iter
    (fun func ->
      let dictionary_count =
        List.length (Check.trait_dictionary_requirements registry func)
      in
      emitf emitter "PValue %s(%s);"
        (func_name func.Check.func_qualified_name)
        (c_params (List.length func.func_params + dictionary_count));
      List.iter
        (fun suffix ->
          emitf emitter "PValue %s(%s);"
            (func_name (func.Check.func_qualified_name ^ "__mono_" ^ suffix))
            (c_params (List.length func.func_params + dictionary_count)))
        (clone_suffixes_for emitter func.Check.func_qualified_name);
      emitf emitter "PValue %s(PValue *pia_args, void *pia_env);"
        (function_pointer_name func.Check.func_qualified_name);
      List.iter
        (fun suffix ->
          let clone_name =
            func.Check.func_qualified_name ^ "__mono_" ^ suffix
          in
          if Hashtbl.mem emitter.mono_value_clones clone_name then
            emitf emitter "PValue %s(PValue *pia_args, void *pia_env);"
              (function_pointer_name clone_name))
        (clone_suffixes_for emitter func.Check.func_qualified_name))
    functions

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
  emitf emitter "PValue %s(%s) {" rendered_dispatch_name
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
  emitf emitter "PValue %s(%s) {" rendered_dispatch_name
    rendered_dispatch_params;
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
          (fun accumulated (trait_method : Check.trait_method_info) ->
            let method_impls =
              match Hashtbl.find_opt registry.Check.trait_impls trait_key with
              | Some impls ->
                  List.filter
                    (fun impl ->
                      impl.Check.impl_method_name
                      = trait_method.trait_method_name)
                    impls
              | None -> []
            in
            let requested_type_args =
              let from_impls =
                List.map
                  (fun impl -> impl.Check.impl_trait_type_args)
                  method_impls
              in
              let from_functions =
                Hashtbl.fold
                  (fun _ func accumulated ->
                    List.filter_map
                      (fun (_, name, type_args) ->
                        if name = trait_key then Some type_args else None)
                      func.Check.func_type_constraint_args
                    @ accumulated)
                  registry.Check.functions []
              in
              ([] :: from_impls) @ from_functions
            in
            let rendered_requested =
              List.map Check.rendered_type_args requested_type_args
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
                        Check.rendered_type_args type_args = rendered_args)
                      requested_type_args
                  with
                  | Some type_args -> type_args
                  | None -> []
                in
                let dispatch_name =
                  Check.trait_dispatch_name ~type_args trait_key
                    trait_method.trait_method_name
                in
                let impls =
                  List.filter
                    (fun impl ->
                      impl.Check.impl_method_name
                      = trait_method.trait_method_name
                      && Check.rendered_type_args
                           impl.Check.impl_trait_type_args
                         = rendered_args)
                    method_impls
                in
                let dictionary_enabled =
                  List.exists Check.trait_dictionary_type_has_vars type_args
                in
                let dictionary_impls =
                  if dictionary_enabled then
                    List.map
                      (fun impl ->
                        ( Check.trait_dispatch_name
                            ~type_args:impl.Check.impl_trait_type_args trait_key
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
          accumulated trait.Check.trait_methods)
      registry.Check.traits []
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
      emitf emitter "PValue %s(%s) {" rendered_dispatch_name
        rendered_dispatch_params;
      let emit_impl_call impl =
        let call =
          func_name impl.Check.impl_func_name ^ "(" ^ rendered_call_args ^ ")"
        in
        match impl.Check.impl_runtime_tag with
        | "P_RECORD" | "P_ENUM" | "P_EXCEPTION" ->
            emitf emitter
              "if (a0.tag == %s && strcmp(a0.name, %s) == 0) return %s;"
              impl.Check.impl_runtime_tag
              (c_string impl.Check.impl_runtime_name)
              call
        | tag ->
            if tag = "" then emitf emitter "return %s;" call
            else emitf emitter "if (a0.tag == %s) return %s;" tag call
      in
      let emit_dictionary_impl_call (concrete_dispatch_name, impl) =
        let call =
          func_name impl.Check.impl_func_name ^ "(" ^ rendered_call_args ^ ")"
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
      registry.Check.functions []
    |> List.sort (fun left right ->
           compare left.Check.func_qualified_name
             right.Check.func_qualified_name)
  in
  List.iter
    (fun func ->
      let name = func.Check.func_qualified_name in
      let count = List.length func.func_params in
      let dictionary_count =
        List.length (Check.trait_dictionary_requirements registry func)
      in
      let total_count = count + dictionary_count in
      let wrapper_name = function_pointer_name name in
      emitf emitter "PValue %s(PValue *pia_args, void *pia_env) {" wrapper_name;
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
            emitf emitter "PValue %s(PValue *pia_args, void *pia_env) {"
              (function_pointer_name clone_name);
            emit emitter "    (void)pia_env;";
            if total_count = 0 then emit emitter "    (void)pia_args;";
            emitf emitter "    return %s(%s);" (func_name clone_name)
              (String.concat ", " arguments);
            emit emitter "}"))
        (clone_suffixes_for emitter name))
    functions

let emit_function_named emitter registry current_module ~name checked_function =
  let info = checked_function.Check_driver.checked_function_info in
  let dictionary_requirements =
    Check.trait_dictionary_requirements registry info
  in
  let rendered_params =
    List.map
      (fun param ->
        Printf.sprintf "PValue %s" (local_name param.Check.param_name ^ "_arg"))
      info.func_params
    @ List.map
        (fun requirement ->
          Printf.sprintf "PValue %s"
            (local_name requirement.Check.dictionary_param_name ^ "_arg"))
        dictionary_requirements
  in
  let params =
    if rendered_params = [] then "void" else String.concat ", " rendered_params
  in
  emitf emitter "PValue %s(%s) {" (func_name name) params;
  List.iter
    (fun param ->
      let cell = local_name param.Check.param_name in
      emitf emitter "PValue *%s = pia_alloc();" cell;
      emitf emitter "*%s = %s;" cell (cell ^ "_arg"))
    info.func_params;
  List.iter
    (fun requirement ->
      let cell = local_name requirement.Check.dictionary_param_name in
      emitf emitter "PValue *%s = pia_alloc();" cell;
      emitf emitter "*%s = %s;" cell (cell ^ "_arg"))
    dictionary_requirements;
  let result = temp emitter "result" in
  let previous_dictionary_params = emitter.current_dictionary_params in
  emitter.current_dictionary_params <-
    List.map
      (fun requirement -> requirement.Check.dictionary_param_name)
      dictionary_requirements;
  emitf emitter "PValue %s = pia_unit();" result;
  emit_block_value emitter registry current_module
    checked_function.checked_function_body result;
  emitf emitter "return %s;" result;
  emit emitter "}";
  emitter.current_dictionary_params <- previous_dictionary_params

let emit_function emitter registry current_module checked_function =
  let info = checked_function.Check_driver.checked_function_info in
  emit_function_named emitter registry current_module
    ~name:info.Check.func_qualified_name checked_function;
  List.iter
    (fun suffix ->
      emit_function_named emitter registry current_module
        ~name:(info.Check.func_qualified_name ^ "__mono_" ^ suffix)
        checked_function)
    (clone_suffixes_for emitter info.Check.func_qualified_name)

let emit_module_values emitter (checked_module : Check_driver.checked_module) =
  List.iter
    (fun checked_value ->
      let info = checked_value.Check_driver.checked_value_info in
      emitf emitter "PValue %s;" (value_name info.value_qualified_name))
    checked_module.Check_driver.checked_values

let emit_module_value_prototypes emitter
    (checked_module : Check_driver.checked_module) =
  List.iter
    (fun checked_value ->
      let info = checked_value.Check_driver.checked_value_info in
      emitf emitter "extern PValue %s;" (value_name info.value_qualified_name))
    checked_module.checked_values

let emit_module_init emitter registry current_module
    (checked_module : Check_driver.checked_module) =
  let init_name = "pia_init_" ^ mangle current_module in
  emitf emitter "void %s(void);" init_name;
  emitf emitter "void %s(void) {" init_name;
  List.iter
    (fun checked_value ->
      let info = checked_value.Check_driver.checked_value_info in
      let value_name = value_name info.value_qualified_name in
      emit emitter "{";
      let rendered =
        gen_expression_ast emitter registry current_module
          checked_value.checked_value_expression
      in
      emitf emitter "%s = %s;" value_name rendered;
      emit emitter "}")
    checked_module.checked_values;
  emit emitter "}"

let find_main checked_modules =
  List.find_opt
    (fun checked_function ->
      checked_function.Check_driver.checked_function_info.func_short_name
      = "main")
    (List.concat_map
       (fun checked_module -> checked_module.Check_driver.checked_functions)
       checked_modules)

let emit_c_main emitter checked_modules =
  let inits =
    List.map
      (fun checked_module ->
        "pia_init_"
        ^ mangle checked_module.Check_driver.checked_module_name
        ^ "();")
      checked_modules
  in
  let main_call =
    match find_main checked_modules with
    | None -> [ "return 0;" ]
    | Some checked_main -> (
        let info = checked_main.Check_driver.checked_function_info in
        let params = info.func_params in
        let call_name = func_name info.func_qualified_name in
        match Check.prune info.func_return with
        | Check.TUnit -> (
            match params with
            | [] -> [ call_name ^ "();"; "return 0;" ]
            | [ param ] -> (
                match Check.prune param.param_type with
                | Check.TList Check.TStr ->
                    let rendered =
                      [
                        "PValue *pia_argv_values = (PValue \
                         *)pia_xmalloc(sizeof(PValue) * (size_t)(argc - 1));";
                        "for (int pia_argv_index = 1; pia_argv_index < argc; \
                         pia_argv_index++) pia_argv_values[pia_argv_index - 1] \
                         = pia_str(argv[pia_argv_index]);";
                        "PValue pia_argv_list = pia_list((size_t)(argc - 1), \
                         pia_argv_values);";
                        call_name ^ "(pia_argv_list);";
                        "return 0;";
                      ]
                    in
                    rendered
                | _ ->
                    Check.fail ~code:"E_TYPE_RETURN"
                      ~message:"`main` parameter must be `list[str]`" ())
            | _ ->
                Check.fail ~code:"E_TYPE_ARITY"
                  ~message:"`main` expects no arguments or `argv: list[str]`" ()
            )
        | _ ->
            Check.fail ~code:"E_TYPE_RETURN" ~message:"`main` must return unit"
              ())
  in
  emit emitter "int main(int argc, char **argv) {";
  List.iter (emit emitter) inits;
  let argc_used =
    match find_main checked_modules with
    | Some checked_main ->
        checked_main.Check_driver.checked_function_info.func_params <> []
    | None -> false
  in
  if not argc_used then emit emitter "(void)argc; (void)argv;";
  List.iter (emit emitter) main_call;
  emit emitter "}"

let generate checked =
  let registry = checked.Check_driver.registry in
  let checked_modules = checked.modules in
  let emitter = create_emitter () in
  collect_monomorphization_clones emitter registry checked_modules;
  collect_inline_functions emitter checked_modules;
  emit emitter "#include \"pia_runtime.h\"";
  emit_constructor_definitions emitter registry;
  emit_function_prototypes emitter registry;
  emit_checked_kind_dispatch emitter
    (checked_kind_dictionary_keys registry checked_modules);
  emit_trait_dispatch emitter registry;
  emit_function_ptr_wrappers emitter registry;
  List.iter (emit_module_value_prototypes emitter) checked_modules;
  List.iter
    (fun checked_module ->
      emitf emitter "void pia_init_%s(void);"
        (mangle checked_module.Check_driver.checked_module_name))
    checked_modules;
  List.iter (emit_module_values emitter) checked_modules;
  List.iter
    (fun checked_module ->
      let current_module = checked_module.Check_driver.checked_module_name in
      List.iter
        (emit_function emitter registry current_module)
        checked_module.checked_functions)
    checked_modules;
  List.iter
    (fun checked_module ->
      emit_module_init emitter registry
        checked_module.Check_driver.checked_module_name checked_module)
    checked_modules;
  emit emitter (Buffer.contents emitter.auxiliary);
  emit_c_main emitter checked_modules;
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

let build checked ~output_path =
  let generated_c = output_path ^ ".c" in
  let log_path = output_path ^ ".build.log" in
  let c_source = generate checked in
  (try write_file generated_c c_source
   with Sys_error message ->
     Check.fail ~code:"E_BUILD"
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
        Check.fail ~code:"E_BUILD"
          ~message:
            "pia C runtime not found (pia_runtime.c/pia_runtime.h); set \
             PIA_RUNTIME_DIR to the runtime directory"
          ()
  in
  let runtime_c = Filename.concat runtime_dir "pia_runtime.c" in
  let command =
    Printf.sprintf "%s -std=c99 -O2 -I%s -o %s %s %s -lm 2>%s"
      (shell_quote c_compiler) (shell_quote runtime_dir)
      (shell_quote output_path) (shell_quote generated_c)
      (shell_quote runtime_c) (shell_quote log_path)
  in
  let status = Sys.command command in
  (if status <> 0 then
     let log = match read_file log_path with Some log -> log | None -> "" in
     Check.fail ~code:"E_BUILD"
       ~message:("C compiler rejected generated program\n" ^ log)
       ~hints:[ "generated C retained at `" ^ generated_c ^ "`" ]
       ()
   else
     match read_file log_path with
     | Some _ -> ( try Sys.remove log_path with Sys_error _ -> ())
     | None -> ());
  output_path
