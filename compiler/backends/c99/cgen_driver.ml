(* Per-function, per-module and whole-program emission driver as a
   service functor over the emission context, following
   Cgen_patterns.Make / Cgen_exceptions.Make: the generation cluster's
   entry points (block-value emission, expression generation) and the
   dispatch emitters are injected through the S module type and
   installed in the host module (cgen.ml), so the driver can split
   from the mutually recursive generation cluster without duplicating
   context plumbing. *)

module type S = sig
  val emit_block_value_hir :
    Cgen_context.t -> Hir.statement list -> string -> unit

  val gen_expression : Cgen_context.t -> Hir.expression -> string

  val emit_checked_kind_dispatch :
    Cgen_emitter.emitter ->
    Check_registry.registry ->
    (string * string) list ->
    unit

  val emit_trait_dispatch :
    Cgen_emitter.emitter -> Check_registry.registry -> unit

  val emit_function_ptr_wrappers :
    Cgen_emitter.emitter -> Check_registry.registry -> unit
end

module Make (S : S) = struct
  open Cgen_emitter
  open Cgen_mono
  open Cgen_decls

  (* A tail-call candidate is a `return <self>(...)` reachable
     without crossing a spawn_scope boundary or a closure body;
     the label is emitted only when at least one exists. *)
  let hir_has_tail_candidate ~fname statements =
    let is_self_call expr =
      match expr.Hir.node with
      | Hir.Call (callee, _) -> (
          match callee.Hir.node with Hir.Variable n -> n = fname | _ -> false)
      | _ -> false
    in
    let rec expr_has depth expr =
      match expr.Hir.node with
      | Hir.Closure _ -> false
      | Hir.Match (_, cases) ->
          List.exists
            (fun case -> List.exists (stmt_has depth) case.Hir.body)
            cases
      | Hir.Try (body, cases) | Hir.TryFinally (body, cases, _) ->
          List.exists (stmt_has depth) body
          || List.exists
               (fun case -> List.exists (stmt_has depth) case.Hir.body)
               cases
      | Hir.Call (callee, args) ->
          expr_has depth callee
          || List.exists
               (fun (arg : Hir.argument) -> expr_has depth arg.value)
               args
      | Hir.CallIndirect (callee, args) ->
          expr_has depth callee
          || List.exists
               (fun (arg : Hir.argument) -> expr_has depth arg.value)
               args
      | Hir.List items
      | Hir.Tuple items
      | Hir.SetLiteral items
      | Hir.ArrayLiteral items ->
          List.exists (expr_has depth) items
      | Hir.MapLiteral pairs ->
          List.exists (fun (k, v) -> expr_has depth k || expr_has depth v) pairs
      | Hir.Field (e, _) | Hir.Unary (_, e) | Hir.Raise e -> expr_has depth e
      | Hir.Index (collection, index) ->
          expr_has depth collection || expr_has depth index
      | Hir.Binary (_, left, right) ->
          expr_has depth left || expr_has depth right
      | Hir.Conditional (condition, then_value, else_value) ->
          expr_has depth condition || expr_has depth then_value
          || expr_has depth else_value
      | Hir.FString parts ->
          List.exists
            (fun part ->
              match part with
              | Hir.FExpression e -> expr_has depth e
              | Hir.FLiteral _ -> false)
            parts
      | Hir.Literal _ | Hir.Variable _ | Hir.Constructor _
      | Hir.ConstructorValue _ ->
          false
    and stmt_has depth stmt =
      match stmt with
      | Hir.Return (Some expr, _) -> depth = 0 && is_self_call expr
      | Hir.Return (None, _) -> false
      | Hir.Expr e -> expr_has depth e
      | Hir.Let decl -> expr_has depth decl.Hir.let_value
      | Hir.Assign (_, e, _)
      | Hir.FieldAssign (_, _, e, _)
      | Hir.NestedFieldAssign (_, _, e, _) ->
          expr_has depth e
      | Hir.IndexAssign (_, index, e, _) ->
          expr_has depth index || expr_has depth e
      | Hir.If if_stmt -> (
          List.exists (stmt_has depth) if_stmt.Hir.then_body
          || List.exists
               (fun (_, body) -> List.exists (stmt_has depth) body)
               if_stmt.Hir.elifs
          ||
          match if_stmt.Hir.else_body with
          | Some body -> List.exists (stmt_has depth) body
          | None -> false)
      | Hir.While (_, body, _)
      | Hir.For (_, _, body, _)
      | Hir.With (_, body, _)
      | Hir.Borrow (_, _, _, body, _) ->
          List.exists (stmt_has depth) body
      | Hir.SpawnScope (body, _) -> List.exists (stmt_has (depth + 1)) body
      | Hir.Select (cases, _) ->
          List.exists
            (fun case -> List.exists (stmt_has depth) case.Hir.select_body)
            cases
      | Hir.Errdefer body -> List.exists (stmt_has depth) body
      | Hir.Break | Hir.Continue -> false
    in
    List.exists (stmt_has 0) statements

  let emit_function_named emitter registry current_module ~name checked_function
      =
    let info = checked_function.Checker.checked_function_info in
    let dictionary_requirements =
      Check_traits.trait_dictionary_requirements registry info
    in
    let rendered_params =
      List.map
        (fun param ->
          Printf.sprintf "PValue %s"
            (local_name param.Check_registry.param_name ^ "_arg"))
        info.func_params
      @ List.map
          (fun requirement ->
            Printf.sprintf "PValue %s"
              (local_name requirement.Check_registry.dictionary_param_name
              ^ "_arg"))
          dictionary_requirements
    in
    let params =
      if rendered_params = [] then "void"
      else String.concat ", " rendered_params
    in
    emitf emitter "PIA_WEAK PValue %s(%s) {" (func_name name) params;
    emit emitter "pia_stack_check();";
    emit emitter "pia_gc_safepoint();";
    List.iter
      (fun param ->
        let cell = local_name param.Check_registry.param_name in
        emitf emitter "PValue *%s = pia_alloc();" cell;
        emitf emitter "*%s = %s;" cell (cell ^ "_arg");
        emitf emitter "pia_gc_write_barrier(%s, sizeof(PValue));" cell)
      info.func_params;
    List.iter
      (fun requirement ->
        let cell =
          local_name requirement.Check_registry.dictionary_param_name
        in
        emitf emitter "PValue *%s = pia_alloc();" cell;
        emitf emitter "*%s = %s;" cell (cell ^ "_arg");
        emitf emitter "pia_gc_write_barrier(%s, sizeof(PValue));" cell)
      dictionary_requirements;
    let previous_function_name = emitter.current_function_name in
    let previous_param_names = emitter.current_param_names in
    let previous_no_tail_depth = emitter.no_tail_call_depth in
    emitter.current_function_name <- Some name;
    emitter.current_param_names <-
      List.map (fun param -> param.Check_registry.param_name) info.func_params;
    emitter.no_tail_call_depth <-
      (if dictionary_requirements = [] then 0 else 1);
    if
      emitter.no_tail_call_depth = 0
      && hir_has_tail_candidate ~fname:name
           checked_function.Checker.checked_function_body_hir
    then emit emitter "pia_tail_retry:;";
    let result = temp emitter "result" in
    let previous_dictionary_params = emitter.current_dictionary_params in
    emitter.current_dictionary_params <-
      List.map
        (fun requirement -> requirement.Check_registry.dictionary_param_name)
        dictionary_requirements;
    emitf emitter "PValue %s = pia_unit();" result;
    S.emit_block_value_hir
      (Cgen_context.create emitter registry current_module)
      checked_function.checked_function_body_hir result;
    emitf emitter "return %s;" result;
    emit emitter "}";
    emitter.current_dictionary_params <- previous_dictionary_params;
    emitter.current_function_name <- previous_function_name;
    emitter.current_param_names <- previous_param_names;
    emitter.no_tail_call_depth <- previous_no_tail_depth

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
          S.gen_expression
            (Cgen_context.create emitter registry current_module)
            checked_value.checked_value_hir
        in
        emitf emitter "%s = %s;" value_name rendered;
        emit emitter "}")
      checked_module.checked_values;
    emit emitter "}"

  let find_main checked_modules =
    List.find_opt
      (fun checked_function ->
        checked_function.Checker.checked_function_info.func_short_name = "main")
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
          (* `main` returns `unit` (exit 0) or `int` (process exit
             code); the parameter is either absent or `argv: list[str]`
             (the C `argv` after the program name). *)
          let returns_int =
            match Check_types.prune info.func_return with
            | Check_types.TUnit -> false
            | Check_types.TInt -> true
            | _ ->
                Check_error.fail ~code:"E_TYPE_RETURN"
                  ~message:"`main` must return unit or int" ()
          in
          let finish_call =
            if returns_int then
              [
                "if (pia_main_result.tag != P_INT) pia_fail(\"main must return \
                 int\");";
                "return (int)pia_main_result.int_value;";
              ]
            else [ "return 0;" ]
          in
          let call_and_finish arguments =
            if returns_int then
              ("PValue pia_main_result = " ^ call_name ^ "(" ^ arguments ^ ");")
              :: finish_call
            else (call_name ^ "(" ^ arguments ^ ");") :: finish_call
          in
          match params with
          | [] -> call_and_finish ""
          | [ param ] -> (
              match Check_types.prune param.param_type with
              | Check_types.TList Check_types.TStr ->
                  [
                    "PValue *pia_argv_values = (PValue \
                     *)pia_xmalloc(sizeof(PValue) * (size_t)(argc - 1));";
                    "for (int pia_argv_index = 1; pia_argv_index < argc; \
                     pia_argv_index++) pia_argv_values[pia_argv_index - 1] = \
                     pia_str(argv[pia_argv_index]);";
                    "PValue pia_argv_list = pia_list((size_t)(argc - 1), \
                     pia_argv_values);";
                    "pia_gc_register_root(&pia_argv_list, sizeof(PValue));";
                  ]
                  @ call_and_finish "pia_argv_list"
              | _ ->
                  Check_error.fail ~code:"E_TYPE_RETURN"
                    ~message:"`main` parameter must be `list[str]`" ())
          | _ ->
              Check_error.fail ~code:"E_TYPE_ARITY"
                ~message:"`main` expects no arguments or `argv: list[str]`" ())
    in
    emit emitter "int main(int argc, char **argv) {";
    emit emitter "pia_gc_init();";
    emit emitter "pia_stack_set_base();";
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

  (* Clones for instantiations of unconstrained generic functions owned
     by contract-only modules cannot be emitted from bodies (absent in
     the importer), so the importer emits weak thunks delegating to the
     type-erased original defined in the linked object — the same
     erased-original path indirect calls already use. If the object
     already defines a real clone for the same instantiation, both
     definitions are weak and either is correct. *)
  let emit_contract_clone_thunks emitter registry ~contract_prefixes =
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
        if
          List.exists
            (fun prefix ->
              String.starts_with ~prefix func.Check_registry.func_qualified_name)
            contract_prefixes
          && func.Check_registry.func_type_params <> []
          && func.Check_registry.func_type_constraints = []
          && func.Check_registry.func_type_constraint_args = []
        then
          let dictionary_count =
            List.length
              (Check_traits.trait_dictionary_requirements registry func)
          in
          let count = List.length func.func_params + dictionary_count in
          List.iter
            (fun suffix ->
              let clone_name =
                func.Check_registry.func_qualified_name ^ "__mono_" ^ suffix
              in
              emitf emitter "PIA_WEAK PValue %s(%s) {" (func_name clone_name)
                (c_params count);
              emitf emitter "return %s(%s);"
                (func_name func.Check_registry.func_qualified_name)
                (c_args count);
              emit emitter "}")
            (clone_suffixes_for emitter func.Check_registry.func_qualified_name))
      functions

  let generate_with_map checked ~object_mode ~debug_hooks =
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
    emitter.debug_hooks <- debug_hooks;
    collect_monomorphization_clones emitter registry checked_modules;
    collect_inline_functions emitter checked_modules;
    emit emitter "#include \"pia_runtime.h\"";
    (* Generated bodies use the standard library directly; the public
       runtime header deliberately includes only <stddef.h>/<stdint.h>/
       <setjmp.h>. Keep these in sync with generated-code needs. *)
    emit emitter "#include <errno.h>";
    emit emitter "#include <limits.h>";
    emit emitter "#include <math.h>";
    emit emitter "#include <stdio.h>";
    emit emitter "#include <stdlib.h>";
    emit emitter "#include <string.h>";
    (* Compile-time ABI guard: keep the expected version in sync with
       PIA_RUNTIME_ABI_VERSION in pia_runtime.h. A mismatched runtime
       header fails here instead of linking silently. *)
    emit emitter
      "typedef char pia_runtime_abi_check_v1[(PIA_RUNTIME_ABI_VERSION == 1) ? \
       1 : -1];";
    emit_constructor_definitions emitter registry
      ~skip_prefixes:contract_prefixes;
    emit_function_prototypes emitter registry;
    (* Extern declarations: prototypes for C symbols linked externally
       (Pia PValue ABI); no bodies are generated for them. *)
    Hashtbl.iter
      (fun _ info ->
        match info.Check_registry.func_extern with
        | None -> ()
        | Some symbol ->
            let count = List.length info.Check_registry.func_params in
            emitf emitter "extern PValue %s(%s);" symbol (c_params count))
      registry.Check_registry.functions;
    S.emit_checked_kind_dispatch emitter registry
      (Cgen_checked_kinds.checked_kind_dictionary_keys registry checked_modules);
    S.emit_trait_dispatch emitter registry;
    S.emit_function_ptr_wrappers emitter registry;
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
    emit_contract_clone_thunks emitter registry ~contract_prefixes;
    List.iter
      (fun checked_module ->
        if not (is_contract_module checked_module) then
          emit_module_init emitter registry
            checked_module.Checker.checked_module_name checked_module)
      checked_modules;
    let flush_base = emitter.output_lines in
    emit emitter (Buffer.contents emitter.auxiliary);
    if not object_mode then emit_c_main emitter checked_modules;
    ( Buffer.contents emitter.output,
      Cgen_emitter.finalize_source_map emitter ~flush_base )

  let generate checked ~object_mode ~debug_hooks =
    fst (generate_with_map checked ~object_mode ~debug_hooks)
end
