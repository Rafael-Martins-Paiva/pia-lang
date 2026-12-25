open Cgen_emitter

let find_in table name =
  if Hashtbl.mem table name then Some (Hashtbl.find table name) else None

let rec mono_type_suffix type_ =
  match Check_types.prune type_ with
  | Check_types.TUnit -> "unit"
  | Check_types.TBool -> "bool"
  | Check_types.TInt -> "int"
  | Check_types.TFloat -> "float"
  | Check_types.TStr -> "str"
  | Check_types.TBytes -> "bytes"
  | Check_types.TError -> "error"
  | Check_types.TVar var -> "var_" ^ var.Check_types.name
  | Check_types.TList element -> "list__" ^ mono_type_suffix element
  | Check_types.TTuple elements ->
      "tuple__" ^ String.concat "__" (List.map mono_type_suffix elements)
  | Check_types.TOption element -> "option__" ^ mono_type_suffix element
  | Check_types.TResult (ok, error) ->
      "result__" ^ mono_type_suffix ok ^ "__" ^ mono_type_suffix error
  | Check_types.TNamed (name, args) ->
      mangle name
      ^
      if args = [] then ""
      else "__" ^ String.concat "__" (List.map mono_type_suffix args)
  | Check_types.TFun (params, return_type) ->
      "fun__"
      ^ String.concat "__" (List.map mono_type_suffix params)
      ^ "__ret__"
      ^ mono_type_suffix return_type
  | Check_types.TFunNamed (params, return_type) ->
      "fun__"
      ^ String.concat "__"
          (List.map
             (fun (_, param_type, _) -> mono_type_suffix param_type)
             params)
      ^ "__ret__"
      ^ mono_type_suffix return_type
  | Check_types.TFunGeneric generic ->
      mono_type_suffix
        (Check_types.TFunNamed
           (generic.generic_named_params, generic.generic_return))

let mono_suffix type_args =
  String.concat "_" (List.map mono_type_suffix type_args)

let rec extract_type_bindings bindings param_type argument_type =
  match (Check_types.prune param_type, Check_types.prune argument_type) with
  | Check_types.TVar var, argument ->
      if List.mem_assoc var.Check_types.name bindings then bindings
      else (var.Check_types.name, argument) :: bindings
  | Check_types.TList param, Check_types.TList argument ->
      extract_type_bindings bindings param argument
  | Check_types.TTuple params, Check_types.TTuple arguments ->
      List.fold_left2 extract_type_bindings bindings params arguments
  | Check_types.TOption param, Check_types.TOption argument ->
      extract_type_bindings bindings param argument
  | Check_types.TResult (param_ok, param_error), Check_types.TResult (ok, error)
    ->
      extract_type_bindings
        (extract_type_bindings bindings param_ok ok)
        param_error error
  | Check_types.TNamed (_, params), Check_types.TNamed (_, arguments) ->
      if List.length params = List.length arguments then
        List.fold_left2 extract_type_bindings bindings params arguments
      else bindings
  | ( ((Check_types.TFun _ | Check_types.TFunNamed _) as param_function),
      ((Check_types.TFun _ | Check_types.TFunNamed _) as argument_function) ) ->
      let param_parts =
        match param_function with
        | Check_types.TFun (params, return_type) -> (params, return_type)
        | Check_types.TFunNamed (params, return_type) ->
            (List.map (fun (_, param_type, _) -> param_type) params, return_type)
        | _ -> ([], Check_types.TUnit)
      in
      let argument_parts =
        match argument_function with
        | Check_types.TFun (params, return_type) -> (params, return_type)
        | Check_types.TFunNamed (params, return_type) ->
            (List.map (fun (_, param_type, _) -> param_type) params, return_type)
        | _ -> ([], Check_types.TUnit)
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
  match Check_types.prune type_ with
  | Check_types.TVar _ -> true
  | Check_types.TList item -> contains_type_var item
  | Check_types.TTuple items -> List.exists contains_type_var items
  | Check_types.TOption item -> contains_type_var item
  | Check_types.TResult (ok, error) ->
      contains_type_var ok || contains_type_var error
  | Check_types.TNamed (_, args) -> List.exists contains_type_var args
  | Check_types.TFun (params, return_type) ->
      List.exists contains_type_var params || contains_type_var return_type
  | Check_types.TFunNamed (params, return_type) ->
      List.exists
        (fun (_, param_type, _) -> contains_type_var param_type)
        params
      || contains_type_var return_type
  | Check_types.TFunGeneric generic ->
      List.exists
        (fun (_, param_type, _) -> contains_type_var param_type)
        generic.generic_named_params
      || List.exists
           (fun (_, _, tys) -> List.exists contains_type_var tys)
           generic.generic_constraint_args
      || contains_type_var generic.generic_return
  | Check_types.TUnit | Check_types.TBool | Check_types.TInt
  | Check_types.TFloat | Check_types.TStr | Check_types.TBytes
  | Check_types.TError ->
      false

let monomorphization_type_args func argument_types =
  if List.length argument_types <> List.length func.Check_registry.func_params
  then None
  else
    let bindings =
      List.fold_left2
        (fun bindings param argument_type ->
          extract_type_bindings bindings param.Check_registry.param_type
            argument_type)
        [] func.Check_registry.func_params argument_types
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
    match lookup func.Check_registry.func_type_params with
    | Some types when not (List.exists contains_type_var types) -> Some types
    | _ -> None

let resolve_unconstrained_generic registry current_module name =
  let func =
    match find_in registry.Check_registry.functions name with
    | Some func -> Some func
    | None ->
        find_in registry.Check_registry.functions
          (constructor_key current_module name)
  in
  match func with
  | Some func
    when func.Check_registry.func_type_params <> []
         && func.Check_registry.func_type_constraints = []
         && func.Check_registry.func_type_constraint_args = [] ->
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
            (func.Check_registry.func_qualified_name ^ "\x00"
           ^ mono_suffix type_args))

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
      (fun (inst : Mir_mono.call_instantiation) ->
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
                  (func.Check_registry.func_qualified_name ^ "\x00" ^ suffix)
                  (func.Check_registry.func_qualified_name ^ "__mono_" ^ suffix)
            ))
      (Mir_mono.call_instantiations mir_block);
    List.iter
      (fun (inst : Mir_mono.call_instantiation) ->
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
                  func.Check_registry.func_qualified_name ^ "__mono_" ^ suffix
                in
                Hashtbl.replace emitter.mono_value_clones clone_name ();
                Hashtbl.replace emitter.mono_clones
                  (func.Check_registry.func_qualified_name ^ "\x00" ^ suffix)
                  clone_name))
      (Mir_mono.function_value_instantiations mir_block);
    List.iter
      (fun (inst : Mir_mono.call_instantiation) ->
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
                  func.Check_registry.func_qualified_name ^ "__mono_" ^ suffix
                in
                Hashtbl.replace emitter.mono_value_clones clone_name ();
                Hashtbl.replace emitter.mono_clones
                  (func.Check_registry.func_qualified_name ^ "\x00" ^ suffix)
                  clone_name))
      (List.map
         (fun (source, param_types) ->
           { Mir_mono.callee = source; argument_types = param_types })
         (Mir_mono.aliased_function_values mir_block))
  in
  List.iter
    (fun checked_module ->
      let current_module = checked_module.Checker.checked_module_name in
      List.iter
        (fun checked_function ->
          consider current_module
            (Mir_mono.lower_block
               checked_function.Checker.checked_function_body_hir))
        checked_module.Checker.checked_functions;
      List.iter
        (fun checked_value ->
          consider current_module
            (Mir_mono.lower_block
               [ Hir.Expr checked_value.Checker.checked_value_hir ]))
        checked_module.Checker.checked_values)
    checked_modules

let collect_inline_functions emitter checked_modules =
  emitter.inline_functions <-
    List.concat_map
      (fun checked_module ->
        if
          String.ends_with ~suffix:".piai"
            checked_module.Checker.checked_module_path
        then []
        else
          List.filter_map
            (fun checked_function ->
              let info = checked_function.Checker.checked_function_info in
              if
                info.Check_registry.func_type_params <> []
                || List.exists
                     (fun (param : Check_registry.param_info) ->
                       Option.is_some param.Check_registry.param_default)
                     info.Check_registry.func_params
              then None
              else
                let params =
                  List.map
                    (fun (param : Check_registry.param_info) ->
                      param.Check_registry.param_name)
                    info.Check_registry.func_params
                in
                match
                  Mir_inline_named.single_return_inline params
                    (Mir_optimize.optimize_block
                       (Mir_mono.lower_block
                          checked_function.Checker.checked_function_body_hir))
                with
                | Some candidate ->
                    Some (info.Check_registry.func_qualified_name, candidate)
                | None -> None)
            checked_module.Checker.checked_functions)
      checked_modules

let optimize_expression_named emitter current_module expression =
  Mir_inline_named.inline_named_expression ~current_module
    emitter.inline_functions
    (Mir_optimize.optimize_expression expression)

let optimize_block_named emitter current_module block =
  Mir_inline_named.inline_named_calls ~current_module emitter.inline_functions
    (Mir_optimize.optimize_block block)

let optimize_case_named emitter current_module case =
  Mir_inline_named.inline_named_case ~current_module emitter.inline_functions
    (Mir_optimize.optimize_case case)
