type checked_function = {
  checked_function_info : Check_registry.function_info;
  checked_function_body : Ast.statement list;
  (* Typed lowering of the body, built structurally by the synthetic
     typed lowering after checking, when all checker links are final. *)
  checked_function_body_hir : Hir.statement list;
}

let has_return statements =
  let rec scan statement_list =
    List.exists
      (fun statement ->
        match statement with
        | Ast.Return _ -> true
        | Ast.If if_stmt -> (
            scan if_stmt.then_body
            || List.exists (fun (_, body) -> scan body) if_stmt.elifs
            ||
            match if_stmt.else_body with
            | None -> false
            | Some body -> scan body)
        | Ast.While (_, body, _)
        | Ast.For (_, _, body, _)
        | Ast.With (_, body, _)
        | Ast.Errdefer body ->
            scan body
        | Ast.Expr (Ast.Match (_, cases)) ->
            List.exists (fun (case : Ast.case) -> scan case.body) cases
        | _ -> false)
      statement_list
  in
  scan statements

let check_function registry module_name (func : Ast.function_decl) aliases =
  Check_session.current_span := func.span;
  let qualified_name = Check_registry.qualified module_name func.name in
  let func_info =
    Hashtbl.find registry.Check_registry.functions qualified_name
  in
  let rec scan_defaults seen_default = function
    | [] -> ()
    | (param : Ast.parameter) :: rest ->
        if Option.is_some param.default then scan_defaults true rest
        else if seen_default then
          Check_error.fail ~code:"E_TYPE_PARAM"
            ~message:"non-default parameter follows default parameter"
            ?span:param.span ()
        else scan_defaults false rest
  in
  scan_defaults false func.params;
  let checked_params =
    List.map2
      (fun (ast_param : Ast.parameter) param ->
        let checked_default =
          match ast_param.default with
          | None -> None
          | Some expression ->
              let actual_type, checked_expression =
                Check.check_expression
                  (Check_context.create module_name func_info aliases registry)
                  [] expression
              in
              Check_types.unify param.Check_registry.param_type actual_type;
              Some checked_expression
        in
        { param with Check_registry.param_default = checked_default })
      func.params func_info.func_params
  in
  let func_info = { func_info with func_params = checked_params } in
  Hashtbl.replace registry.Check_registry.functions qualified_name func_info;
  let initial_vars =
    List.map
      (fun param ->
        (param.Check_registry.param_name, (param.param_type, false, None)))
      checked_params
  in
  let ctx = Check_context.create module_name func_info aliases registry in
  Check_context.linear_push_frame ctx;
  List.iter
    (fun (param : Check_registry.param_info) ->
      Check_context.linear_bind ctx param.Check_registry.param_name
        param.param_type)
    checked_params;
  let body_type, checked_body = Check.check_block ctx initial_vars func.body in
  Check_context.linear_pop_frame ctx;
  Check_traits.check_pending_serializable registry ctx;
  if func.return_type = None && not (has_return func.body) then
    Check_types.unify func_info.func_return body_type;
  let checked_func_info =
    match Hashtbl.find_opt registry.Check_registry.functions qualified_name with
    | Some info -> info
    | None -> func_info
  in
  List.iter
    (fun (scheme_var : Check_types.tyvar) ->
      (* A scheme variable unified with a still-free anonymous inference
         variable (e.g. the element type of an annotated `[]` literal) is
         not actually constrained: detach it so downstream rendering and
         instantiation still see the named parameter. Any other link
         (concrete type, structure, or another named parameter) is a real
         constraint acquired inside the body. *)
      match Check_types.prune (Check_types.TVar scheme_var) with
      | Check_types.TVar var when var == scheme_var || var.name = "_" ->
          scheme_var.link <- None
      | _ ->
          Check_error.fail ~code:"E_TYPE_MISMATCH"
            ~message:
              ("unconstrained type parameter `" ^ scheme_var.name
             ^ "` was constrained inside generic body; add explicit \
                constraints or use a concrete type")
            ())
    func_info.func_scheme_vars;
  {
    checked_function_info =
      { checked_func_info with func_params = checked_params };
    checked_function_body = checked_body;
    checked_function_body_hir =
      snd
        (Check_synthetic.typed_statements registry aliases module_name
           (Check_resolve.func_type_param_env func_info)
           initial_vars func_info.func_return checked_body);
  }
