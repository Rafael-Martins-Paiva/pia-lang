(* Closure checking (regular, recursive and parameter defaults) as a
   service functor over the inference context, following
   Check_patterns.Make / Check_operators.Make / Check_calls.Make: the
   recursive expression checker and block checker are injected through
   the S module type and installed via reference cells in the host
   module, breaking the old mutually recursive cluster inside
   check.ml without duplicating context plumbing. *)

module type S = sig
  val check_expression :
    Check_context.t ->
    Check_context.vars ->
    Ast.expression ->
    Check_types.ty * Ast.expression

  val check_block :
    Check_context.t ->
    Check_context.vars ->
    Ast.statement list ->
    Check_types.ty * Ast.statement list
end

module Make (S : S) = struct
  open Check_registry
  open Check_resolve
  open Check_types

let rec check_closure_defaults (ctx : Check_context.t) vars
    checked_params raw_params =
  let rec scan checked raw seen_default =
    match (checked, raw) with
    | [], [] -> ()
    | [], _ | _, [] -> ()
    | (_, (type_, _)) :: checked_rest, (_, _, default) :: raw_rest -> (
        match default with
        | None ->
            if seen_default then
              fail ~code:"E_TYPE_PARAM"
                ~message:"non-default parameter follows default parameter" ();
            scan checked_rest raw_rest false
        | Some expression ->
            let actual_type, _ =
              S.check_expression ctx
                vars expression
            in
            unify type_ actual_type;
            scan checked_rest raw_rest true)
  in
  scan checked_params raw_params false

and check_recursive_closure (ctx : Check_context.t)
    vars name (closure : Ast.closure_decl) =
  let rec reject_duplicates seen remaining =
    match remaining with
    | [] -> ()
    | (param_name, _, _) :: rest ->
        if List.mem param_name seen then
          fail ~code:"E_TYPE_PARAM"
            ~message:("duplicate closure parameter `" ^ param_name ^ "`")
            ();
        reject_duplicates (param_name :: seen) rest
  in
  reject_duplicates [] closure.closure_params;
  let type_param_env = func_type_param_env ctx.function_info in
  let checked_params =
    List.map
      (fun (name, type_expr, _default) ->
        check_type_known_with_params ctx.module_name ctx.aliases ctx.registry
          (func_type_param_names ctx.function_info)
          type_expr;
        ( name,
          ( type_of_with_params ctx.module_name ctx.aliases ctx.registry type_param_env
              type_expr,
            false ) ))
      closure.closure_params
  in
  check_closure_defaults ctx vars
    checked_params closure.closure_params;
  let return_type =
    match closure.closure_return with
    | None -> fresh_var ()
    | Some type_expr ->
        check_type_known_with_params ctx.module_name ctx.aliases ctx.registry
          (func_type_param_names ctx.function_info)
          type_expr;
        type_of_with_params ctx.module_name ctx.aliases ctx.registry type_param_env
          type_expr
  in
  let named_param_types =
    List.map2
      (fun (name, (type_, _)) (_, _, default) -> (name, type_, default))
      checked_params closure.closure_params
  in
  let recursive_type = TFunNamed (named_param_types, return_type) in
  let checked_vars =
    List.map
      (fun (name, (type_, _)) -> (name, (type_, false, None)))
      checked_params
  in
  let recursive_vars =
    checked_vars @ [ (name, (recursive_type, false, None)) ] @ vars
  in
  let closure_function =
    {
      ctx.function_info with
      func_qualified_name = "<closure>";
      func_short_name = "<closure>";
      func_params = [];
      func_return = return_type;
    }
  in
  let body_type, checked_body =
    S.check_block (Check_context.with_function_info ctx closure_function) recursive_vars
      closure.closure_body
  in
  let body_produces_value =
    match List.rev closure.closure_body with
    | Ast.Expr _ :: _ -> true
    | _ -> false
  in
  if body_produces_value then unify return_type body_type;
  let checked_captures = name :: List.map fst vars in
  let checked_closure =
    {
      closure with
      closure_body = checked_body;
      closure_captures = checked_captures;
      closure_return = closure.closure_return;
    }
  in
  (prune recursive_type, Ast.Closure checked_closure)

and check_closure (ctx : Check_context.t) vars (closure : Ast.closure_decl)
    =
  let rec reject_duplicates seen params =
    match params with
    | [] -> ()
    | (name, _, _) :: rest ->
        if List.mem name seen then
          fail ~code:"E_TYPE_PARAM"
            ~message:("duplicate closure parameter `" ^ name ^ "`")
            ();
        reject_duplicates (name :: seen) rest
  in
  reject_duplicates [] closure.closure_params;
  let type_param_env = func_type_param_env ctx.function_info in
  let checked_params =
    List.map
      (fun (name, type_expr, _default) ->
        check_type_known_with_params ctx.module_name ctx.aliases ctx.registry
          (func_type_param_names ctx.function_info)
          type_expr;
        ( name,
          ( type_of_with_params ctx.module_name ctx.aliases ctx.registry type_param_env
              type_expr,
            false ) ))
      closure.closure_params
  in
  check_closure_defaults ctx vars
    checked_params closure.closure_params;
  let return_type =
    match closure.closure_return with
    | None -> fresh_var ()
    | Some type_expr ->
        check_type_known_with_params ctx.module_name ctx.aliases ctx.registry
          (func_type_param_names ctx.function_info)
          type_expr;
        type_of_with_params ctx.module_name ctx.aliases ctx.registry type_param_env
          type_expr
  in
  let closure_function =
    {
      ctx.function_info with
      func_qualified_name = "<closure>";
      func_short_name = "<closure>";
      func_params = [];
      func_return = return_type;
    }
  in
  let checked_vars =
    List.map
      (fun (name, (type_, _)) -> (name, (type_, false, None)))
      checked_params
  in
  let inner_vars = checked_vars @ vars in
  let body_type, checked_body =
    S.check_block (Check_context.with_function_info ctx closure_function) inner_vars
      closure.closure_body
  in
  let body_produces_value =
    match List.rev closure.closure_body with
    | Ast.Expr _ :: _ -> true
    | _ -> false
  in
  if body_produces_value then unify return_type body_type;
  let checked_return = prune return_type in
  let named_param_types =
    List.map2
      (fun (name, (type_, _)) (_, _, default) -> (name, type_, default))
      checked_params closure.closure_params
  in
  let checked_captures = List.map fst vars in
  let checked_closure =
    {
      closure with
      closure_body = checked_body;
      closure_captures = checked_captures;
      closure_return = closure.closure_return;
    }
  in
  (TFunNamed (named_param_types, checked_return), Ast.Closure checked_closure)

end
