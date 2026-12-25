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

  (* Local copies of the registration scheme helpers: referencing
     Check_registration here would cycle (Check instantiates this
     functor and Check_registration references Check). *)
  let scheme_vars type_params =
    List.map
      (fun name ->
        match fresh_named_var name with TVar var -> var | _ -> assert false)
      type_params

  let scheme_env type_params vars =
    List.map2 (fun name var -> (name, TVar var)) type_params vars

  let canonical_constraint_name registry module_name aliases constraint_name =
    if
      List.mem constraint_name Check_traits.known_type_constraints
      || Hashtbl.mem registry.Check_registry.traits constraint_name
    then constraint_name
    else
      let from_alias table =
        match Hashtbl.find_opt table constraint_name with
        | Some target when Hashtbl.mem registry.Check_registry.traits target ->
            Some target
        | _ -> None
      in
      match from_alias aliases.Check_types.names with
      | Some target -> target
      | None -> (
          match from_alias aliases.Check_types.type_names with
          | Some target -> target
          | None ->
              let relative_name =
                Check_registry.qualified module_name constraint_name
              in
              if Hashtbl.mem registry.Check_registry.traits relative_name then
                relative_name
              else constraint_name)

  let rec check_closure_defaults (ctx : Check_context.t) vars checked_params
      raw_params =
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
              let actual_type, _ = S.check_expression ctx vars expression in
              unify type_ actual_type;
              scan checked_rest raw_rest true)
    in
    scan checked_params raw_params false

  and check_recursive_closure (ctx : Check_context.t) vars name
      (closure : Ast.closure_decl) =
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
    List.iter
      (fun mutable_name ->
        if
          not
            (List.exists
               (fun (name, _, _) -> name = mutable_name)
               closure.closure_params)
        then
          fail ~code:"E_TYPE_PARAM"
            ~message:
              ("mutable closure parameter `" ^ mutable_name
             ^ "` is not a closure parameter")
            ())
      closure.closure_mutable_params;
    let lifetime_params, type_params =
      List.partition
        (fun name -> String.starts_with ~prefix:"'" name)
        closure.closure_type_params
    in
    if
      List.sort_uniq String.compare lifetime_params
      <> List.sort String.compare lifetime_params
    then fail ~code:"E_BORROW" ~message:"duplicate lifetime parameter" ();
    let signature_lifetimes =
      Check_registry.inferred_lifetime_params lifetime_params
        (List.map (fun (_, type_expr, _) -> type_expr) closure.closure_params
        @
        match closure.closure_return with
        | Some return_type -> [ return_type ]
        | None -> [])
        closure.closure_type_param_constraints
        closure.closure_type_param_constraint_args
    in
    let lifetime_params =
      lifetime_params @ signature_lifetimes
      @ List.filter
          (fun name ->
            not
              (List.mem name
                 (lifetime_params @ signature_lifetimes
                @ ctx.function_info.func_lifetime_params)))
          (Check_registry.lifetime_names_of_statements closure.closure_body)
    in
    let ( lifetime_bounds,
          closure_type_param_constraints,
          closure_type_param_constraint_args ) =
      Check_registry.extract_lifetime_bounds
        (lifetime_params @ ctx.function_info.func_lifetime_params)
        closure.closure_type_param_constraints
        closure.closure_type_param_constraint_args
    in
    let closure =
      {
        closure with
        Ast.closure_type_params = type_params;
        Ast.closure_type_param_constraints;
        Ast.closure_type_param_constraint_args;
      }
    in
    let generic_vars = scheme_vars closure.closure_type_params in
    let closure_env = scheme_env closure.closure_type_params generic_vars in
    let lifetime_env =
      scheme_env lifetime_params (scheme_vars lifetime_params)
    in
    let known_names =
      func_type_param_names ctx.function_info
      @ closure.closure_type_params @ lifetime_params
    in
    if
      List.sort_uniq String.compare closure.closure_type_params
      <> List.sort String.compare closure.closure_type_params
    then
      fail ~code:"E_TYPE_PARAM" ~message:"duplicate closure type parameter" ();
    let canonical_constraints =
      List.map
        (fun (param, constraints) ->
          if not (List.mem param closure.closure_type_params) then
            fail ~code:"E_TYPE_CONSTRAINT"
              ~message:("constraint on unknown type parameter `" ^ param ^ "`")
              ();
          ( param,
            List.map
              (fun cname ->
                let cname =
                  canonical_constraint_name ctx.registry ctx.module_name
                    ctx.aliases cname
                in
                if
                  not
                    (List.mem cname Check_traits.known_type_constraints
                    || Hashtbl.mem ctx.registry.traits cname)
                then
                  fail ~code:"E_TYPE_CONSTRAINT"
                    ~message:("unknown type constraint `" ^ cname ^ "`")
                    ();
                cname)
              constraints ))
        closure.closure_type_param_constraints
    in
    let constraint_args =
      List.map
        (fun (param, cname, arg_exprs) ->
          ( param,
            canonical_constraint_name ctx.registry ctx.module_name ctx.aliases
              cname,
            List.map
              (fun arg_expr ->
                check_type_known_with_params ctx.module_name ctx.aliases
                  ctx.registry known_names arg_expr;
                type_of_with_params ctx.module_name ctx.aliases ctx.registry
                  (closure_env @ func_type_param_env ctx.function_info)
                  arg_expr)
              arg_exprs ))
        closure.closure_type_param_constraint_args
    in
    let type_param_env =
      closure_env @ func_type_param_env ctx.function_info @ lifetime_env
    in
    let checked_params =
      List.map
        (fun (name, type_expr, _default) ->
          check_type_known_with_params ctx.module_name ctx.aliases ctx.registry
            known_names type_expr;
          ( name,
            ( type_of_with_params ctx.module_name ctx.aliases ctx.registry
                type_param_env type_expr,
              List.mem name closure.closure_mutable_params ) ))
        closure.closure_params
    in
    check_closure_defaults ctx vars checked_params closure.closure_params;
    let return_type =
      match closure.closure_return with
      | None -> fresh_var ()
      | Some type_expr ->
          check_type_known_with_params ctx.module_name ctx.aliases ctx.registry
            known_names type_expr;
          type_of_with_params ctx.module_name ctx.aliases ctx.registry
            type_param_env type_expr
    in
    let named_param_types =
      List.map2
        (fun (name, (type_, _)) (_, _, default) -> (name, type_, default))
        checked_params closure.closure_params
    in
    let recursive_type =
      if closure.closure_type_params = [] then
        TFunNamed (named_param_types, return_type)
      else
        TFunGeneric
          {
            generic_params = closure.closure_type_params;
            generic_constraints = canonical_constraints;
            generic_constraint_args = constraint_args;
            generic_named_params = named_param_types;
            generic_return = return_type;
          }
    in
    Check_context.linear_push_frame ctx;
    List.iter
      (fun (name, (type_, _)) -> Check_context.linear_bind ctx name type_)
      checked_params;
    let checked_vars =
      List.map
        (fun (name, (type_, mutable_)) -> (name, (type_, mutable_, None)))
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
        func_type_params = closure.closure_type_params;
        func_scheme_vars = generic_vars @ ctx.function_info.func_scheme_vars;
        func_type_constraints =
          canonical_constraints @ ctx.function_info.func_type_constraints;
        func_type_constraint_args =
          constraint_args @ ctx.function_info.func_type_constraint_args;
        func_return = return_type;
        func_lifetime_params =
          lifetime_params @ ctx.function_info.func_lifetime_params;
        func_lifetime_bounds =
          lifetime_bounds @ ctx.function_info.func_lifetime_bounds;
      }
    in
    let body_type, checked_body =
      S.check_block
        {
          (Check_context.with_function_info ctx closure_function) with
          in_loop = false;
        }
        recursive_vars closure.closure_body
    in
    Check_context.linear_pop_frame ctx;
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

  and check_closure (ctx : Check_context.t) vars (closure : Ast.closure_decl) =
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
    List.iter
      (fun mutable_name ->
        if
          not
            (List.exists
               (fun (name, _, _) -> name = mutable_name)
               closure.closure_params)
        then
          fail ~code:"E_TYPE_PARAM"
            ~message:
              ("mutable closure parameter `" ^ mutable_name
             ^ "` is not a closure parameter")
            ())
      closure.closure_mutable_params;
    let lifetime_params, type_params =
      List.partition
        (fun name -> String.starts_with ~prefix:"'" name)
        closure.closure_type_params
    in
    if
      List.sort_uniq String.compare lifetime_params
      <> List.sort String.compare lifetime_params
    then fail ~code:"E_BORROW" ~message:"duplicate lifetime parameter" ();
    let signature_lifetimes =
      Check_registry.inferred_lifetime_params lifetime_params
        (List.map (fun (_, type_expr, _) -> type_expr) closure.closure_params
        @
        match closure.closure_return with
        | Some return_type -> [ return_type ]
        | None -> [])
        closure.closure_type_param_constraints
        closure.closure_type_param_constraint_args
    in
    let lifetime_params =
      lifetime_params @ signature_lifetimes
      @ List.filter
          (fun name ->
            not
              (List.mem name
                 (lifetime_params @ signature_lifetimes
                @ ctx.function_info.func_lifetime_params)))
          (Check_registry.lifetime_names_of_statements closure.closure_body)
    in
    let ( lifetime_bounds,
          closure_type_param_constraints,
          closure_type_param_constraint_args ) =
      Check_registry.extract_lifetime_bounds
        (lifetime_params @ ctx.function_info.func_lifetime_params)
        closure.closure_type_param_constraints
        closure.closure_type_param_constraint_args
    in
    let closure =
      {
        closure with
        Ast.closure_type_params = type_params;
        Ast.closure_type_param_constraints;
        Ast.closure_type_param_constraint_args;
      }
    in
    let generic_vars = scheme_vars closure.closure_type_params in
    let closure_env = scheme_env closure.closure_type_params generic_vars in
    let lifetime_env =
      scheme_env lifetime_params (scheme_vars lifetime_params)
    in
    let known_names =
      func_type_param_names ctx.function_info
      @ closure.closure_type_params @ lifetime_params
    in
    if
      List.sort_uniq String.compare closure.closure_type_params
      <> List.sort String.compare closure.closure_type_params
    then
      fail ~code:"E_TYPE_PARAM" ~message:"duplicate closure type parameter" ();
    let canonical_constraints =
      List.map
        (fun (param, constraints) ->
          if not (List.mem param closure.closure_type_params) then
            fail ~code:"E_TYPE_CONSTRAINT"
              ~message:("constraint on unknown type parameter `" ^ param ^ "`")
              ();
          ( param,
            List.map
              (fun cname ->
                let cname =
                  canonical_constraint_name ctx.registry ctx.module_name
                    ctx.aliases cname
                in
                if
                  not
                    (List.mem cname Check_traits.known_type_constraints
                    || Hashtbl.mem ctx.registry.traits cname)
                then
                  fail ~code:"E_TYPE_CONSTRAINT"
                    ~message:("unknown type constraint `" ^ cname ^ "`")
                    ();
                cname)
              constraints ))
        closure.closure_type_param_constraints
    in
    let constraint_args =
      List.map
        (fun (param, cname, arg_exprs) ->
          ( param,
            canonical_constraint_name ctx.registry ctx.module_name ctx.aliases
              cname,
            List.map
              (fun arg_expr ->
                check_type_known_with_params ctx.module_name ctx.aliases
                  ctx.registry known_names arg_expr;
                type_of_with_params ctx.module_name ctx.aliases ctx.registry
                  (closure_env @ func_type_param_env ctx.function_info)
                  arg_expr)
              arg_exprs ))
        closure.closure_type_param_constraint_args
    in
    let type_param_env =
      closure_env @ func_type_param_env ctx.function_info @ lifetime_env
    in
    let checked_params =
      List.map
        (fun (name, type_expr, _default) ->
          check_type_known_with_params ctx.module_name ctx.aliases ctx.registry
            known_names type_expr;
          ( name,
            ( type_of_with_params ctx.module_name ctx.aliases ctx.registry
                type_param_env type_expr,
              List.mem name closure.closure_mutable_params ) ))
        closure.closure_params
    in
    check_closure_defaults ctx vars checked_params closure.closure_params;
    let return_type =
      match closure.closure_return with
      | None -> fresh_var ()
      | Some type_expr ->
          check_type_known_with_params ctx.module_name ctx.aliases ctx.registry
            known_names type_expr;
          type_of_with_params ctx.module_name ctx.aliases ctx.registry
            type_param_env type_expr
    in
    let closure_function =
      {
        ctx.function_info with
        func_qualified_name = "<closure>";
        func_short_name = "<closure>";
        func_params = [];
        func_type_params = closure.closure_type_params;
        func_scheme_vars = generic_vars @ ctx.function_info.func_scheme_vars;
        func_type_constraints =
          canonical_constraints @ ctx.function_info.func_type_constraints;
        func_type_constraint_args =
          constraint_args @ ctx.function_info.func_type_constraint_args;
        func_return = return_type;
        func_lifetime_params =
          lifetime_params @ ctx.function_info.func_lifetime_params;
        func_lifetime_bounds =
          lifetime_bounds @ ctx.function_info.func_lifetime_bounds;
      }
    in
    Check_context.linear_push_frame ctx;
    List.iter
      (fun (name, (type_, _)) -> Check_context.linear_bind ctx name type_)
      checked_params;
    let checked_vars =
      List.map
        (fun (name, (type_, mutable_)) -> (name, (type_, mutable_, None)))
        checked_params
    in
    let inner_vars = checked_vars @ vars in
    let body_type, checked_body =
      S.check_block
        {
          (Check_context.with_function_info ctx closure_function) with
          in_loop = false;
        }
        inner_vars closure.closure_body
    in
    Check_context.linear_pop_frame ctx;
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
    ( (if closure.closure_type_params = [] then
         TFunNamed (named_param_types, checked_return)
       else
         TFunGeneric
           {
             generic_params = closure.closure_type_params;
             generic_constraints = canonical_constraints;
             generic_constraint_args = constraint_args;
             generic_named_params = named_param_types;
             generic_return = checked_return;
           }),
      Ast.Closure checked_closure )
end
