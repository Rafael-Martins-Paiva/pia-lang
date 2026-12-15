open Check_registry
open Check_resolve

let synthetic_builtin_type name expected =
  let default =
    match name with
    | "__print" | "__secure_log" -> Some (TFun ([ TStr ], TUnit))
    | "__read_file" -> Some (TFun ([ TStr ], TResult (TStr, TStr)))
    | "__write_file" -> Some (TFun ([ TStr; TStr ], TResult (TUnit, TStr)))
    | "__get_env" -> Some (TFun ([ TStr ], TOption TStr))
    | "__now" -> Some (TFun ([], TInt))
    | "__random_int" -> Some (TFun ([ TInt; TInt ], TInt))
    | "__read_line" -> Some (TFun ([], TOption TStr))
    | "len" -> Some (TFun ([ fresh_var () ], TInt))
    | "to_str" -> Some (TFun ([ fresh_var () ], TStr))
    | "to_int" -> Some (TFun ([ TStr ], TInt))
    | "to_float" -> Some (TFun ([ TStr ], TFloat))
    | "panic" -> Some (TFun ([ TStr ], fresh_var ()))
    | "assert" -> Some (TFun ([ TBool; TStr ], TUnit))
    | "clone" ->
        let value = fresh_var () in
        Some (TFun ([ value ], value))
    | "declassify" ->
        let value = fresh_var () in
        Some (TFun ([ TStr; value ], value))
    | _ -> None
  in
  match default with
  | None -> None
  | Some default -> (
      match prune expected with
      | TFun _ | TFunNamed _ -> Some expected
      | _ -> Some default)

let synthetic_constructor_type registry aliases current_module name expected =
  match find_constructor current_module aliases registry name with
  | None -> None
  | Some ctor ->
      let payload =
        match ctor.ctor_kind with
        | ExceptionConstructor -> (
            match
              find_in registry.exception_payloads ctor.ctor_qualified_name
            with
            | Some payload -> payload
            | None -> [])
        | RecordConstructor -> (
            match find_in registry.types ctor.ctor_type with
            | Some { kind = RecordType fields; _ } ->
                List.map (fun field -> field.field_type) fields
            | _ -> [])
        | EnumConstructor -> (
            match find_in registry.types ctor.ctor_type with
            | Some { kind = EnumType cases; _ } -> (
                match
                  List.find_opt
                    (fun case -> case.enum_case_name = ctor.ctor_short_name)
                    cases
                with
                | Some case -> case.enum_payload
                | None -> [])
            | _ -> [])
      in
      let type_params =
        match find_in registry.types ctor.ctor_type with
        | Some info -> info.type_params
        | None -> []
      in
      let fresh_args = fresh_type_args type_params in
      let replacements = replacements type_params fresh_args in
      let payload = List.map (substitute_type replacements) payload in
      let result =
        match prune expected with
        | TFun (_, return_type) -> return_type
        | TFunNamed (_, return_type) -> return_type
        | _ -> TNamed (ctor.ctor_type, fresh_args)
      in
      Some (TFun (payload, result))

let synthetic_variable_type registry aliases current_module name expected =
  match synthetic_builtin_type name expected with
  | Some _ as builtin -> builtin
  | None -> (
      match find_function current_module aliases registry name with
      | Some info when info.func_type_params <> [] -> None
      | Some info ->
          Some
            (TFunNamed
               ( List.map
                   (fun param ->
                     (param.param_name, param.param_type, param.param_default))
                   info.func_params,
                 info.func_return ))
      | None -> (
          match find_value current_module aliases registry name with
          | Some info -> Some info.value_type
          | None -> None))

(* Instantiate a registered function's scheme: every scheme variable gets a
   fresh counterpart, mirroring the checker's per-call instantiation, so
   argument types can be unified against parameter types structurally. *)
let clone_scheme_type replacements type_ =
  let rec clone type_ =
    match type_ with
    | TUnit | TBool | TInt | TFloat | TStr | TBytes | TError -> type_
    | TVar var -> (
        match List.assoc_opt var.id replacements with
        | Some replacement -> replacement
        | None -> type_)
    | TList item -> TList (clone item)
    | TTuple items -> TTuple (List.map clone items)
    | TOption item -> TOption (clone item)
    | TResult (ok, error) -> TResult (clone ok, clone error)
    | TNamed (name, args) -> TNamed (name, List.map clone args)
    | TFun (params, return) -> TFun (List.map clone params, clone return)
    | TFunNamed (params, return) ->
        TFunNamed
          ( List.map
              (fun (name, type_, default) -> (name, clone type_, default))
              params,
            clone return )
  in
  clone type_

let instantiated_function_type registry aliases current_module name =
  match find_function current_module aliases registry name with
  | None -> None
  | Some info ->
      let replacements =
        List.map
          (fun (var : tyvar) -> (var.id, fresh_var ()))
          info.func_scheme_vars
      in
      Some
        (TFun
           ( List.map
               (fun param -> clone_scheme_type replacements param.param_type)
               info.func_params,
             clone_scheme_type replacements info.func_return ))

(* Resolve a derived type against the expected type without failing: fresh
   components of the derived type take the expected component, concrete
   derived components win. The checker has already validated the program;
   this only reconstructs types for Hir nodes. *)
let rec resolve_expected expected derived =
  match (prune derived, prune expected) with
  | TVar _, TVar _ -> derived
  | TVar _, _ -> expected
  | _, TVar _ -> derived
  | TList derived, TList expected -> TList (resolve_expected expected derived)
  | TOption derived, TOption expected ->
      TOption (resolve_expected expected derived)
  | TResult (d_ok, d_err), TResult (e_ok, e_err) ->
      TResult
        (resolve_expected e_ok d_ok, resolve_expected e_err d_err)
  | TTuple derived, TTuple expected
    when List.length derived = List.length expected ->
      TTuple (List.map2 resolve_expected expected derived)
  | TNamed (d_name, d_args), TNamed (e_name, e_args)
    when d_name = e_name && List.length d_args = List.length e_args ->
      TNamed (d_name, List.map2 resolve_expected e_args d_args)
  | _ -> derived

(* Unify an instantiated parameter type with a filled argument type,
   linking only fresh (`_`) instantiation variables. Named variables are
   scheme variables of an enclosing generic definition (or projections):
   linking one to a concrete type here would falsely constrain the scheme
   (e.g. unifying `str` with the `T` of `def print[T](value: T)`), which
   the checker rejects after the body is checked. *)
let rec safe_unify left right =
  match (prune left, prune right) with
  | TVar left_var, TVar right_var ->
      if left_var == right_var then ()
      else if left_var.name = "_" then link_var left_var right
      else link_var right_var left
  | TVar left_var, _ -> link_var left_var right
  | _, TVar right_var -> link_var right_var left
  | TList left, TList right -> safe_unify left right
  | TOption left, TOption right -> safe_unify left right
  | TResult (l_ok, l_err), TResult (r_ok, r_err) ->
      safe_unify l_ok r_ok;
      safe_unify l_err r_err
  | TTuple lefts, TTuple rights when List.length lefts = List.length rights ->
      List.iter2 safe_unify lefts rights
  | TNamed (l_name, l_args), TNamed (r_name, r_args)
    when l_name = r_name && List.length l_args = List.length r_args ->
      List.iter2 safe_unify l_args r_args
  | TFun (l_params, l_return), TFun (r_params, r_return) ->
      List.iter2 safe_unify l_params r_params;
      safe_unify l_return r_return
  | TFunNamed (l_params, l_return), TFunNamed (r_params, r_return) ->
      List.iter2
        (fun (_, l_type, _) (_, r_type, _) -> safe_unify l_type r_type)
        l_params r_params;
      safe_unify l_return r_return
  | _ -> ()

and link_var (var : tyvar) other =
  if var.name = "_" && not (occurs var other) then var.link <- Some other

(* Resolving a declared type inside the fill pass must be total: the
   checker already validated these annotations in its own environment;
   a resolution failure here (e.g. synthesized closures) degrades to a
   fresh variable instead of aborting compilation. *)
let resolve_declared_type current_module aliases registry type_env type_expr =
  try type_of_with_params current_module aliases registry type_env type_expr
  with
  | Check_error.Check_error _ | Check_error.Errors _ -> fresh_var ()

(* The instantiated type of a direct callee, derived structurally: locals
   from the threaded variable environment, registered functions via scheme
   instantiation, builtins and plain values via the registry, constructors
   via synthetic_constructor_type. *)
(* A closure literal's signature from its declarations: parameter types
   resolved in the enclosing type-parameter environment, return type from
   the annotation when present. Used for closure callees (the checker
   rewrites indirect calls through forwarding closures). *)
let closure_signature_type current_module aliases registry type_env
    (closure : Ast.closure_decl) : ty =
  let params =
    List.map
      (fun (name, type_expr, default) ->
        ( name,
          resolve_declared_type current_module aliases registry type_env
            type_expr,
          default ))
      closure.closure_params
  in
  let return_type =
    match closure.closure_return with
    | Some type_expr ->
        resolve_declared_type current_module aliases registry type_env type_expr
    | None -> fresh_var ()
  in
  TFunNamed (params, return_type)

let instantiated_callee_type vars registry aliases current_module type_env
    expected callee =
  match callee with
  | Ast.Variable name -> (
      match List.assoc_opt name vars with
      | Some (type_, _, _) -> Some type_
      | None -> (
          match instantiated_function_type registry aliases current_module name with
          | Some _ as found -> found
          | None ->
              synthetic_variable_type registry aliases current_module name
                expected))
  | Ast.Constructor name | Ast.ConstructorValue name ->
      synthetic_constructor_type registry aliases current_module name expected
  | Ast.Closure closure ->
      Some (closure_signature_type current_module aliases registry type_env closure)
  | _ -> None

(* Some constructs carry their type deterministically, independent of
   operands and context: literals (via literal_type), f-strings (always
   str), comparisons/logic/membership (always bool). The synthetic-fill
   pass does not consult the identity table for them (the recorded type
   from the checker is exactly this value). *)
let local_literal_type = function
  | Ast.Literal literal -> Some (fst (Check_types.literal_type literal))
  | Ast.FString _ -> Some TStr
  | Ast.Binary (operator, _, _) -> (
      match operator with
      | Ast.And | Ast.Or | Ast.Equal | Ast.NotEqual | Ast.Less
      | Ast.LessEqual | Ast.Greater | Ast.GreaterEqual | Ast.In ->
          Some TBool
      | Ast.Add | Ast.Subtract | Ast.Multiply | Ast.Divide | Ast.Modulo ->
          None)
  | Ast.Unary (Ast.Not, _) -> Some TBool
  | _ -> None

(* Variable types without consulting the identity table: locals come from
   the checker environment threaded through the fill pass (checked first,
   mirroring check_variable, so shadowing is safe), everything else from
   the registry. Function results are converted back to the plain TFun
   shape the checker records. *)
(* Field type derived from the filled record type: record type parameters
   are substituted with the concrete arguments carried by `TNamed`. *)
let record_field_type registry record_type field_name =
  match prune record_type with
  | TNamed (type_name, type_args) -> (
      match find_in registry.types type_name with
      | Some { kind = RecordType fields; type_params; _ } -> (
          match
            List.find_opt
              (fun (field : field_info) -> field.field_name = field_name)
              fields
          with
          | Some field ->
              Some
                (substitute_type
                   (replacements type_params type_args)
                   field.field_type)
          | None -> None)
      | _ -> None)
  | _ -> None

let variable_type_of_name vars registry aliases current_module name expected =
  match List.assoc_opt name vars with
  | Some (type_, _, _) -> Some type_
  | None -> (
      match
        synthetic_variable_type registry aliases current_module name expected
      with
      | Some (TFunNamed (params, return_type)) ->
          Some
            (TFun (List.map (fun (_, param_type, _) -> param_type) params,
                   return_type))
      | Some _ as derived -> derived
      | None -> None)

let rec fill_synthetic_types registry aliases current_module type_env vars
    (expected : ty) (expression : Ast.expression) : ty =
  let variable_type () =
    match expression with
    | Ast.Variable name ->
        variable_type_of_name vars registry aliases current_module name expected
    | _ -> None
  in
  let constructor_type () =
    match expression with
    | Ast.Constructor name | Ast.ConstructorValue name -> (
        match
          synthetic_constructor_type registry aliases current_module name
            expected
        with
        | Some _ as derived -> derived
        | None -> Some expected)
    | _ -> None
  in
  let type_ =
    match local_literal_type expression with
    | Some literal_type ->
        Check_types.record_expression_type expression literal_type;
        literal_type
    | None -> (
    match variable_type () with
    | Some derived_type ->
        Check_types.record_expression_type expression derived_type;
        derived_type
    | None -> (
    match constructor_type () with
    | Some derived_type ->
        Check_types.record_expression_type expression derived_type;
        derived_type
    | None -> (
    match expression with
    | Ast.List _ | Ast.Tuple _ | Ast.Binary _ | Ast.Unary _
    | Ast.Conditional _ | Ast.Index _ | Ast.Field _ | Ast.Call _
    | Ast.CallIndirect _ | Ast.Closure _ | Ast.Match _ | Ast.Raise _
    | Ast.Try _ | Ast.TryFinally _ ->
        (* Derived from already-filled children (callee instantiation for
           calls, annotations and body for closures, case body types for
           match/try) in the arms below; no node consults the identity
           table any more. The fresh placeholder is never recorded: each
           arm records its derived type before returning it. *)
        fresh_var ()
    | _ -> expected)))
  in
  let fill_child child_expected child =
    fill_synthetic_types registry aliases current_module type_env vars
      child_expected child
  in
  let combine_types primary secondary =
    match prune primary with
    | TVar _ -> (
        match prune secondary with
        | TVar _ -> expected
        | _ -> secondary)
    | _ -> primary
  in
  match expression with
  | Ast.Literal _ | Ast.Variable _ | Ast.Constructor _ | Ast.ConstructorValue _
    ->
      type_
  | Ast.List items ->
      let element_expected =
        match prune expected with TList element -> element | _ -> fresh_var ()
      in
      let child_types = List.map (fill_child element_expected) items in
      let list_type =
        match prune expected with
        | TList element -> TList element
        | _ ->
            TList
              (match child_types with [] -> fresh_var () | first :: _ -> first)
      in
      Check_types.record_expression_type expression list_type;
      list_type
  | Ast.Tuple items ->
      let expected_items =
        match prune expected with TTuple elements -> elements | _ -> []
      in
      let child_types =
        List.mapi
          (fun index item ->
            let item_expected =
              Option.value ~default:(fresh_var ())
                (List.nth_opt expected_items index)
            in
            fill_child item_expected item)
          items
      in
      let tuple_type =
        match prune expected with
        | TTuple _ -> expected
        | _ -> TTuple child_types
      in
      Check_types.record_expression_type expression tuple_type;
      tuple_type
  | Ast.Call (callee, arguments) | Ast.CallIndirect (callee, arguments) ->
      (* The callee type is instantiated structurally (locals, registered
         functions with fresh scheme variables, builtins, constructors).
         Arguments are filled first; their types are then safely unified
         with the instantiated parameter types (checked arguments arrive
         in parameter order), so a generic instantiation's return type is
         recovered without the identity table. Fresh components left in
         the return type are resolved against the expected type. *)
      let callee_type_opt =
        instantiated_callee_type vars registry aliases current_module type_env
          (fresh_var ()) callee
      in
      let param_types, instantiated_return =
        match Option.map prune callee_type_opt with
        | Some (TFun (params, return_type)) -> (params, Some return_type)
        | Some (TFunNamed (params, return_type)) ->
            ( List.map (fun (_, param_type, _) -> param_type) params,
              Some return_type )
        | _ -> ([], None)
      in
      let argument_types =
        List.mapi
          (fun index (argument : Ast.argument) ->
            let argument_expected =
              Option.value ~default:(fresh_var ())
                (List.nth_opt param_types index)
            in
            fill_child argument_expected argument.value)
          arguments
      in
      let rec unify_pairs = function
        | param :: params, argument :: arguments ->
            safe_unify param argument;
            unify_pairs (params, arguments)
        | _ -> ()
      in
      (match instantiated_return with
      | Some _ -> unify_pairs (param_types, argument_types)
      | None -> ());
      (* Fill the callee before finalizing the result: closure callees
         (checker forwarding closures have no return annotation) only
         reveal their return type after their body is filled, and the
         filled callee type is returned by fill_child. *)
      let callee_expected =
        match callee_type_opt with
        | Some callee_type -> callee_type
        | None -> TFun (argument_types, expected)
      in
      let callee_filled_type = fill_child callee_expected callee in
      let result_type =
        match instantiated_return with
        | Some return_type -> (
            match (prune callee_filled_type, prune return_type) with
            | (TFun (_, filled_return) | TFunNamed (_, filled_return)), TVar _
              ->
                resolve_expected expected (prune filled_return)
            | _ -> resolve_expected expected (prune return_type))
        | None -> (
            match prune callee_filled_type with
            | TFun (_, return_type) | TFunNamed (_, return_type) ->
                resolve_expected expected (prune return_type)
            | _ -> expected)
      in
      Check_types.record_expression_type expression result_type;
      result_type
  | Ast.Closure closure ->
      (* Closure types derive from the declared parameter annotations
         (resolved in the enclosing function's type-parameter environment,
         threaded as type_env) and, when no return annotation is present,
         from the filled body value type. *)
      let resolve type_expr =
        resolve_declared_type current_module aliases registry type_env type_expr
      in
      let param_types =
        List.map (fun (_, type_expr, _) -> resolve type_expr) closure.closure_params
      in
      let return_expected =
        match closure.closure_return with
        | Some type_expr -> resolve type_expr
        | None -> fresh_var ()
      in
      List.iteri
        (fun index (_, _, default) ->
          match default with
          | None -> ()
          | Some default ->
              let default_expected =
                Option.value ~default:(fresh_var ())
                  (List.nth_opt param_types index)
              in
              let _ =
                fill_synthetic_types registry aliases current_module type_env
                  vars default_expected default
              in
              ())
        closure.closure_params;
      let body_vars =
        List.map2
          (fun (name, _, _) param_type -> (name, (param_type, false, None)))
          closure.closure_params param_types
        @ vars
      in
      let body_value =
        fill_synthetic_statements registry aliases current_module type_env
          body_vars return_expected closure.closure_body
      in
      let body_produces_value =
        match List.rev closure.closure_body with
        | Ast.Expr _ :: _ -> true
        | _ -> false
      in
      let derived_return =
        if body_produces_value then
          resolve_expected return_expected body_value
        else return_expected
      in
      safe_unify return_expected derived_return;
      let result_type =
        TFunNamed
          ( List.map2
              (fun (name, _, default) param_type ->
                (name, param_type, default))
              closure.closure_params param_types,
            prune derived_return )
      in
      Check_types.record_expression_type expression result_type;
      result_type
  | Ast.Field (record, field_name) ->
      let record_type = fill_child (fresh_var ()) record in
      let result_type =
        match record_field_type registry record_type field_name with
        | Some field_type -> field_type
        | None -> expected
      in
      Check_types.record_expression_type expression result_type;
      result_type
  | Ast.Binary (operator, left, right) ->
      let operand_expected =
        match operator with Ast.And | Ast.Or -> TBool | _ -> fresh_var ()
      in
      let left_type = fill_child operand_expected left in
      let right_type = fill_child operand_expected right in
      let result_type =
        match operator with
        | Ast.And | Ast.Or | Ast.Equal | Ast.NotEqual | Ast.Less
        | Ast.LessEqual | Ast.Greater | Ast.GreaterEqual | Ast.In ->
            TBool
        | Ast.Modulo -> TInt
        | Ast.Add | Ast.Subtract | Ast.Multiply | Ast.Divide ->
            combine_types left_type right_type
      in
      Check_types.record_expression_type expression result_type;
      result_type
  | Ast.Unary (operator, operand) ->
      let operand_expected =
        match operator with Ast.Not -> TBool | _ -> fresh_var ()
      in
      let operand_type = fill_child operand_expected operand in
      let result_type =
        match operator with
        | Ast.Not -> TBool
        | Ast.Negate -> combine_types operand_type expected
      in
      Check_types.record_expression_type expression result_type;
      result_type
  | Ast.Conditional (condition, then_value, else_value) ->
      let _ = fill_child TBool condition in
      let then_type = fill_child expected then_value in
      let else_type = fill_child expected else_value in
      let result_type = combine_types then_type else_type in
      Check_types.record_expression_type expression result_type;
      result_type
  | Ast.Match (scrutinee, cases) ->
      let scrutinee_type = fill_child (fresh_var ()) scrutinee in
      let result_var = fresh_var () in
      let case_types =
        List.map
          (fill_synthetic_case registry aliases current_module type_env vars
             scrutinee_type result_var)
          cases
      in
      let result_type =
        List.fold_left
          (fun acc case_type -> resolve_expected acc case_type)
          expected case_types
      in
      safe_unify result_var result_type;
      Check_types.record_expression_type expression result_type;
      result_type
  | Ast.Raise value ->
      let _ = fill_child (fresh_var ()) value in
      Check_types.record_expression_type expression expected;
      expected
  | Ast.Try (body, cases) ->
      let result_var = fresh_var () in
      let body_value =
        fill_synthetic_statements registry aliases current_module type_env
          vars result_var body
      in
      let body_produces_value =
        match List.rev body with Ast.Expr _ :: _ -> true | _ -> false
      in
      let case_types =
        List.map
          (fill_synthetic_case registry aliases current_module type_env vars
             (TNamed ("exn", [])) result_var)
          cases
      in
      let seeds =
        if body_produces_value then body_value :: case_types else case_types
      in
      let result_type =
        List.fold_left
          (fun acc case_type -> resolve_expected acc case_type)
          expected seeds
      in
      safe_unify result_var result_type;
      Check_types.record_expression_type expression result_type;
      result_type
  | Ast.TryFinally (body, cases, finalizer) ->
      let result_var = fresh_var () in
      let body_value =
        fill_synthetic_statements registry aliases current_module type_env
          vars result_var body
      in
      let body_produces_value =
        match List.rev body with Ast.Expr _ :: _ -> true | _ -> false
      in
      let case_types =
        List.map
          (fill_synthetic_case registry aliases current_module type_env vars
             (TNamed ("exn", [])) result_var)
          cases
      in
      let seeds =
        if body_produces_value then body_value :: case_types else case_types
      in
      let result_type =
        List.fold_left
          (fun acc case_type -> resolve_expected acc case_type)
          expected seeds
      in
      safe_unify result_var result_type;
      ignore
        (fill_synthetic_statements registry aliases current_module type_env
           vars (fresh_var ()) finalizer);
      Check_types.record_expression_type expression result_type;
      result_type
  | Ast.FString parts ->
      List.iter
        (fun part ->
          match part with
          | Ast.FLiteral _ -> ()
          | Ast.FExpression expression ->
              let _ = fill_child (fresh_var ()) expression in
              ())
        parts;
      type_
  | Ast.Index (collection, index) ->
      let collection_type = fill_child (fresh_var ()) collection in
      let _ = fill_child TInt index in
      let result_type =
        match prune collection_type with
        | TList element -> element
        | TStr -> TStr
        | TBytes -> TInt
        | _ -> expected
      in
      Check_types.record_expression_type expression result_type;
      result_type

and fill_synthetic_case registry aliases current_module type_env vars
    scrutinee_type return_type (case : Ast.case) : ty =
  let pattern_vars =
    try
      fst
        (Patterns.check_pattern current_module aliases registry scrutinee_type
           case.pattern)
    with
    | Check_error.Check_error _ | Check_error.Errors _ -> []
  in
  let case_vars = pattern_vars @ vars in
  (match case.guard with
  | None -> ()
  | Some guard ->
      ignore
        (fill_synthetic_types registry aliases current_module type_env
           case_vars TBool guard));
  fill_synthetic_statements registry aliases current_module type_env case_vars
    return_type case.body

(* Statement fills return the statement's value type (only `Expr`
   statements produce one; blocks take the last statement's value, or
   unit) together with the variable environment for the rest of the
   block, mirroring check_block's threading of locals, loop variables
   and pattern variables. *)
and fill_synthetic_statement registry aliases current_module type_env vars
    return_type (statement : Ast.statement) : ty * _ =
  let fill_value_with vars expected value =
    fill_synthetic_types registry aliases current_module type_env vars expected
      value
  in
  match statement with
  | Ast.Expr expression ->
      (fill_value_with vars (fresh_var ()) expression, vars)
  | Ast.Let let_decl ->
      let annotation =
        Option.map
          (resolve_declared_type current_module aliases registry type_env)
          let_decl.let_type
      in
      let recursive_vars =
        if let_decl.let_recursive then
          ( let_decl.let_name,
            ( Option.value ~default:(fresh_var ()) annotation, false, None ) )
          :: vars
        else vars
      in
      let value_type =
        fill_value_with recursive_vars
          (Option.value ~default:(fresh_var ()) annotation)
          let_decl.let_value
      in
      let bound_type =
        match annotation with
        | Some declared -> resolve_expected declared value_type
        | None -> value_type
      in
      ( TUnit,
        (let_decl.let_name, (bound_type, let_decl.let_mutable, None)) :: vars )
  | Ast.Assign (_, value, _)
  | Ast.FieldAssign (_, _, value, _)
  | Ast.NestedFieldAssign (_, _, value, _) ->
      ignore (fill_value_with vars (fresh_var ()) value);
      (TUnit, vars)
  | Ast.IndexAssign (_, index, value, _) ->
      ignore (fill_value_with vars TInt index);
      ignore (fill_value_with vars (fresh_var ()) value);
      (TUnit, vars)
  | Ast.Return (value, _) -> (
      match value with
      | None -> (TUnit, vars)
      | Some value ->
          ignore (fill_value_with vars return_type value);
          (TUnit, vars))
  | Ast.If if_stmt ->
      ignore (fill_value_with vars TBool if_stmt.condition);
      ignore
        (fill_synthetic_statements registry aliases current_module type_env
           vars return_type if_stmt.then_body);
      List.iter
        (fun (condition, body) ->
          ignore (fill_value_with vars TBool condition);
          ignore
            (fill_synthetic_statements registry aliases current_module type_env
               vars return_type body))
        if_stmt.elifs;
      (match if_stmt.else_body with
      | None -> ()
      | Some body ->
          ignore
            (fill_synthetic_statements registry aliases current_module type_env
               vars return_type body));
      (TUnit, vars)
  | Ast.While (condition, body, _) ->
      ignore (fill_value_with vars TBool condition);
      ignore
        (fill_synthetic_statements registry aliases current_module type_env
           vars return_type body);
      (TUnit, vars)
  | Ast.For (name, collection, body, _) ->
      let collection_type = fill_value_with vars (fresh_var ()) collection in
      let element_type =
        match prune collection_type with
        | TList element -> element
        | TStr -> TStr
        | TBytes -> TInt
        | _ -> fresh_var ()
      in
      ignore
        (fill_synthetic_statements registry aliases current_module type_env
           ((name, (element_type, false, None)) :: vars) return_type body);
      (TUnit, vars)
  | Ast.With (_, body, _) ->
      ignore
        (fill_synthetic_statements registry aliases current_module type_env
           vars return_type body);
      (TUnit, vars)
  | Ast.Errdefer body ->
      ignore
        (fill_synthetic_statements registry aliases current_module type_env
           vars return_type body);
      (TUnit, vars)

and fill_synthetic_statements registry aliases current_module type_env vars
    return_type statements : ty =
  let rec fill_from vars = function
    | [] -> TUnit
    | [ Ast.Expr expression ] ->
        (* The block's value comes from its last expression statement, so
           that statement is filled with the block's expected value type
           (the enclosing return/result variable), mirroring how the
           checker unifies the last statement type with the block type. *)
        fill_synthetic_types registry aliases current_module type_env vars
          return_type expression
    | [ statement ] -> (
        ignore
          (fill_synthetic_statement registry aliases current_module type_env
             vars return_type statement);
        TUnit)
    | statement :: rest ->
        let _, vars_for_rest =
          fill_synthetic_statement registry aliases current_module type_env
            vars return_type statement
        in
        fill_from vars_for_rest rest
  in
  fill_from vars statements

