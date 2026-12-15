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

let synthetic_node_type registry aliases current_module expected expression =
  match expression with
  | Ast.Constructor name | Ast.ConstructorValue name -> (
      match
        synthetic_constructor_type registry aliases current_module name expected
      with
      | Some _ as found -> found
      | None -> Some expected)
  | Ast.Variable name -> (
      match
        synthetic_variable_type registry aliases current_module name expected
      with
      | Some _ as found -> found
      | None -> Some expected)
  | _ -> Some expected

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

let rec fill_synthetic_types registry aliases current_module vars (expected : ty)
    (expression : Ast.expression) : ty =
  let skip_generic_callee =
    match expression with
    | Ast.Variable name -> (
        let info =
          match find_in registry.functions name with
          | Some _ as found -> found
          | None -> find_function current_module aliases registry name
        in
        match info with
        | Some info -> info.func_type_params <> []
        | None -> false)
    | _ -> false
  in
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
    | Ast.Conditional _ | Ast.Index _ | Ast.Field _ ->
        (* Derived from already-filled children in the arms below; these
           nodes never consult the identity table. *)
        fresh_var ()
    | _ -> (
    match Check_types.expression_type expression with
    | Some recorded -> recorded
    | None ->
        let filled =
          Option.value ~default:expected
            (synthetic_node_type registry aliases current_module expected
               expression)
        in
        (* Generic callees keep no synthetic function type: monomorphization
           keys are derived from the callee name and argument types. *)
        if not skip_generic_callee then
          Check_types.record_expression_type expression filled;
        filled))))
  in
  let fill_child child_expected child =
    fill_synthetic_types registry aliases current_module vars child_expected child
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
      (* In call position the checker resolves callees registry-first
         (builtins, then named functions), so a non-generic callee's type
         is derivable from the registry without consulting the identity
         table. Generic instantiations and indirect locals keep the
         recorded-type fallback. *)
      let synthetic_callee =
        match callee with
        | Ast.Variable callee_name ->
            variable_type_of_name vars registry aliases current_module
              callee_name (fresh_var ())
        | _ -> None
      in
      let callee_type_opt = synthetic_callee in
      let param_types =
        match Option.map prune callee_type_opt with
        | Some (TFun (params, _)) -> params
        | Some (TFunNamed (params, _)) ->
            List.map (fun (_, param_type, _) -> param_type) params
        | _ -> []
      in
      (* Fill each argument first: the returned child type replaces the
         identity-table read that used to build `recorded_arg_types`.
         Generic and indirect callees also avoid an `expression_type`
         fallback: their expected function type is rebuilt from the
         filled argument types and the checked call result type. *)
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
      let callee_expected =
        match callee_type_opt with
        | Some callee_type -> callee_type
        | None -> TFun (argument_types, type_)
      in
      let _ = fill_child callee_expected callee in
      type_
  | Ast.Closure closure ->
      let param_types =
        match prune type_ with
        | TFun (params, _) -> params
        | TFunNamed (params, _) ->
            List.map (fun (_, param_type, _) -> param_type) params
        | _ -> []
      in
      let return_type =
        match prune type_ with
        | TFun (_, return_type) -> return_type
        | TFunNamed (_, return_type) -> return_type
        | _ -> fresh_var ()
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
                fill_synthetic_types registry aliases current_module []
                  default_expected default
              in
              ())
        closure.closure_params;
      fill_synthetic_statements registry aliases current_module return_type
        closure.closure_body;
      type_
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
      let _ = fill_child (fresh_var ()) scrutinee in
      List.iter
        (fill_synthetic_case registry aliases current_module type_)
        cases;
      type_
  | Ast.Raise value ->
      let _ = fill_child (fresh_var ()) value in
      type_
  | Ast.Try (body, cases) ->
      fill_synthetic_statements registry aliases current_module type_ body;
      List.iter
        (fill_synthetic_case registry aliases current_module type_)
        cases;
      type_
  | Ast.TryFinally (body, cases, finalizer) ->
      fill_synthetic_statements registry aliases current_module type_ body;
      List.iter
        (fill_synthetic_case registry aliases current_module type_)
        cases;
      fill_synthetic_statements registry aliases current_module (fresh_var ())
        finalizer;
      type_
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

and fill_synthetic_case registry aliases current_module return_type
    (case : Ast.case) =
  (match case.guard with
  | None -> ()
  | Some guard ->
      ignore (fill_synthetic_types registry aliases current_module [] TBool guard));
  fill_synthetic_statements registry aliases current_module return_type
    case.body

and fill_synthetic_statement registry aliases current_module return_type
    (statement : Ast.statement) =
  let fill_value value =
    ignore (fill_synthetic_types registry aliases current_module [] (fresh_var ()) value)
  in
  match statement with
  | Ast.Expr expression -> fill_value expression
  | Ast.Let let_decl -> fill_value let_decl.let_value
  | Ast.Assign (_, value, _)
  | Ast.FieldAssign (_, _, value, _)
  | Ast.NestedFieldAssign (_, _, value, _) ->
      fill_value value
  | Ast.IndexAssign (_, index, value, _) ->
      ignore (fill_synthetic_types registry aliases current_module [] TInt index);
      fill_value value
  | Ast.Return (value, _) -> (
      match value with
      | None -> ()
      | Some value ->
          ignore
            (fill_synthetic_types registry aliases current_module [] return_type
               value)
      )
  | Ast.If if_stmt -> (
      ignore
        (fill_synthetic_types registry aliases current_module [] TBool
           if_stmt.condition);
      fill_synthetic_statements registry aliases current_module return_type
        if_stmt.then_body;
      List.iter
        (fun (condition, body) ->
          ignore
            (fill_synthetic_types registry aliases current_module [] TBool condition);
          fill_synthetic_statements registry aliases current_module return_type
            body)
        if_stmt.elifs;
      match if_stmt.else_body with
      | None -> ()
      | Some body ->
          fill_synthetic_statements registry aliases current_module return_type
            body)
  | Ast.While (condition, body, _) ->
      ignore
        (fill_synthetic_types registry aliases current_module [] TBool condition);
      fill_synthetic_statements registry aliases current_module return_type body
  | Ast.For (_, collection, body, _) ->
      fill_value collection;
      fill_synthetic_statements registry aliases current_module return_type body
  | Ast.With (_, body, _) ->
      fill_synthetic_statements registry aliases current_module return_type body
  | Ast.Errdefer body ->
      fill_synthetic_statements registry aliases current_module return_type body

and fill_synthetic_statements registry aliases current_module return_type
    statements =
  List.iter
    (fill_synthetic_statement registry aliases current_module return_type)
    statements

