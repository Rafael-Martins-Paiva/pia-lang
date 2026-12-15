open Check_registry
open Check_resolve
open Check_traits

(* Service cells for the operators functor: installed after the
   recursive group below is defined; the functor delegates through
   them so instantiation can precede the group (mutual recursion
   through a functor parameter). *)
let check_expression_cell :
    (Check_context.t ->
     Check_context.vars ->
     Ast.expression ->
     Check_types.ty * Ast.expression)
    ref =
  ref (fun _ _ _ -> failwith "operators service not installed")

let checked_kind_dispatch_cell :
    (Check_context.t ->
     Check_types.ty ->
     string ->
     string ->
     Ast.expression list ->
     Check_types.ty ->
     (Check_types.ty * Ast.expression) option)
    ref =
  ref (fun _ _ _ _ _ _ -> None)

let check_constructor_cell :
    (Check_context.t ->
     Check_context.vars ->
     Check_patterns.constructor_info ->
     Ast.argument list ->
     Check_types.ty * Ast.expression)
    ref =
  ref (fun _ _ _ _ -> failwith "calls service not installed")

module Operators = Check_operators.Make (struct
  let check_expression ctx vars expression =
    !check_expression_cell ctx vars expression

  let checked_kind_dispatch ctx type_ kind method_name checked_args result_type =
    !checked_kind_dispatch_cell ctx type_ kind method_name checked_args
      result_type
end)

module Calls = Check_calls.Make (struct
  let check_expression ctx vars expression =
    !check_expression_cell ctx vars expression

  let checked_kind_dispatch ctx type_ kind method_name checked_args result_type =
    !checked_kind_dispatch_cell ctx type_ kind method_name checked_args
      result_type

  let check_constructor ctx vars ctor arguments =
    !check_constructor_cell ctx vars ctor arguments
end)

let rec check_expression (ctx : Check_context.t) vars
    expression =
  let type_, checked_expression =
    check_expression_raw ctx vars
      expression
  in
  (* No expression-type table is recorded here: typed Hir for checked
     bodies is built structurally by Check_synthetic.typed_* after the
     whole function/value has been checked (see check_function.ml and
     check_values.ml), when all checker links are final. *)
  (type_, checked_expression)

and check_expression_raw (ctx : Check_context.t) vars
    expression =
  match expression with
  | Ast.Literal literal -> Check_types.literal_type literal
  | Ast.Variable name ->
      check_no_dynamic_eval name;
      check_variable ctx vars name
  | Ast.Constructor name ->
      check_expression ctx vars
        (Ast.Variable name)
  | Ast.ConstructorValue name when name = "None" ->
      check_variable ctx vars name
  | Ast.ConstructorValue name ->
      check_constructor_value ctx name
  | Ast.List items ->
      let element_type = fresh_var () in
      let checked_items =
        List.map
          (fun item ->
            let item_type, checked_item =
              check_expression ctx
                vars item
            in
            unify element_type item_type;
            checked_item)
          items
      in
      (TList (prune element_type), Ast.List checked_items)
  | Ast.Tuple items ->
      let checked =
        List.map
          (check_expression ctx
             vars)
          items
      in
      (TTuple (List.map fst checked), Ast.Tuple (List.map snd checked))
  | Ast.Call (callee, arguments) ->
      Calls.check_call ctx vars callee
        arguments
  | Ast.CallIndirect (callee, arguments) ->
      Calls.check_call ctx vars callee
        arguments
  | Ast.Closure closure ->
      check_closure ctx vars
        closure
  | Ast.Field (record, field_name) -> (
      match
        module_field_target ctx vars record field_name
      with
      | Some name ->
          check_expression ctx vars
            (Ast.Variable name)
      | None -> (
          match
            module_constructor_target ctx vars record
              field_name
          with
          | Some name ->
              Calls.check_call ctx vars
                (Ast.Variable name) []
          | None ->
              let record_type, checked_record =
                check_expression ctx vars record
              in
              Operators.check_field ctx record_type checked_record field_name))
  | Ast.Binary (operator, left, right) ->
      Operators.check_binary ctx vars
        operator left right
  | Ast.Unary (operator, operand) ->
      Operators.check_unary ctx vars operator
        operand
  | Ast.Conditional (condition, then_value, else_value) ->
      let condition_type, checked_condition =
        check_expression ctx vars
          condition
      in
      unify TBool condition_type;
      let then_type, checked_then =
        check_expression ctx vars
          then_value
      in
      let else_type, checked_else =
        check_expression ctx vars
          else_value
      in
      unify then_type else_type;
      ( prune then_type,
        Ast.Conditional (checked_condition, checked_then, checked_else) )
  | Ast.Match (scrutinee, cases) ->
      check_match ctx vars
        scrutinee cases
  | Ast.Raise raise_expression ->
      let exception_type, checked_exception =
        check_expression ctx vars
          raise_expression
      in
      (match prune exception_type with
      | TNamed ("exn", _) | TVar _ | TError -> ()
      | other ->
          fail ~code:"E_TYPE_MISMATCH"
            ~message:("`raise` requires exception value, got " ^ type_name other)
            ());
      (fresh_var (), Ast.Raise checked_exception)
  | Ast.Try (body, cases) ->
      let result_type = fresh_var () in
      let exception_type = TNamed ("exn", []) in
      let body_type, checked_body =
        check_block ctx vars body
      in
      let body_produces_value =
        match List.rev body with Ast.Expr _ :: _ -> true | _ -> false
      in
      if body_produces_value then unify result_type body_type;
      let checked_cases =
        List.map
          (fun (case : Ast.case) ->
            let pattern_vars, checked_pattern =
              Patterns.check_pattern ctx.module_name ctx.aliases ctx.registry
                exception_type case.pattern
            in
            let case_vars = pattern_vars @ vars in
            let checked_guard =
              match case.guard with
              | None -> None
              | Some guard ->
                  let guard_type, checked_guard =
                    check_expression ctx case_vars guard
                  in
                  unify TBool guard_type;
                  Some checked_guard
            in
            let body_type, checked_case_body =
              check_block ctx
                case_vars case.body
            in
            unify result_type body_type;
            {
              case with
              pattern = checked_pattern;
              guard = checked_guard;
              body = checked_case_body;
            })
          cases
      in
      (prune result_type, Ast.Try (checked_body, checked_cases))
  | Ast.TryFinally (body, cases, finalizer) ->
      let result_type, checked_try =
        check_expression ctx vars
          (Ast.Try (body, cases))
      in
      let checked_body, checked_cases =
        match checked_try with
        | Ast.Try (checked_body, checked_cases) -> (checked_body, checked_cases)
        | _ -> assert false
      in
      let _, checked_finalizer =
        check_block ctx vars
          finalizer
      in
      ( prune result_type,
        Ast.TryFinally (checked_body, checked_cases, checked_finalizer) )
  | Ast.FString parts ->
      let checked_parts =
        List.map
          (fun part ->
            match part with
            | Ast.FLiteral text -> Ast.FLiteral text
            | Ast.FExpression expression ->
                let _, checked_expression =
                  check_expression ctx vars expression
                in
                Ast.FExpression checked_expression)
          parts
      in
      (TStr, Ast.FString checked_parts)
  | Ast.Index (collection, index) ->
      Operators.check_index ctx vars
        collection index

and check_variable (ctx : Check_context.t) vars name =
  match List.assoc_opt name vars with
  | Some (type_, _, _) -> (type_, Ast.Variable name)
  | None -> (
      match find_constructor ctx.module_name ctx.aliases ctx.registry name with
      | Some ctor ->
          check_constructor ctx
            vars ctor []
      | None -> (
          match find_value ctx.module_name ctx.aliases ctx.registry name with
          | Some value ->
              (value.value_type, Ast.Variable value.value_qualified_name)
          | None -> (
              match find_function ctx.module_name ctx.aliases ctx.registry name with
              | Some original_func ->
                  check_call_exposure ctx.module_name name original_func;
                  let func = Calls.instantiate_function original_func in
                  ( TFun
                      ( List.map (fun param -> param.param_type) func.func_params,
                        func.func_return ),
                    Ast.Variable original_func.func_qualified_name )
              | None ->
                  if name = "None" then
                    let element = fresh_var () in
                    (TOption element, Ast.Constructor "None")
                  else if name = "Some" || name = "Ok" || name = "Err" then
                    fail ~code:"E_TYPE_CONSTRUCTOR_ARITY"
                      ~message:("constructor `" ^ name ^ "` requires arguments")
                      ()
                  else if builtin_function name then check_builtin_value name
                  else
                    fail ~code:"E_TYPE_UNKNOWN"
                      ~message:("unknown name `" ^ name ^ "`")
                      ~hints:[ "check spelling, scope, imports, and #[expose]" ]
                      ())))

and check_builtin_value name =
  let checked_closure params return_type call =
    let count = List.length params in
    let names =
      List.init count (fun index -> "__builtin_arg_" ^ string_of_int index)
    in
    let args =
      List.map
        (fun name -> { Ast.name = None; value = Ast.Variable name })
        names
    in
    let rendered =
      Ast.Closure
        {
          closure_params = List.map (fun name -> (name, Ast.Unit, None)) names;
          closure_return = None;
          closure_body = [ Ast.Expr (call args) ];
          closure_captures = [];
        }
    in
    (TFun (params, return_type), rendered)
  in
  let call name args = Ast.Call (Ast.Variable name, args) in
  match name with
  | "__print" ->
      checked_closure [ fresh_var () ] TUnit (fun args -> call name args)
  | "__secure_log" -> checked_closure [ TStr ] TUnit (fun args -> call name args)
  | "len" ->
      checked_closure [ TList (fresh_var ()) ] TInt (fun args -> call name args)
  | "to_str" ->
      checked_closure [ fresh_var () ] TStr (fun args -> call name args)
  | "to_int" -> checked_closure [ TStr ] TInt (fun args -> call name args)
  | "to_float" -> checked_closure [ TStr ] TFloat (fun args -> call name args)
  | "panic" ->
      checked_closure [ TStr ] (fresh_var ()) (fun args -> call name args)
  | "assert" -> checked_closure [ TBool ] TUnit (fun args -> call name args)
  | "declassify" ->
      let value_type = fresh_var () in
      checked_closure [ value_type ] value_type (fun args -> call name args)
  | _ ->
      fail ~code:"E_TYPE_UNKNOWN" ~message:("unknown builtin `" ^ name ^ "`") ()

and builtin_function = function
  | "__print" | "__secure_log" | "len" | "to_str" | "to_int" | "to_float" | "panic"
  | "assert" | "declassify" ->
      true
  | _ -> false

and check_closure_defaults (ctx : Check_context.t) vars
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
              check_expression ctx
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
    check_block (Check_context.with_function_info ctx closure_function) recursive_vars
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

and check_closure (ctx : Check_context.t) vars closure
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
    check_block (Check_context.with_function_info ctx closure_function) inner_vars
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

and check_constructor_value (ctx : Check_context.t) name =
  let checked_closure param_count call =
    let names =
      List.init param_count (fun index -> "__ctor_arg_" ^ string_of_int index)
    in
    let args =
      List.map
        (fun name -> { Ast.name = None; value = Ast.Variable name })
        names
    in
    let params = List.map (fun name -> (name, Ast.Unit, None)) names in
    Ast.Closure
      {
        closure_params = params;
        closure_return = None;
        closure_body = [ Ast.Expr (call args) ];
        closure_captures = [];
      }
  in
  match find_constructor ctx.module_name ctx.aliases ctx.registry name with
  | Some ctor -> (
      check_ctor_exposure ctx.registry ctx.module_name ctor;
      match ctor.ctor_kind with
      | RecordConstructor ->
          let type_info = Hashtbl.find ctx.registry.types ctor.ctor_type in
          let fields =
            match type_info.kind with RecordType fields -> fields | _ -> []
          in
          let type_args = fresh_type_args type_info.type_params in
          let substitution = replacements type_info.type_params type_args in
          let param_types =
            List.map
              (fun (field : field_info) ->
                substitute_type substitution field.field_type)
              fields
          in
          let result_type = TNamed (ctor.ctor_type, type_args) in
          ( TFun (param_types, result_type),
            checked_closure (List.length fields) (fun args ->
                Ast.Call (Ast.Constructor ctor.ctor_qualified_name, args)) )
      | EnumConstructor ->
          let type_info = Hashtbl.find ctx.registry.types ctor.ctor_type in
          let case =
            match type_info.kind with
            | EnumType cases ->
                List.find
                  (fun (case : enum_case_info) ->
                    case.enum_case_name = ctor.ctor_short_name)
                  cases
            | _ ->
                {
                  enum_case_name = ctor.ctor_short_name;
                  enum_payload = [];
                  enum_payload_names = [];
                }
          in
          let type_args = fresh_type_args type_info.type_params in
          let substitution = replacements type_info.type_params type_args in
          let param_types =
            List.map (substitute_type substitution) case.enum_payload
          in
          let result_type = TNamed (ctor.ctor_type, type_args) in
          ( TFun (param_types, result_type),
            checked_closure (List.length case.enum_payload) (fun args ->
                Ast.Call (Ast.Constructor ctor.ctor_qualified_name, args)) )
      | ExceptionConstructor ->
          let original_payload =
            match
              find_in ctx.registry.exception_payloads ctor.ctor_qualified_name
            with
            | Some payload -> payload
            | None -> []
          in
          let type_params =
            match
              find_in ctx.registry.exception_type_params ctor.ctor_qualified_name
            with
            | Some params -> params
            | None -> []
          in
          let type_args = fresh_type_args type_params in
          let substitution = replacements type_params type_args in
          let param_types =
            List.map (substitute_type substitution) original_payload
          in
          ( TFun (param_types, TNamed ("exn", [])),
            checked_closure (List.length original_payload) (fun args ->
                Ast.Call (Ast.Constructor ctor.ctor_qualified_name, args)) ))
  | None -> (
      match name with
      | "Some" ->
          let element = fresh_var () in
          ( TFun ([ element ], TOption element),
            checked_closure 1 (fun args ->
                Ast.Call (Ast.Constructor "Some", args)) )
      | "None" ->
          let element = fresh_var () in
          ( TFun ([], TOption element),
            checked_closure 0 (fun args ->
                Ast.Call (Ast.Constructor "None", args)) )
      | "Ok" ->
          let ok_type = fresh_var () in
          let error_type = fresh_var () in
          ( TFun ([ ok_type ], TResult (ok_type, error_type)),
            checked_closure 1 (fun args ->
                Ast.Call (Ast.Constructor "Ok", args)) )
      | "Err" ->
          let ok_type = fresh_var () in
          let error_type = fresh_var () in
          ( TFun ([ error_type ], TResult (ok_type, error_type)),
            checked_closure 1 (fun args ->
                Ast.Call (Ast.Constructor "Err", args)) )
      | _ ->
          fail ~code:"E_TYPE_UNKNOWN"
            ~message:("unknown constructor `" ^ name ^ "`")
            ())

and check_constructor (ctx : Check_context.t) vars ctor
    arguments =
  check_ctor_exposure ctx.registry ctx.module_name ctor;
  match ctor.ctor_kind with
  | RecordConstructor ->
      check_record ctx vars ctor
        arguments
  | EnumConstructor ->
      check_enum_constructor ctx
        vars ctor arguments
  | ExceptionConstructor ->
      check_exception_constructor ctx vars ctor arguments

and check_exception_constructor (ctx : Check_context.t)
    vars ctor arguments =
  let original_payload =
    match find_in ctx.registry.exception_payloads ctor.ctor_qualified_name with
    | Some payload -> payload
    | None -> []
  in
  let type_params =
    match find_in ctx.registry.exception_type_params ctor.ctor_qualified_name with
    | Some params -> params
    | None -> []
  in
  let type_args = fresh_type_args type_params in
  let substitution = replacements type_params type_args in
  let payload = List.map (substitute_type substitution) original_payload in
  let named =
    List.exists
      (fun (argument : Ast.argument) -> Option.is_some argument.name)
      arguments
  in
  let checked_args =
    if named then
      let payload_names =
        match
          find_in ctx.registry.exception_payload_names ctor.ctor_qualified_name
        with
        | Some names -> names
        | None -> []
      in
      let (case : enum_case_info) =
        {
          enum_case_name = ctor.ctor_short_name;
          enum_payload = original_payload;
          enum_payload_names = payload_names;
        }
      in
      check_named_payload ctx vars
        case substitution arguments
    else
      check_expected_args ctx vars
        payload arguments
  in
  ( TNamed ("exn", []),
    Ast.Call (Ast.Constructor ctor.ctor_qualified_name, checked_args) )

and check_expected_args (ctx : Check_context.t) vars
    expected (arguments : Ast.argument list) =
  if
    List.exists
      (fun (argument : Ast.argument) -> Option.is_some argument.name)
      arguments
  then
    fail ~code:"E_TYPE_CONSTRUCTOR_FIELD_UNKNOWN"
      ~message:"named fields are supported for record constructors" ();
  Calls.check_arity_count "constructor" (List.length expected) (List.length arguments);
  List.map2
    (fun expected_type (argument : Ast.argument) ->
      let actual_type, checked_value =
        check_expression ctx vars
          argument.value
      in
      unify expected_type actual_type;
      ({ name = None; value = checked_value } : Ast.argument))
    expected arguments

and check_enum_constructor (ctx : Check_context.t) vars
    ctor (arguments : Ast.argument list) =
  let type_info = Hashtbl.find ctx.registry.types ctor.ctor_type in
  let case =
    match type_info.kind with
    | EnumType cases ->
        List.find
          (fun (case : enum_case_info) ->
            case.enum_case_name = ctor.ctor_short_name)
          cases
    | _ ->
        fail ~code:"E_TYPE_ENUM" ~message:"constructor no longer matches enum"
          ()
  in
  let type_args = fresh_type_args type_info.type_params in
  let substitution = replacements type_info.type_params type_args in
  let named =
    List.exists
      (fun (argument : Ast.argument) -> Option.is_some argument.name)
      arguments
  in
  let checked_args =
    if named then
      check_named_payload ctx vars
        case substitution arguments
    else
      check_expected_args ctx vars
        (List.map (substitute_type substitution) case.enum_payload)
        arguments
  in
  ( TNamed (ctor.ctor_type, type_args),
    Ast.Call (Ast.Constructor ctor.ctor_qualified_name, checked_args) )

and check_named_payload (ctx : Check_context.t) vars
    case substitution arguments =
  if case.enum_payload_names = [] then
    fail ~code:"E_TYPE_CONSTRUCTOR_FIELD_UNKNOWN"
      ~message:"enum constructor has no named payload" ();
  Calls.check_arity_count "constructor"
    (List.length case.enum_payload)
    (List.length arguments);
  let payload = List.map (substitute_type substitution) case.enum_payload in
  let rec take name scanned (remaining : Ast.argument list) =
    match remaining with
    | [] -> None
    | (argument : Ast.argument) :: rest ->
        if argument.name = Some name then Some (argument, scanned @ rest)
        else take name (scanned @ [ argument ]) rest
  in
  let rec scan names payload (checked : Ast.argument list) remaining =
    match (names, payload) with
    | [], [] ->
        if remaining = [] then List.rev checked
        else
          fail ~code:"E_TYPE_CONSTRUCTOR_FIELD_UNKNOWN"
            ~message:"unknown enum payload field" ()
    | name :: rest_names, expected_type :: rest_payload -> (
        match take name [] remaining with
        | None ->
            fail ~code:"E_TYPE_CONSTRUCTOR_FIELD"
              ~message:("missing payload field `" ^ name ^ "`")
              ()
        | Some (argument, rest) ->
            let actual_type, checked_value =
              check_expression ctx
                vars argument.value
            in
            unify expected_type actual_type;
            scan rest_names rest_payload
              (({ name = None; value = checked_value } : Ast.argument)
              :: checked)
              rest)
    | _ ->
        fail ~code:"E_TYPE_CONSTRUCTOR_ARITY" ~message:"malformed enum payload"
          ()
  in
  scan case.enum_payload_names payload [] arguments

and check_record (ctx : Check_context.t) vars ctor
    (arguments : Ast.argument list) =
  let type_info = Hashtbl.find ctx.registry.types ctor.ctor_type in
  let fields =
    match type_info.kind with
    | RecordType fields -> fields
    | _ ->
        fail ~code:"E_TYPE_RECORD"
          ~message:"record constructor no longer matches record" ()
  in
  let type_args = fresh_type_args type_info.type_params in
  let substitution = replacements type_info.type_params type_args in
  let fields =
    List.map
      (fun (field : field_info) ->
        {
          field with
          field_type = substitute_type substitution field.field_type;
        })
      fields
  in
  let checked_args =
    check_mixed_record ctx vars
      fields arguments
  in
  ( TNamed (ctor.ctor_type, type_args),
    Ast.Call (Ast.Constructor ctor.ctor_qualified_name, checked_args) )

and check_mixed_record (ctx : Check_context.t) vars
    (fields : field_info list) (arguments : Ast.argument list) =
  let rec take_named name scanned (remaining : Ast.argument list) =
    match remaining with
    | [] -> None
    | (argument : Ast.argument) :: rest ->
        if argument.name = Some name then Some (argument, scanned @ rest)
        else take_named name (scanned @ [ argument ]) rest
  in
  let rec reject_duplicates seen remaining =
    match remaining with
    | [] -> ()
    | (argument : Ast.argument) :: rest -> (
        match argument.name with
        | None -> reject_duplicates seen rest
        | Some name ->
            if List.mem name seen then
              fail ~code:"E_TYPE_CONSTRUCTOR_FIELD_DUPLICATE"
                ~message:("duplicate field `" ^ name ^ "`")
                ();
            reject_duplicates (name :: seen) rest)
  in
  let known_fields =
    List.map (fun (field : field_info) -> field.field_name) fields
  in
  List.iter
    (fun (argument : Ast.argument) ->
      match argument.name with
      | None -> ()
      | Some name ->
          if not (List.mem name known_fields) then
            fail ~code:"E_TYPE_CONSTRUCTOR_FIELD_UNKNOWN"
              ~message:("unknown field `" ^ name ^ "`")
              ())
    arguments;
  reject_duplicates [] arguments;
  let check_argument (field : field_info) (argument : Ast.argument) =
    let actual_type, checked_value =
      check_expression ctx vars
        argument.value
    in
    unify field.field_type actual_type;
    ({ name = None; value = checked_value } : Ast.argument)
  in
  let check_default (field : field_info) =
    match field.field_default with
    | Some default ->
        let actual_type, checked_value =
          check_expression ctx []
            default
        in
        unify field.field_type actual_type;
        ({ name = None; value = checked_value } : Ast.argument)
    | None ->
        fail ~code:"E_TYPE_CONSTRUCTOR_FIELD"
          ~message:("missing field `" ^ field.field_name ^ "`")
          ()
  in
  let rec scan remaining_fields remaining_arguments checked named_mode =
    match remaining_fields with
    | [] ->
        if remaining_arguments = [] then List.rev checked
        else
          let rec duplicate_or_unknown = function
            | [] ->
                fail ~code:"E_TYPE_CONSTRUCTOR_FIELD_UNKNOWN"
                  ~message:"unknown record field in constructor" ()
            | (argument : Ast.argument) :: rest -> (
                match argument.name with
                | None ->
                    fail ~code:"E_TYPE_CONSTRUCTOR_FIELD_UNKNOWN"
                      ~message:
                        "positional argument follows named argument or cannot \
                         fill remaining fields"
                      ()
                | Some name ->
                    if List.mem name known_fields then
                      fail ~code:"E_TYPE_CONSTRUCTOR_FIELD_DUPLICATE"
                        ~message:("duplicate field `" ^ name ^ "`")
                        ()
                    else if rest = [] then
                      fail ~code:"E_TYPE_CONSTRUCTOR_FIELD_UNKNOWN"
                        ~message:("unknown field `" ^ name ^ "`")
                        ()
                    else duplicate_or_unknown rest)
          in
          duplicate_or_unknown remaining_arguments
    | (field : field_info) :: rest_fields -> (
        let named_argument =
          take_named field.field_name [] remaining_arguments
        in
        let positional_argument =
          match remaining_arguments with
          | (argument : Ast.argument) :: rest
            when argument.name = None && not named_mode ->
              Some (argument, rest)
          | _ -> None
        in
        let choice =
          if not named_mode then
            match positional_argument with
            | Some _ as argument -> argument
            | None -> named_argument
          else named_argument
        in
        match choice with
        | Some (argument, rest_arguments) ->
            let checked_argument = check_argument field argument in
            let named_now =
              match argument.name with None -> named_mode | Some _ -> true
            in
            scan rest_fields rest_arguments
              (checked_argument :: checked)
              named_now
        | None -> (
            match field.field_default with
            | Some _ ->
                let checked_argument = check_default field in
                scan rest_fields remaining_arguments
                  (checked_argument :: checked)
                  named_mode
            | None -> (
                match remaining_arguments with
                | (argument : Ast.argument) :: _ when argument.name <> None ->
                    fail ~code:"E_TYPE_CONSTRUCTOR_FIELD"
                      ~message:("missing field `" ^ field.field_name ^ "`")
                      ()
                | _ ->
                    fail ~code:"E_TYPE_CONSTRUCTOR_FIELD"
                      ~message:("missing field `" ^ field.field_name ^ "`")
                      ())))
  in
  scan fields arguments [] false

and module_constructor_target (ctx : Check_context.t) vars record field_name =
  let rec receiver_path expression accumulated =
    match expression with
    | Ast.Variable name -> Some (name :: accumulated)
    | Ast.Field (inner, field) -> receiver_path inner (field :: accumulated)
    | _ -> None
  in
  match receiver_path record [] with
  | Some (root :: _ as components) when not (List.mem_assoc root vars) -> (
      let component_name = String.concat "::" components in
      match find_module_key ctx.module_name ctx.registry component_name with
      | Some module_name ->
          let constructor_name = module_name ^ "::" ^ field_name in
          if find_in ctx.registry.constructors constructor_name <> None then
            Some constructor_name
          else None
      | None -> None)
  | _ -> None

and module_field_target (ctx : Check_context.t) vars record field_name =
  let rec receiver_path expression accumulated =
    match expression with
    | Ast.Variable name -> Some (name :: accumulated)
    | Ast.Field (inner, field) -> receiver_path inner (field :: accumulated)
    | _ -> None
  in
  match receiver_path record [] with
  | Some (root :: _ as components) when not (List.mem_assoc root vars) -> (
      let component_name = String.concat "::" components in
      match find_module_key ctx.module_name ctx.registry component_name with
      | Some module_name ->
          let value_name = module_name ^ "::" ^ field_name in
          if find_in ctx.registry.values value_name <> None then Some value_name
          else None
      | None -> None)
  | _ -> None

and checked_kind_scheme_var (ctx : Check_context.t) type_ kind =
  match prune type_ with
  | TVar var ->
      if
        List.exists
          (fun (scheme_var : tyvar) -> scheme_var.id = var.id)
          ctx.function_info.func_scheme_vars
        && scheme_var_has_constraint ctx.function_info var kind
      then Some var
      else None
  | _ -> None

and checked_kind_dispatch (ctx : Check_context.t) type_ kind method_name checked_args
    result_type =
  match checked_kind_scheme_var ctx type_ kind with
  | None -> None
  | Some var ->
      let dictionary_arg =
        dictionary_argument
          (Ast.Variable (checked_kind_dictionary_param var.name kind))
      in
      let checked_arguments =
        List.map (fun value -> { Ast.name = None; value }) checked_args
      in
      let dispatch_name = "__trait_dispatch_" ^ kind ^ "_" ^ method_name in
      Some
        ( result_type,
          Ast.Call
            (Ast.Variable dispatch_name, checked_arguments @ [ dictionary_arg ])
        )

and check_match (ctx : Check_context.t) vars scrutinee
    (cases : Ast.case list) =
  let scrutinee_type, checked_scrutinee =
    check_expression ctx vars
      scrutinee
  in
  let result_type = fresh_var () in
  let checked_cases =
    List.map
      (fun (case : Ast.case) ->
        let pattern_vars, checked_pattern =
          Patterns.check_pattern ctx.module_name ctx.aliases ctx.registry scrutinee_type
            case.pattern
        in
        let case_vars = pattern_vars @ vars in
        let checked_guard =
          match case.guard with
          | None -> None
          | Some guard ->
              let guard_type, checked_guard =
                check_expression ctx case_vars guard
              in
              unify TBool guard_type;
              Some checked_guard
        in
        let body_type, checked_body =
          check_block ctx case_vars
            case.body
        in
        unify result_type body_type;
        {
          case with
          pattern = checked_pattern;
          guard = checked_guard;
          body = checked_body;
        })
      cases
  in
  Patterns.check_exhaustiveness ctx.registry (prune scrutinee_type) checked_cases;
  (prune result_type, Ast.Match (checked_scrutinee, checked_cases))

and check_block (ctx : Check_context.t) vars statements
    =
  let rec scan vars statements checked =
    match statements with
    | [] -> (TUnit, List.rev checked)
    | Ast.Errdefer cleanup :: rest ->
        let error_name = "__errdefer_error" in
        let rethrow = Ast.Expr (Ast.Raise (Ast.Variable error_name)) in
        let error_case =
          {
            Ast.pattern = Ast.VariablePattern error_name;
            guard = None;
            body = cleanup @ [ rethrow ];
            span = None;
          }
        in
        let wrapped = Ast.Try (rest, [ error_case ]) in
        scan vars [ Ast.Expr wrapped ] checked
    | [ statement ] -> (
        let checked_statement, value_type, _ =
          check_statement ctx vars
            statement
        in
        match checked_statement with
        | Ast.Expr _ -> (value_type, List.rev (checked_statement :: checked))
        | _ -> (TUnit, List.rev (checked_statement :: checked)))
    | statement :: rest ->
        let checked_statement, _, vars_for_rest =
          check_statement ctx vars
            statement
        in
        scan vars_for_rest rest (checked_statement :: checked)
  in
  scan vars statements []

and checked_function_alias (ctx : Check_context.t) vars expression =
  match expression with
  | Ast.Variable name -> (
      match List.assoc_opt name vars with
      | Some (_, _, source_function) -> source_function
      | None -> (
          match find_function ctx.module_name ctx.aliases ctx.registry name with
          | Some original_func -> Some original_func.func_qualified_name
          | None -> None))
  | _ -> None

and check_statement (ctx : Check_context.t) vars
    statement =
  match statement with
  | Ast.Expr expression ->
      let expression_type, checked_expression =
        check_expression ctx vars
          expression
      in
      (Ast.Expr checked_expression, expression_type, vars)
  | Ast.Let let_decl when let_decl.let_recursive -> (
      if let_decl.let_mutable then
        fail ~code:"E_MUTABILITY" ~message:"`let rec mut` is not supported" ();
      match let_decl.let_value with
      | Ast.Closure closure ->
          let inferred_type, checked_value =
            check_recursive_closure ctx vars let_decl.let_name closure
          in
          let declared_type =
            match let_decl.let_type with
            | None -> inferred_type
            | Some type_expr ->
                check_type_known_with_params ctx.module_name ctx.aliases ctx.registry
                  (func_type_param_names ctx.function_info)
                  type_expr;
                let type_param_env = func_type_param_env ctx.function_info in
                let type_ =
                  type_of_with_params ctx.module_name ctx.aliases ctx.registry
                    type_param_env type_expr
                in
                unify type_ inferred_type;
                type_
          in
          let checked_decl = { let_decl with let_value = checked_value } in
          let vars_for_rest =
            ( let_decl.let_name,
              (prune declared_type, let_decl.let_mutable, None) )
            :: vars
          in
          (Ast.Let checked_decl, TUnit, vars_for_rest)
      | _ ->
          fail ~code:"E_TYPE_MISMATCH"
            ~message:"`let rec` requires a `fn` value" ())
  | Ast.Let let_decl ->
      let source_function =
        if let_decl.let_mutable then None
        else
          checked_function_alias ctx vars
            let_decl.let_value
      in
      let inferred_type, checked_value =
        check_expression ctx vars
          let_decl.let_value
      in
      let declared_type =
        match let_decl.let_type with
        | None -> inferred_type
        | Some type_expr -> (
            check_type_known_with_params ctx.module_name ctx.aliases ctx.registry
              (func_type_param_names ctx.function_info)
              type_expr;
            let type_param_env = func_type_param_env ctx.function_info in
            let type_ =
              type_of_with_params ctx.module_name ctx.aliases ctx.registry type_param_env
                type_expr
            in
            unify type_ inferred_type;
            match prune inferred_type with
            | TFunNamed _ -> prune inferred_type
            | _ -> type_)
      in
      let checked_decl = { let_decl with let_value = checked_value } in
      let vars_for_rest =
        ( let_decl.let_name,
          (prune declared_type, let_decl.let_mutable, source_function) )
        :: vars
      in
      (Ast.Let checked_decl, TUnit, vars_for_rest)
  | Ast.Assign (name, value, span) -> (
      let value_type, checked_value =
        check_expression ctx vars
          value
      in
      match List.assoc_opt name vars with
      | None ->
          fail ~code:"E_TYPE_UNKNOWN"
            ~message:("cannot assign unknown variable `" ^ name ^ "`")
            ?span ()
      | Some (target_type, mutable_, _) ->
          if not mutable_ then
            fail ~code:"E_MUTABILITY"
              ~message:
                ("variable `" ^ name ^ "` is immutable; declare `let mut`")
              ?span ();
          unify target_type value_type;
          (Ast.Assign (name, checked_value, span), TUnit, vars))
  | Ast.FieldAssign (name, field_name, value, span) -> (
      let value_type, checked_value =
        check_expression ctx vars
          value
      in
      match List.assoc_opt name vars with
      | None ->
          fail ~code:"E_TYPE_UNKNOWN"
            ~message:("cannot assign unknown variable `" ^ name ^ "`")
            ?span ()
      | Some (record_type, mutable_, _) -> (
          if not mutable_ then
            fail ~code:"E_MUTABILITY"
              ~message:
                ("variable `" ^ name ^ "` is immutable; declare `let mut`")
              ?span ();
          match prune record_type with
          | TNamed (type_name, type_args) -> (
              match find_in ctx.registry.types type_name with
              | None ->
                  fail ~code:"E_TYPE_FIELD_UNKNOWN"
                    ~message:("unknown record type `" ^ type_name ^ "`")
                    ?span ()
              | Some type_info -> (
                  match type_info.kind with
                  | RecordType fields -> (
                      match
                        List.find_opt
                          (fun (field : field_info) ->
                            field.field_name = field_name)
                          fields
                      with
                      | None ->
                          fail ~code:"E_TYPE_FIELD_UNKNOWN"
                            ~message:
                              ("unknown field `" ^ field_name ^ "` on `"
                             ^ type_info.type_short_name ^ "`")
                            ?span ()
                      | Some field ->
                          let substitution =
                            replacements type_info.type_params type_args
                          in
                          unify
                            (substitute_type substitution field.field_type)
                            value_type;
                          ( Ast.FieldAssign
                              (name, field_name, checked_value, span),
                            TUnit,
                            vars ))
                  | EnumType _ ->
                      fail ~code:"E_TYPE_FIELD_UNKNOWN"
                        ~message:
                          ("`" ^ type_info.type_short_name
                         ^ "` is an enum, not a record")
                        ?span ()))
          | TError ->
              ( Ast.FieldAssign (name, field_name, checked_value, span),
                TUnit,
                vars )
          | _ ->
              fail ~code:"E_TYPE_FIELD_UNKNOWN"
                ~message:"field assignment requires a mutable record" ?span ()))
  | Ast.NestedFieldAssign (name, field_path, value, span) -> (
      let value_type, checked_value =
        check_expression ctx vars
          value
      in
      match List.assoc_opt name vars with
      | None ->
          fail ~code:"E_TYPE_UNKNOWN"
            ~message:("cannot assign unknown variable `" ^ name ^ "`")
            ?span ()
      | Some (record_type, mutable_, _) -> (
          if not mutable_ then
            fail ~code:"E_MUTABILITY"
              ~message:
                ("variable `" ^ name ^ "` is immutable; declare `let mut`")
              ?span ();
          match prune record_type with
          | TError ->
              ( Ast.NestedFieldAssign (name, field_path, checked_value, span),
                TUnit,
                vars )
          | _ ->
              let rec field_type current_type remaining =
                match remaining with
                | [] -> current_type
                | field_name :: rest ->
                    let inner_type, _ =
                      Operators.check_field ctx current_type (Ast.Variable name)
                        field_name
                    in
                    field_type inner_type rest
              in
              let target_type = field_type record_type field_path in
              unify target_type value_type;
              ( Ast.NestedFieldAssign (name, field_path, checked_value, span),
                TUnit,
                vars )))
  | Ast.IndexAssign (name, index, value, span) -> (
      let index_type, checked_index =
        check_expression ctx vars
          index
      in
      unify TInt index_type;
      let value_type, checked_value =
        check_expression ctx vars
          value
      in
      match List.assoc_opt name vars with
      | None ->
          fail ~code:"E_TYPE_UNKNOWN"
            ~message:("cannot assign unknown variable `" ^ name ^ "`")
            ?span ()
      | Some (collection_type, mutable_, _) -> (
          if not mutable_ then
            fail ~code:"E_MUTABILITY"
              ~message:
                ("variable `" ^ name ^ "` is immutable; declare `let mut`")
              ?span ();
          match prune collection_type with
          | TList element_type ->
              unify element_type value_type;
              ( Ast.IndexAssign (name, checked_index, checked_value, span),
                TUnit,
                vars )
          | TError ->
              ( Ast.IndexAssign (name, checked_index, checked_value, span),
                TUnit,
                vars )
          | _ ->
              fail ~code:"E_TYPE_MISMATCH"
                ~message:"element assignment requires a mutable list" ?span ()))
  | Ast.Return (value, span) ->
      let checked_value =
        match value with
        | None ->
            unify ctx.function_info.func_return TUnit;
            None
        | Some expression ->
            let actual_type, checked_expression =
              check_expression ctx
                vars expression
            in
            unify actual_type ctx.function_info.func_return;
            Some checked_expression
      in
      (Ast.Return (checked_value, span), TUnit, vars)
  | Ast.If if_stmt ->
      let check_condition condition =
        let condition_type, checked_condition =
          check_expression ctx vars
            condition
        in
        unify TBool condition_type;
        checked_condition
      in
      let checked_condition = check_condition if_stmt.condition in
      let _, checked_then =
        check_block ctx vars
          if_stmt.then_body
      in
      let checked_elifs =
        List.map
          (fun (condition, body) ->
            let checked_condition = check_condition condition in
            let _, checked_body =
              check_block ctx vars
                body
            in
            (checked_condition, checked_body))
          if_stmt.elifs
      in
      let checked_else =
        match if_stmt.else_body with
        | None -> None
        | Some body ->
            let _, checked_body =
              check_block ctx vars
                body
            in
            Some checked_body
      in
      ( Ast.If
          {
            if_stmt with
            condition = checked_condition;
            then_body = checked_then;
            elifs = checked_elifs;
            else_body = checked_else;
          },
        TUnit,
        vars )
  | Ast.While (condition, body, span) ->
      let condition_type, checked_condition =
        check_expression ctx vars
          condition
      in
      unify TBool condition_type;
      let _, checked_body =
        check_block ctx vars body
      in
      (Ast.While (checked_condition, checked_body, span), TUnit, vars)
  | Ast.For (name, iterable, body, span) ->
      let iterable_type, checked_iterable =
        check_expression ctx vars
          iterable
      in
      let element_type =
        match prune iterable_type with
        | TList element -> element
        | TVar _ -> fresh_var ()
        | _ ->
            fail ~code:"E_TYPE_MISMATCH" ~message:"`for` requires list iterable"
              ()
      in
      let inner_vars = (name, (element_type, false, None)) :: vars in
      let _, checked_body =
        check_block ctx inner_vars
          body
      in
      (Ast.For (name, checked_iterable, checked_body, span), TUnit, vars)
  | Ast.With (capabilities, body, span) ->
      List.iter
        (fun (name, type_expr) ->
          let capability_type_name =
            match name with
            | "fs" -> "Fs"
            | "net" -> "Net"
            | "rng" -> "Rng"
            | "db" -> "Db"
            | "env" -> "Env"
            | "stdio" -> "Stdio"
            | "time" -> "Time"
            | "plugin" -> "Plugin"
            | "crypto" -> "Crypto"
            | "process" -> "Process"
            | "unsafe" -> "Unsafe"
            | "root_capability" -> "RootCapability"
            | _ ->
                fail ~code:"E_CAP_WITH_TYPE"
                  ~message:("unknown capability `" ^ name ^ "`")
                  ()
          in
          let _ = name in
          match type_expr with
          | Ast.Named actual when actual = capability_type_name -> ()
          | Ast.Named actual ->
              fail ~code:"E_CAP_WITH_TYPE"
                ~message:
                  ("capability `" ^ name ^ "` requires type `"
                 ^ capability_type_name ^ "`, got `" ^ actual ^ "`")
                ()
          | _ ->
              fail ~code:"E_CAP_WITH_TYPE" ~message:"invalid capability type" ())
        capabilities;
      let _, checked_body =
        check_block ctx vars body
      in
      (Ast.With (capabilities, checked_body, span), TUnit, vars)
  | Ast.Errdefer _ ->
      fail ~code:"E_TYPE_MISMATCH"
        ~message:"`errdefer` is only valid as a block statement" ()


let () =
  check_expression_cell :=
    (fun ctx vars expression -> check_expression ctx vars expression);
  checked_kind_dispatch_cell := checked_kind_dispatch;
  check_constructor_cell := check_constructor

let check_module_attribute module_attributes =
  check_unknown_attributes ~item_attributes:false module_attributes

let check_pattern = Patterns.check_pattern
let check_pattern_one = Patterns.check_pattern_one
let check_named_patterns = Patterns.check_named_patterns
let check_constructor_named_pattern = Patterns.check_constructor_named_pattern
let check_constructor_pattern = Patterns.check_constructor_pattern
let vector_exhaustive = Patterns.vector_exhaustive
let check_exhaustiveness_basic = Patterns.check_exhaustiveness_basic
let check_exhaustiveness = Patterns.check_exhaustiveness
let matching_literal = Patterns.matching_literal
let require_patterns = Patterns.require_patterns
let non_exhaustive = Patterns.non_exhaustive

let diagnostic_of_error error =
  Diagnostic.error ~code:error.code ~message:error.message ?span:error.span
    ~notes:error.notes ~hints:error.hints ()
