(* Statement, block, match and variable checking as a service functor
   over the inference context, following Check_patterns.Make /
   Check_operators.Make / Check_calls.Make / Check_closures.Make /
   Check_constructors.Make: the recursive expression checker and the
   sibling-functor services (constructor checking, function
   instantiation, recursive closures, field checking) are injected
   through the S module type and installed in the host module,
   breaking the last mutually recursive cluster inside check.ml
   without duplicating context plumbing. *)

module type S = sig
  val check_expression :
    Check_context.t ->
    Check_context.vars ->
    Ast.expression ->
    Check_types.ty * Ast.expression

  val check_constructor :
    Check_context.t ->
    Check_context.vars ->
    Check_patterns.constructor_info ->
    Ast.argument list ->
    Check_types.ty * Ast.expression

  val instantiate_function :
    Check_registry.function_info -> Check_registry.function_info

  val check_recursive_closure :
    Check_context.t ->
    Check_context.vars ->
    string ->
    Ast.closure_decl ->
    Check_types.ty * Ast.expression

  val check_field :
    Check_context.t ->
    Check_types.ty ->
    Ast.expression ->
    string ->
    Check_types.ty * Ast.expression
end

module Make (S : S) = struct
  open Check_registry
  open Check_resolve
  open Check_types

  (* Syntactic reference scans used by typed-borrow escape checking:
     a closure created inside a typed borrow region that references
     the borrowed variable must not escape the region. *)
  let rec check_variable (ctx : Check_context.t) vars name =
    match List.assoc_opt name vars with
    | Some (type_, _, _) ->
        Check_context.linear_use ctx name type_;
        (type_, Ast.Variable name)
    | None -> (
        match
          find_constructor ctx.module_name ctx.aliases ctx.registry name
        with
        | Some ctor -> S.check_constructor ctx vars ctor []
        | None -> (
            match find_value ctx.module_name ctx.aliases ctx.registry name with
            | Some value ->
                (value.value_type, Ast.Variable value.value_qualified_name)
            | None -> (
                match
                  find_function ctx.module_name ctx.aliases ctx.registry name
                with
                | Some original_func ->
                    check_call_exposure ctx.module_name name original_func;
                    (match original_func.func_extern with
                    | Some _ ->
                        fail ~code:"E_UNSAFE"
                          ~message:
                            ("extern function `" ^ name
                           ^ "` can only be called directly inside `with \
                              unsafe: Unsafe:`")
                          ()
                    | None -> ());
                    let func = S.instantiate_function original_func in
                    ( TFun
                        ( List.map
                            (fun param -> param.param_type)
                            func.func_params,
                          func.func_return ),
                      Ast.Variable original_func.func_qualified_name )
                | None ->
                    if name = "None" then
                      let element = fresh_var () in
                      (TOption element, Ast.Constructor "None")
                    else if name = "Some" || name = "Ok" || name = "Err" then
                      fail ~code:"E_TYPE_CONSTRUCTOR_ARITY"
                        ~message:
                          ("constructor `" ^ name ^ "` requires arguments")
                        ()
                    else if builtin_function name then check_builtin_value name
                    else
                      fail ~code:"E_TYPE_UNKNOWN"
                        ~message:("unknown name `" ^ name ^ "`")
                        ~hints:
                          [ "check spelling, scope, imports, and #[expose]" ]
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
            closure_type_params = [];
            closure_type_param_constraints = [];
            closure_type_param_constraint_args = [];
            closure_params = List.map (fun name -> (name, Ast.Unit, None)) names;
            closure_mutable_params = [];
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
    | "__secure_log" ->
        checked_closure [ TStr ] TUnit (fun args -> call name args)
    | "len" ->
        checked_closure
          [ TList (fresh_var ()) ]
          TInt
          (fun args -> call name args)
    | "to_str" ->
        checked_closure [ fresh_var () ] TStr (fun args -> call name args)
    | "to_int" -> checked_closure [ TStr ] TInt (fun args -> call name args)
    | "to_float" -> checked_closure [ TStr ] TFloat (fun args -> call name args)
    | "panic" ->
        checked_closure [ TStr ] (fresh_var ()) (fun args -> call name args)
    | "assert" -> checked_closure [ TBool ] TUnit (fun args -> call name args)
    | "spawn" ->
        checked_closure [ TFun ([], TUnit) ] TInt (fun args -> call name args)
    | "block_on" -> checked_closure [ TInt ] TUnit (fun args -> call name args)
    | "cancel" -> checked_closure [ TInt ] TUnit (fun args -> call name args)
    | "spawn_value" ->
        let element_type = fresh_var () in
        checked_closure
          [ TFun ([], element_type) ]
          (TNamed ("future", [ element_type ]))
          (fun args -> call name args)
    | "await" ->
        let element_type = fresh_var () in
        checked_closure
          [ TNamed ("future", [ element_type ]) ]
          element_type
          (fun args -> call name args)
    | "channel" ->
        checked_closure []
          (TNamed ("channel", [ fresh_var () ]))
          (fun args -> call name args)
    | "send" ->
        let element_type = fresh_var () in
        checked_closure
          [ TNamed ("channel", [ element_type ]); element_type ]
          TUnit
          (fun args -> call name args)
    | "recv" ->
        let element_type = fresh_var () in
        checked_closure
          [ TNamed ("channel", [ element_type ]) ]
          (TOption element_type)
          (fun args -> call name args)
    | "recv_blocking" ->
        let element_type = fresh_var () in
        checked_closure
          [ TNamed ("channel", [ element_type ]) ]
          (TOption element_type)
          (fun args -> call name args)
    | "close" ->
        checked_closure
          [ TNamed ("channel", [ fresh_var () ]) ]
          TUnit
          (fun args -> call name args)
    | "declassify" ->
        let value_type = fresh_var () in
        checked_closure [ value_type ] value_type (fun args -> call name args)
    | _ ->
        fail ~code:"E_TYPE_UNKNOWN"
          ~message:("unknown builtin `" ^ name ^ "`")
          ()

  and builtin_function = function
    | "__print" | "__secure_log" | "len" | "to_str" | "to_int" | "to_float"
    | "panic" | "assert" | "declassify" | "spawn" | "block_on" | "spawn_value"
    | "await" | "channel" | "send" | "recv" | "recv_blocking" | "close"
    | "cancel" ->
        true
    | _ -> false

  and check_match (ctx : Check_context.t) vars scrutinee (cases : Ast.case list)
      =
    let scrutinee_type, checked_scrutinee =
      S.check_expression ctx vars scrutinee
    in
    let scrutinee_labels, scrutinee_base =
      Check_types.labels_of_type scrutinee_type
    in
    let result_type = fresh_var () in
    let snapshot = Check_context.linear_snapshot ctx in
    let paths = ref [] in
    let checked_cases =
      List.map
        (fun (case : Ast.case) ->
          Check_context.linear_restore ctx snapshot;
          Check_context.linear_push_frame ctx;
          let pattern_vars, checked_pattern =
            Patterns.check_pattern ctx.module_name ctx.aliases ctx.registry
              scrutinee_base case.pattern
          in
          let pattern_vars =
            List.map
              (fun (pattern_name, (pattern_type, mutable_, source)) ->
                ( pattern_name,
                  ( Check_types.apply_join_labels scrutinee_labels pattern_type,
                    mutable_,
                    source ) ))
              pattern_vars
          in
          List.iter
            (fun (pattern_name, (pattern_type, _, _)) ->
              Check_context.linear_bind ctx pattern_name pattern_type;
              if Check_context.is_future_type pattern_type then
                Check_context.register_scope_future ctx pattern_name)
            pattern_vars;
          let case_vars = pattern_vars @ vars in
          let checked_guard =
            match case.guard with
            | None -> None
            | Some guard ->
                let guard_type, checked_guard =
                  S.check_expression ctx case_vars guard
                in
                unify TBool (Check_types.strip_labels guard_type);
                Some checked_guard
          in
          let body_type, checked_body = check_block ctx case_vars case.body in
          Check_context.linear_pop_frame ctx;
          paths := !(ctx.linear_frames) :: !paths;
          unify result_type body_type;
          {
            case with
            pattern = checked_pattern;
            guard = checked_guard;
            body = checked_body;
          })
        cases
    in
    Check_context.linear_join ctx !paths;
    Patterns.check_exhaustiveness ctx.registry (prune scrutinee_base)
      checked_cases;
    (prune result_type, Ast.Match (checked_scrutinee, checked_cases))

  and check_block (ctx : Check_context.t) vars statements =
    Check_context.linear_push_frame ctx;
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
            check_statement ctx vars statement
          in
          match checked_statement with
          | Ast.Expr _ -> (value_type, List.rev (checked_statement :: checked))
          | Ast.Return _ ->
              (* A block ending in `return` diverges: its type is a
                 fresh variable that unifies with any sibling arm
                 (match/if branches mixing values and returns). *)
              (fresh_var (), List.rev (checked_statement :: checked))
          | _ -> (TUnit, List.rev (checked_statement :: checked)))
      | statement :: rest ->
          let checked_statement, _, vars_for_rest =
            check_statement ctx vars statement
          in
          scan vars_for_rest rest (checked_statement :: checked)
    in
    let result = scan vars statements [] in
    Check_context.linear_pop_frame ctx;
    result

  and checked_function_alias (ctx : Check_context.t) vars expression =
    match expression with
    | Ast.Variable name -> (
        match List.assoc_opt name vars with
        | Some (_, _, source_function) -> source_function
        | None -> (
            match
              find_function ctx.module_name ctx.aliases ctx.registry name
            with
            | Some original_func -> Some original_func.func_qualified_name
            | None -> None))
    | _ -> None

  and check_statement (ctx : Check_context.t) vars statement =
    (* Anchor diagnostics at this statement instead of the whole
       function: statements carry spans, expressions do not yet. *)
    (match
       match statement with
       | Ast.Assign (_, value, span)
       | Ast.FieldAssign (_, _, value, span)
       | Ast.NestedFieldAssign (_, _, value, span) -> (
           match Ast.span_of_expression value with
           | Some _ as found -> found
           | None -> span)
       | Ast.IndexAssign (_, _, value, span) -> (
           match Ast.span_of_expression value with
           | Some _ as found -> found
           | None -> span)
       | Ast.Return (Some value, span) -> (
           match Ast.span_of_expression value with
           | Some _ as found -> found
           | None -> span)
       | Ast.Return (None, span) -> span
       | Ast.Let let_decl -> (
           match Ast.span_of_expression let_decl.let_value with
           | Some _ as found -> found
           | None -> let_decl.let_span)
       | Ast.If if_stmt -> if_stmt.if_span
       | Ast.While (condition, _, span) -> (
           match Ast.span_of_expression condition with
           | Some _ as found -> found
           | None -> span)
       | Ast.For (_, iterable, _, span) -> (
           match Ast.span_of_expression iterable with
           | Some _ as found -> found
           | None -> span)
       | Ast.With (_, _, span)
       | Ast.Borrow (_, _, _, _, span)
       | Ast.SpawnScope (_, span)
       | Ast.Select (_, span) ->
           span
       | Ast.Expr expression -> Ast.span_of_expression expression
       | Ast.Errdefer _ | Ast.Break | Ast.Continue -> None
     with
    | Some span -> Check_session.current_span := Some span
    | None -> ());
    match statement with
    | Ast.Expr expression ->
        let expression_type, checked_expression =
          S.check_expression ctx vars expression
        in
        (Ast.Expr checked_expression, expression_type, vars)
    | Ast.Let let_decl when let_decl.let_recursive -> (
        if let_decl.let_mutable then
          fail ~code:"E_MUTABILITY" ~message:"`let rec mut` is not supported" ();
        match let_decl.let_value with
        | Ast.Closure closure ->
            let inferred_type, checked_value =
              S.check_recursive_closure ctx vars let_decl.let_name closure
            in
            let declared_type =
              match let_decl.let_type with
              | None -> inferred_type
              | Some type_expr ->
                  check_type_known_with_params ctx.module_name ctx.aliases
                    ctx.registry
                    (func_type_param_names ctx.function_info)
                    type_expr;
                  let type_param_env = func_type_param_env ctx.function_info in
                  let type_ =
                    type_of_with_params ctx.module_name ctx.aliases ctx.registry
                      type_param_env type_expr
                  in
                  let inferred_type =
                    Check_context.coerce_lifetime_types
                      ctx.function_info.func_lifetime_bounds inferred_type type_
                  in
                  Check_context.check_lifetime_types
                    ctx.function_info.func_lifetime_bounds inferred_type type_;
                  unify type_ inferred_type;
                  type_
            in
            let checked_decl = { let_decl with let_value = checked_value } in
            Check_context.linear_bind ctx let_decl.let_name declared_type;
            if Check_context.is_future_type declared_type then
              Check_context.register_scope_future ctx let_decl.let_name;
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
          else checked_function_alias ctx vars let_decl.let_value
        in
        let inferred_type, checked_value =
          S.check_expression ctx vars let_decl.let_value
        in
        let declared_type =
          match let_decl.let_type with
          | None -> inferred_type
          | Some type_expr -> (
              check_type_known_with_params ctx.module_name ctx.aliases
                ctx.registry
                (func_type_param_names ctx.function_info)
                type_expr;
              let type_param_env = func_type_param_env ctx.function_info in
              let type_ =
                type_of_with_params ctx.module_name ctx.aliases ctx.registry
                  type_param_env type_expr
              in
              let inferred_type =
                Check_context.coerce_lifetime_types
                  ctx.function_info.func_lifetime_bounds inferred_type type_
              in
              Check_context.check_lifetime_types
                ctx.function_info.func_lifetime_bounds inferred_type type_;
              unify type_ inferred_type;
              match prune inferred_type with
              | TFunNamed _ -> prune inferred_type
              | _ -> type_)
        in
        let checked_decl = { let_decl with let_value = checked_value } in
        Check_context.linear_bind ctx let_decl.let_name declared_type;
        if Check_context.is_future_type declared_type then
          Check_context.register_scope_future ctx let_decl.let_name;
        let vars_for_rest =
          ( let_decl.let_name,
            (prune declared_type, let_decl.let_mutable, source_function) )
          :: vars
        in
        Check_context.register_ref_origin ctx let_decl.let_name checked_value;
        (Ast.Let checked_decl, TUnit, vars_for_rest)
    | Ast.Assign (name, value, span) -> (
        let value_type, checked_value = S.check_expression ctx vars value in
        Check_context.check_no_typed_borrow_escape ctx checked_value ?span ();
        match List.assoc_opt name vars with
        | None ->
            fail ~code:"E_TYPE_UNKNOWN"
              ~message:("cannot assign unknown variable `" ^ name ^ "`")
              ?span ()
        | Some (target_type, mutable_, _) ->
            if (not mutable_) && not (Check_context.is_mut_borrowed ctx name)
            then
              fail ~code:"E_MUTABILITY"
                ~message:
                  ("variable `" ^ name ^ "` is immutable; declare `let mut`")
                ?span ();
            let value_type =
              Check_context.coerce_lifetime_types
                ctx.function_info.func_lifetime_bounds value_type target_type
            in
            Check_context.check_lifetime_types
              ctx.function_info.func_lifetime_bounds value_type target_type;
            unify target_type value_type;
            Check_context.linear_assign ctx name target_type;
            Check_context.register_ref_origin ctx name checked_value;
            if Check_context.is_future_type target_type then
              Check_context.register_scope_future ctx name;
            (Ast.Assign (name, checked_value, span), TUnit, vars))
    | Ast.FieldAssign (name, field_name, value, span) -> (
        let value_type, checked_value = S.check_expression ctx vars value in
        Check_context.check_no_typed_borrow_escape ctx checked_value ?span ();
        match List.assoc_opt name vars with
        | None ->
            fail ~code:"E_TYPE_UNKNOWN"
              ~message:("cannot assign unknown variable `" ^ name ^ "`")
              ?span ()
        | Some (record_type, mutable_, _) -> (
            if
              (not mutable_)
              && (not (Check_context.is_mut_borrowed ctx name))
              && not
                   (match prune record_type with
                   | TNamed (type_name, _) ->
                       String.ends_with ~suffix:" mut" type_name
                   | _ -> false)
            then
              fail ~code:"E_MUTABILITY"
                ~message:
                  ("variable `" ^ name ^ "` is immutable; declare `let mut`")
                ?span ();
            match prune record_type with
            | TNamed (type_name, [ inner ])
              when String.starts_with ~prefix:"&" type_name ->
                if not (String.ends_with ~suffix:" mut" type_name) then
                  fail ~code:"E_MUTABILITY"
                    ~message:"cannot assign through a shared reference" ?span ();
                let field_type, _ =
                  S.check_field ctx inner (Ast.Variable name) field_name
                in
                unify field_type value_type;
                ( Ast.Expr
                    (Ast.Call
                       ( Ast.Variable "__set_field",
                         [
                           { Ast.name = None; Ast.value = Ast.Variable name };
                           {
                             Ast.name = None;
                             Ast.value =
                               Ast.Literal (Ast.StringLiteral field_name);
                           };
                           { Ast.name = None; Ast.value = checked_value };
                         ] )),
                  TUnit,
                  vars )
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
                  ~message:"field assignment requires a mutable record" ?span ()
            ))
    | Ast.NestedFieldAssign (name, field_path, value, span) -> (
        let value_type, checked_value = S.check_expression ctx vars value in
        Check_context.check_no_typed_borrow_escape ctx checked_value ?span ();
        match List.assoc_opt name vars with
        | None ->
            fail ~code:"E_TYPE_UNKNOWN"
              ~message:("cannot assign unknown variable `" ^ name ^ "`")
              ?span ()
        | Some (record_type, mutable_, _) -> (
            if (not mutable_) && not (Check_context.is_mut_borrowed ctx name)
            then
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
                        S.check_field ctx current_type (Ast.Variable name)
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
        let index_type, checked_index = S.check_expression ctx vars index in
        let value_type, checked_value = S.check_expression ctx vars value in
        Check_context.check_no_typed_borrow_escape ctx checked_value ?span ();
        match List.assoc_opt name vars with
        | None ->
            fail ~code:"E_TYPE_UNKNOWN"
              ~message:("cannot assign unknown variable `" ^ name ^ "`")
              ?span ()
        | Some (collection_type, mutable_, _) -> (
            if
              (not mutable_)
              && (not (Check_context.is_mut_borrowed ctx name))
              && not
                   (match prune collection_type with
                   | TNamed (type_name, _) ->
                       String.ends_with ~suffix:" mut" type_name
                   | _ -> false)
            then
              fail ~code:"E_MUTABILITY"
                ~message:
                  ("variable `" ^ name ^ "` is immutable; declare `let mut`")
                ?span ();
            match prune collection_type with
            | TNamed (type_name, [ inner ])
              when String.starts_with ~prefix:"&" type_name ->
                if not (String.ends_with ~suffix:" mut" type_name) then
                  fail ~code:"E_MUTABILITY"
                    ~message:"cannot assign through a shared reference" ?span ();
                (match prune inner with
                | TList element_type ->
                    unify TInt index_type;
                    unify element_type value_type
                | TNamed ("array", [ element_type ]) ->
                    unify TInt index_type;
                    unify element_type value_type
                | TNamed ("map", [ key_type; value_element_type ]) ->
                    unify key_type index_type;
                    unify value_element_type value_type
                | _ ->
                    fail ~code:"E_TYPE_MISMATCH"
                      ~message:
                        "index assignment through a reference requires a \
                         mutable list, array, or map"
                      ?span ());
                ( Ast.Expr
                    (Ast.Call
                       ( Ast.Variable "__set_index",
                         [
                           { Ast.name = None; Ast.value = Ast.Variable name };
                           { Ast.name = None; Ast.value = checked_index };
                           { Ast.name = None; Ast.value = checked_value };
                         ] )),
                  TUnit,
                  vars )
            | TList element_type ->
                unify TInt index_type;
                unify element_type value_type;
                ( Ast.IndexAssign (name, checked_index, checked_value, span),
                  TUnit,
                  vars )
            | TNamed ("array", [ element_type ]) ->
                unify TInt index_type;
                unify element_type value_type;
                ( Ast.IndexAssign (name, checked_index, checked_value, span),
                  TUnit,
                  vars )
            | TNamed ("map", [ key_type; value_element_type ]) ->
                unify key_type index_type;
                unify value_element_type value_type;
                ( Ast.IndexAssign (name, checked_index, checked_value, span),
                  TUnit,
                  vars )
            | TError ->
                ( Ast.IndexAssign (name, checked_index, checked_value, span),
                  TUnit,
                  vars )
            | _ ->
                fail ~code:"E_TYPE_MISMATCH"
                  ~message:
                    "element assignment requires a mutable list, array, or map"
                  ?span ()))
    | Ast.Return (value, span) ->
        if !(ctx.spawn_scopes) <> [] then
          fail ~code:"E_ASYNC"
            ~message:"return inside spawn_scope is not supported" ?span ();
        let checked_value =
          match value with
          | None ->
              unify ctx.function_info.func_return TUnit;
              None
          | Some expression ->
              let actual_type, checked_expression =
                S.check_expression ctx vars expression
              in
              let actual_type =
                Check_context.coerce_lifetime_types
                  ctx.function_info.func_lifetime_bounds actual_type
                  ctx.function_info.func_return
              in
              Check_context.check_lifetime_types
                ctx.function_info.func_lifetime_bounds actual_type
                ctx.function_info.func_return;
              unify actual_type ctx.function_info.func_return;
              if
                Check_context.type_contains_undeclared_ref
                  ctx.function_info.func_lifetime_params actual_type
              then
                fail ~code:"E_BORROW"
                  ~message:"returned reference outlives its declared lifetime"
                  ?span ();
              Check_context.check_no_typed_borrow_escape ctx checked_expression
                ?span ();
              Some checked_expression
        in
        (Ast.Return (checked_value, span), TUnit, vars)
    | Ast.If if_stmt ->
        let check_condition condition =
          let condition_type, checked_condition =
            S.check_expression ctx vars condition
          in
          unify TBool condition_type;
          checked_condition
        in
        let checked_condition = check_condition if_stmt.condition in
        let snapshot = Check_context.linear_snapshot ctx in
        let paths = ref [] in
        let run_branch body =
          Check_context.linear_restore ctx snapshot;
          let _, checked_body = check_block ctx vars body in
          paths := !(ctx.linear_frames) :: !paths;
          checked_body
        in
        let checked_then = run_branch if_stmt.then_body in
        let checked_elifs =
          List.map
            (fun (condition, body) ->
              Check_context.linear_restore ctx snapshot;
              let checked_condition = check_condition condition in
              let _, checked_body = check_block ctx vars body in
              paths := !(ctx.linear_frames) :: !paths;
              (checked_condition, checked_body))
            if_stmt.elifs
        in
        let checked_else =
          match if_stmt.else_body with
          | None ->
              paths := snapshot :: !paths;
              None
          | Some body -> Some (run_branch body)
        in
        Check_context.linear_join ctx !paths;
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
    | Ast.Break ->
        if not ctx.in_loop then
          fail ~code:"E_LOOP" ~message:"`break` outside a loop" ();
        (Ast.Break, TUnit, vars)
    | Ast.Continue ->
        if not ctx.in_loop then
          fail ~code:"E_LOOP" ~message:"`continue` outside a loop" ();
        (Ast.Continue, TUnit, vars)
    | Ast.While (condition, body, span) ->
        let loop_ctx = { ctx with in_loop = true } in
        let condition_type, checked_condition =
          S.check_expression loop_ctx vars condition
        in
        unify TBool condition_type;
        let _, checked_body = check_block loop_ctx vars body in
        (Ast.While (checked_condition, checked_body, span), TUnit, vars)
    | Ast.For (name, iterable, body, span) ->
        let iterable_type, checked_iterable =
          S.check_expression ctx vars iterable
        in
        let element_type =
          match prune iterable_type with
          | TList element -> element
          | TNamed ("array", [ element ]) | TNamed ("set", [ element ]) ->
              element
          | TNamed ("map", [ key; _ ]) -> key
          | TVar _ -> fresh_var ()
          | _ ->
              fail ~code:"E_TYPE_MISMATCH"
                ~message:"`for` requires list, array, set, or map iterable" ()
        in
        let inner_vars = (name, (element_type, false, None)) :: vars in
        let _, checked_body =
          check_block { ctx with in_loop = true } inner_vars body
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
                fail ~code:"E_CAP_WITH_TYPE" ~message:"invalid capability type"
                  ())
          capabilities;
        let ctx =
          if List.exists (fun (name, _) -> name = "unsafe") capabilities then
            { ctx with unsafe_depth = ctx.unsafe_depth + 1 }
          else ctx
        in
        let _, checked_body = check_block ctx vars body in
        (Ast.With (capabilities, checked_body, span), TUnit, vars)
    | Ast.Borrow (name, mutable_, region, body, span) -> (
        match List.assoc_opt name vars with
        | None ->
            fail ~code:"E_LINEAR"
              ~message:("cannot borrow unknown variable `" ^ name ^ "`")
              ?span ()
        | Some _ ->
            (match region with
            | Some region_name when String.starts_with ~prefix:"'" region_name
              ->
                if
                  not
                    (List.mem region_name ctx.function_info.func_lifetime_params)
                then
                  fail ~code:"E_BORROW"
                    ~message:
                      ("unknown lifetime `" ^ region_name
                     ^ "` (not declared in the enclosing function)")
                    ?span ()
            | _ -> ());
            (match Check_context.linear_binding_count ctx name with
            | Some 1 ->
                fail ~code:"E_LINEAR"
                  ~message:
                    ("cannot borrow linear value `" ^ name
                   ^ "` after it was moved")
                  ?span ()
            | Some count when count < 0 ->
                fail ~code:"E_LINEAR"
                  ~message:
                    ("cannot borrow linear value `" ^ name
                   ^ "` moved on some paths only")
                  ?span ()
            | _ -> ());
            let mode =
              if mutable_ then Check_context.Mut else Check_context.Shared
            in
            if mutable_ && Check_context.innermost_borrow_mode ctx name <> None
            then
              fail ~code:"E_LINEAR"
                ~message:
                  ("linear value `" ^ name
                 ^ "` is already borrowed; cannot mutably borrow it again")
                ?span ();
            (match region with
            | Some region_name
              when List.exists
                     (fun (_, _, active) -> active = Some region_name)
                     ctx.borrows ->
                fail ~code:"E_LINEAR"
                  ~message:("duplicate borrow region name `" ^ region_name ^ "`")
                  ?span ()
            | _ -> ());
            let ctx =
              { ctx with borrows = (name, mode, region) :: ctx.borrows }
            in
            let _, checked_body = check_block ctx vars body in
            ( Ast.Borrow (name, mutable_, region, checked_body, span),
              TUnit,
              vars ))
    | Ast.SpawnScope (body, span) ->
        let outer_scopes = !(ctx.spawn_scopes) in
        ctx.spawn_scopes := [] :: outer_scopes;
        let _, checked_body =
          check_block { ctx with in_loop = false } vars body
        in
        let unawaited =
          match !(ctx.spawn_scopes) with [] -> [] | scope :: _ -> scope
        in
        ctx.spawn_scopes := outer_scopes;
        (match unawaited with
        | [] -> ()
        | name :: _ ->
            fail ~code:"E_ASYNC"
              ~message:
                ("future `" ^ name
               ^ "` created inside spawn_scope was not awaited before scope \
                  exit")
              ?span ());
        (Ast.SpawnScope (checked_body, span), TUnit, vars)
    | Ast.Select (cases, span) ->
        if
          List.length
            (List.filter
               (fun (case : Ast.select_case) ->
                 case.Ast.select_kind = Ast.DefaultCase)
               cases)
          > 1
        then
          fail ~code:"E_ASYNC" ~message:"select allows at most one default case"
            ?span ();
        let checked_cases =
          List.map
            (fun (case : Ast.select_case) ->
              Check_context.linear_push_frame ctx;
              let case_vars, checked_expr =
                match
                  ( case.Ast.select_kind,
                    case.Ast.select_name,
                    case.Ast.select_expr )
                with
                | Ast.DefaultCase, _, _ -> (vars, None)
                | Ast.RecvCase, Some binding, Some expr ->
                    let expr_type, checked = S.check_expression ctx vars expr in
                    (match checked with
                    | Ast.Variable _ -> ()
                    | _ ->
                        fail ~code:"E_ASYNC"
                          ~message:
                            "select recv cases require a channel variable" ?span
                          ());
                    let element_type = fresh_var () in
                    unify expr_type (TNamed ("channel", [ element_type ]));
                    Check_context.linear_bind ctx binding element_type;
                    if Check_context.is_future_type element_type then
                      Check_context.register_scope_future ctx binding;
                    ( (binding, (element_type, false, None)) :: vars,
                      Some checked )
                | Ast.ReadableCase, Some binding, Some expr ->
                    let expr_type, checked = S.check_expression ctx vars expr in
                    (match checked with
                    | Ast.Variable _ -> ()
                    | _ ->
                        fail ~code:"E_ASYNC"
                          ~message:
                            "select readable cases require a socket variable"
                          ?span ());
                    let socket_type = TNamed ("std_net_socket::Socket", []) in
                    unify expr_type socket_type;
                    Check_context.linear_bind ctx binding socket_type;
                    ((binding, (socket_type, false, None)) :: vars, Some checked)
                | Ast.AwaitCase, Some binding, Some expr ->
                    let expr_type, checked = S.check_expression ctx vars expr in
                    (match checked with
                    | Ast.Variable _ -> ()
                    | _ ->
                        fail ~code:"E_ASYNC"
                          ~message:
                            "select await cases require a future variable" ?span
                          ());
                    let element_type =
                      match prune expr_type with
                      | TNamed ("future", [ element ]) -> element
                      | _ ->
                          fail ~code:"E_ASYNC"
                            ~message:"select await case requires a future" ?span
                            ()
                    in
                    (match checked with
                    | Ast.Variable source ->
                        Check_context.mark_future_awaited ctx source
                    | _ -> ());
                    Check_context.linear_bind ctx binding element_type;
                    ( (binding, (element_type, false, None)) :: vars,
                      Some checked )
                | _, _, _ ->
                    fail ~code:"E_ASYNC" ~message:"malformed select case" ?span
                      ()
              in
              let _, checked_body =
                check_block
                  { ctx with in_loop = false }
                  case_vars case.Ast.select_body
              in
              Check_context.linear_pop_frame ctx;
              {
                case with
                Ast.select_expr = checked_expr;
                Ast.select_body = checked_body;
              })
            cases
        in
        (Ast.Select (checked_cases, span), TUnit, vars)
    | Ast.Errdefer _ ->
        fail ~code:"E_TYPE_MISMATCH"
          ~message:"`errdefer` is only valid as a block statement" ()
end
