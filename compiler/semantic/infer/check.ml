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

let check_block_cell :
    (Check_context.t ->
     Check_context.vars ->
     Ast.statement list ->
     Check_types.ty * Ast.statement list)
    ref =
  ref (fun _ _ _ -> failwith "closures service not installed")

module Calls = Check_calls.Make (struct
  let check_expression ctx vars expression =
    !check_expression_cell ctx vars expression

  let checked_kind_dispatch ctx type_ kind method_name checked_args result_type =
    !checked_kind_dispatch_cell ctx type_ kind method_name checked_args
      result_type

  let check_constructor ctx vars ctor arguments =
    !check_constructor_cell ctx vars ctor arguments
end)

module Closures = Check_closures.Make (struct
  let check_expression ctx vars expression =
    !check_expression_cell ctx vars expression

  let check_block ctx vars statements =
    !check_block_cell ctx vars statements
end)

module Constructors = Check_constructors.Make (struct
  let check_expression ctx vars expression =
    !check_expression_cell ctx vars expression

  let check_arity_count name expected actual =
    Calls.check_arity_count name expected actual
end)

module Statements = Check_statements.Make (struct
  let check_expression ctx vars expression =
    !check_expression_cell ctx vars expression

  let check_constructor ctx vars ctor arguments =
    Constructors.check_constructor ctx vars ctor arguments

  let instantiate_function func =
    Calls.instantiate_function func

  let check_recursive_closure ctx vars name closure =
    Closures.check_recursive_closure ctx vars name closure

  let check_field ctx record_type checked_record field_name =
    Operators.check_field ctx record_type checked_record field_name
end)

let check_block = Statements.check_block

(* Map keys and set elements must satisfy `Eq` (no functions or exn).
   A still-undetermined fresh variable defers to surrounding
   unification, mirroring named-type constraint checking. *)
let require_eq_able (ctx : Check_context.t) what type_ =
  match prune type_ with
  | TVar var when var.name = "_" -> ()
  | TVar var ->
      check_type_satisfies_with_args ctx.registry ctx.function_info
        var.name "Eq" [] type_
  | _ ->
      check_type_satisfies_with_args ctx.registry ctx.function_info what
        "Eq" [] type_

let rec check_expression (ctx : Check_context.t) vars
    expression =
  (* Anchor diagnostics at this subexpression when the parser
     recorded a span for it (outermost-node spans registered by
     statements are the fallback when lookup misses). *)
  (match Ast.span_of_expression expression with
   | Some span -> Check_session.current_span := Some span
   | None -> ());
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
      Statements.check_variable ctx vars name
  | Ast.Constructor name ->
      check_expression ctx vars
        (Ast.Variable name)
  | Ast.ConstructorValue name when name = "None" ->
      Statements.check_variable ctx vars name
  | Ast.ConstructorValue name ->
      Constructors.check_constructor_value ctx name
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
  | Ast.ArrayLiteral items ->
      let element_type = fresh_var () in
      let checked_items =
        List.map
          (fun item ->
            let item_type, checked_item =
              check_expression ctx vars item
            in
            unify element_type item_type;
            checked_item)
          items
      in
      ( TNamed ("array", [ prune element_type ]),
        Ast.ArrayLiteral checked_items )
  | Ast.SetLiteral items ->
      let element_type = fresh_var () in
      let checked_items =
        List.map
          (fun item ->
            let item_type, checked_item =
              check_expression ctx vars item
            in
            unify element_type item_type;
            checked_item)
          items
      in
      require_eq_able ctx "T" element_type;
      (TNamed ("set", [ prune element_type ]), Ast.SetLiteral checked_items)
  | Ast.MapLiteral entries ->
      let key_type = fresh_var () in
      let value_type = fresh_var () in
      let checked_entries =
        List.map
          (fun (key, value) ->
            let key_actual, checked_key =
              check_expression ctx vars key
            in
            unify key_type key_actual;
            let value_actual, checked_value =
              check_expression ctx vars value
            in
            unify value_type value_actual;
            (checked_key, checked_value))
          entries
      in
      require_eq_able ctx "K" key_type;
      ( TNamed ("map", [ prune key_type; prune value_type ]),
        Ast.MapLiteral checked_entries )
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
      Closures.check_closure ctx vars
        closure
  | Ast.Field (record, field_name) -> (
      match
        Constructors.module_field_target ctx vars record field_name
      with
      | Some name ->
          check_expression ctx vars
            (Ast.Variable name)
      | None -> (
          match
            Constructors.module_constructor_target ctx vars record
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
      let condition_labels, condition_base =
        Check_types.labels_of_type condition_type
      in
      unify TBool condition_base;
      let snapshot = Check_context.linear_snapshot ctx in
      let then_type, checked_then =
        check_expression ctx vars
          then_value
      in
      let then_frames = !(ctx.linear_frames) in
      Check_context.linear_restore ctx snapshot;
      let else_type, checked_else =
        check_expression ctx vars
          else_value
      in
      Check_context.linear_join ctx
        [ then_frames; !(ctx.linear_frames) ];
      unify then_type else_type;
      let result_labels, result_base =
        Check_types.labels_of_type (prune then_type)
      in
      ( Check_types.wrap_labels
          (Check_types.join_label_sets condition_labels result_labels)
          result_base,
        Ast.Conditional (checked_condition, checked_then, checked_else) )
  | Ast.Propagate operand ->
      (* `operand?` desugars in the checker (types are known here):
         peek at the operand type under a snapshot of the mutable
         checker state, restore it, then check the equivalent
         match whose failure arm returns from the enclosing
         function (`return None` for option, `return Err(e)` for
         result). A function whose return type does not match the
         propagated type is rejected by the ordinary return
         checking inside the match arm. *)
      let linear_snapshot = Check_context.linear_snapshot ctx in
      let pending_snapshot = !(ctx.pending_serializable) in
      let spawn_snapshot = !(ctx.spawn_scopes) in
      let operand_type, _checked_operand =
        check_expression ctx vars operand
      in
      Check_context.linear_restore ctx linear_snapshot;
      ctx.pending_serializable := pending_snapshot;
      ctx.spawn_scopes := spawn_snapshot;
      let _labels, operand_base = Check_types.labels_of_type operand_type in
      let value_var = "__propagate_value" in
      let value_pattern =
        Ast.ConstructorPattern ("Some", [ Ast.VariablePattern value_var ])
      in
      let ok_case =
        {
          Ast.pattern = value_pattern;
          guard = None;
          body = [ Ast.Expr (Ast.Variable value_var) ];
          span = None;
        }
      in
      let fail_case =
        match prune operand_base with
        | TOption _ ->
            {
              Ast.pattern = Ast.ConstructorPattern ("None", []);
              guard = None;
              body =
                [ Ast.Return (Some (Ast.ConstructorValue "None"), None) ];
              span = None;
            }
        | TResult _ ->
            let error_var = "__propagate_error" in
            {
              Ast.pattern =
                Ast.ConstructorPattern
                  ("Err", [ Ast.VariablePattern error_var ]);
              guard = None;
              body =
                [
                  Ast.Return
                    ( Some
                        (Ast.Call
                           ( Ast.Constructor "Err",
                             [
                               {
                                 Ast.name = None;
                                 Ast.value = Ast.Variable error_var;
                               };
                             ] )),
                      None );
                ];
              span = None;
            }
        | _ ->
            fail ~code:"E_TYPE_MISMATCH"
              ~message:
                ("`?` requires option or result operand, got "
                 ^ type_name operand_base)
              ()
      in
      (* The Ok pattern constructor differs for result: rebuild the
         success arm with `Ok` when the operand is a result. *)
      let ok_case =
        match prune operand_base with
        | TResult _ ->
            {
              ok_case with
              Ast.pattern =
                Ast.ConstructorPattern
                  ("Ok", [ Ast.VariablePattern value_var ]);
            }
        | _ -> ok_case
      in
      Statements.check_match ctx vars operand [ ok_case; fail_case ]
  | Ast.Match (scrutinee, cases) ->
      Statements.check_match ctx vars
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
      let snapshot = Check_context.linear_snapshot ctx in
      let body_type, checked_body =
        check_block ctx vars body
      in
      let body_frames = !(ctx.linear_frames) in
      let body_produces_value =
        match List.rev body with Ast.Expr _ :: _ -> true | _ -> false
      in
      if body_produces_value then unify result_type body_type;
      (* Cases may run after a partially executed body: start them
         from the join of the entry and body-exit states. *)
      Check_context.linear_join ctx [ body_frames; snapshot ];
      let case_start = !(ctx.linear_frames) in
      let paths = ref [ body_frames ] in
      let checked_cases =
        List.map
          (fun (case : Ast.case) ->
            Check_context.linear_restore ctx case_start;
            Check_context.linear_push_frame ctx;
            let pattern_vars, checked_pattern =
              Patterns.check_pattern ctx.module_name ctx.aliases ctx.registry
                exception_type case.pattern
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
                    check_expression ctx case_vars guard
                  in
                  unify TBool (Check_types.strip_labels guard_type);
                  Some checked_guard
            in
            let body_type, checked_case_body =
              check_block ctx
                case_vars case.body
            in
            Check_context.linear_pop_frame ctx;
            paths := !(ctx.linear_frames) :: !paths;
            unify result_type body_type;
            {
              case with
              pattern = checked_pattern;
              guard = checked_guard;
              body = checked_case_body;
            })
          cases
      in
      Check_context.linear_join ctx !paths;
      (prune result_type, Ast.Try (checked_body, checked_cases))
  | Ast.TryFinally (body, cases, finalizer) ->
      let no_break_ctx = { ctx with in_loop = false } in
      let result_type, checked_try =
        check_expression no_break_ctx vars
          (Ast.Try (body, cases))
      in
      let checked_body, checked_cases =
        match checked_try with
        | Ast.Try (checked_body, checked_cases) -> (checked_body, checked_cases)
        | _ -> assert false
      in
      let _, checked_finalizer =
        check_block no_break_ctx vars
          finalizer
      in
      ( prune result_type,
        Ast.TryFinally (checked_body, checked_cases, checked_finalizer) )
  | Ast.FString parts ->
      let fstring_labels = ref [] in
      let checked_parts =
        List.map
          (fun part ->
            match part with
            | Ast.FLiteral text -> Ast.FLiteral text
            | Ast.FExpression expression ->
                let part_type, checked_expression =
                  check_expression ctx vars expression
                in
                let part_labels, _ =
                  Check_types.labels_of_type part_type
                in
                fstring_labels :=
                  Check_types.join_label_sets !fstring_labels part_labels;
                Ast.FExpression checked_expression)
          parts
      in
      (Check_types.wrap_labels !fstring_labels TStr, Ast.FString checked_parts)
  | Ast.Index (collection, index) ->
      Operators.check_index ctx vars
        collection index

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


let () =
  check_expression_cell :=
    (fun ctx vars expression -> check_expression ctx vars expression);
  checked_kind_dispatch_cell := checked_kind_dispatch;
  check_constructor_cell := Constructors.check_constructor;
  check_block_cell := check_block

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
