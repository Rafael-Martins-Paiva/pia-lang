open Mir_types

let rec pattern_bound_names = function
  | Ast.AnyPattern | Ast.LiteralPattern _ -> []
  | Ast.VariablePattern name | Ast.RestPattern name -> [ name ]
  | Ast.ConstructorPattern (_, nested) ->
      List.concat_map pattern_bound_names nested
  | Ast.ConstructorNamedPattern (_, named) ->
      List.concat_map (fun (_, pattern) -> pattern_bound_names pattern) named
  | Ast.TuplePattern nested | Ast.ListPattern nested ->
      List.concat_map pattern_bound_names nested
  | Ast.OrPattern (left, right) ->
      pattern_bound_names left @ pattern_bound_names right

let rec free_expression bound (expression : mir_expression) =
  let uses name = if List.mem name bound then [] else [ name ] in
  match expression.node with
  | Literal _ | Constructor _ | ConstructorValue _ -> []
  | Variable name -> uses name
  | List items | Tuple items | SetLiteral items | ArrayLiteral items ->
      List.concat_map (free_expression bound) items
  | MapLiteral entries ->
      List.concat_map
        (fun (k, v) ->
          free_expression bound k @ free_expression bound v)
        entries
  | Call (callee, arguments) | CallIndirect (callee, arguments) ->
      free_expression bound callee
      @ List.concat_map
          (fun argument -> free_expression bound argument.value)
          arguments
  | Closure closure -> free_closure_at bound closure
  | Field (record, _) -> free_expression bound record
  | Binary (_, left, right) ->
      free_expression bound left @ free_expression bound right
  | Unary (_, operand) -> free_expression bound operand
  | Conditional (condition, then_value, else_value) ->
      free_expression bound condition
      @ free_expression bound then_value
      @ free_expression bound else_value
  | Match (scrutinee, cases) ->
      free_expression bound scrutinee @ List.concat_map (free_case bound) cases
  | Raise value -> free_expression bound value
  | Try (body, cases) ->
      free_block bound body @ List.concat_map (free_case bound) cases
  | TryFinally (body, cases, finalizer) ->
      free_block bound body
      @ List.concat_map (free_case bound) cases
      @ free_block bound finalizer
  | FString parts ->
      List.concat_map
        (fun part ->
          match part with
          | FLiteral _ -> []
          | FExpression expression -> free_expression bound expression)
        parts
  | Index (collection, index) ->
      free_expression bound collection @ free_expression bound index

and free_closure_at bound (closure : mir_closure_decl) =
  let param_names =
    List.map (fun (name, _, _) -> name) closure.closure_params
  in
  let defaults_free =
    List.concat_map
      (fun (_, _, default) ->
        match default with
        | None -> []
        | Some expression -> free_expression bound expression)
      closure.closure_params
  in
  defaults_free @ free_block (param_names @ bound) closure.closure_body

and free_case bound (case : mir_case) =
  let case_bound = pattern_bound_names case.pattern @ bound in
  (match case.guard with
  | None -> []
  | Some guard -> free_expression case_bound guard)
  @ free_block case_bound case.body

and free_statement bound = function
  | Expr expression -> (free_expression bound expression, bound)
  | Let let_decl ->
      let rhs_bound =
        if let_decl.let_recursive then let_decl.let_name :: bound else bound
      in
      (free_expression rhs_bound let_decl.let_value, let_decl.let_name :: bound)
  | Assign (name, value, _) ->
      ( (if List.mem name bound then [] else [ name ])
        @ free_expression bound value,
        bound )
  | FieldAssign (name, _, value, _) | NestedFieldAssign (name, _, value, _) ->
      ( (if List.mem name bound then [] else [ name ])
        @ free_expression bound value,
        bound )
  | IndexAssign (name, index, value, _) ->
      ( (if List.mem name bound then [] else [ name ])
        @ free_expression bound index
        @ free_expression bound value,
        bound )
  | Return (value, _) ->
      ( (match value with
        | None -> []
        | Some value -> free_expression bound value),
        bound )
  | If if_stmt ->
      ( (free_expression bound if_stmt.condition
        @ free_block bound if_stmt.then_body
        @ List.concat_map
            (fun (condition, body) ->
              free_expression bound condition @ free_block bound body)
            if_stmt.elifs
        @
        match if_stmt.else_body with
        | None -> []
        | Some body -> free_block bound body),
        bound )
  | While (condition, body, _) ->
      (free_expression bound condition @ free_block bound body, bound)
  | For (name, collection, body, _) ->
      (free_expression bound collection @ free_block (name :: bound) body, bound)
  | With (_, body, _) -> (free_block bound body, bound)
  | Borrow (name, _, _, body, _) ->
      ( (if List.mem name bound then [] else [ name ])
        @ free_block bound body,
        bound )
  | SpawnScope (body, _) -> (free_block bound body, bound)
  | Select (cases, _) ->
      ( List.concat_map
          (fun (case : mir_select_case) ->
            (match case.select_expr with
            | Some expr -> free_expression bound expr
            | None -> [])
            @ free_block
                (match case.select_name with
                | Some name -> name :: bound
                | None -> bound)
                case.select_body)
          cases,
        bound )
  | Phi phi ->
      ( List.filter
          (fun name -> not (List.mem name bound))
          (List.map snd phi.phi_inputs),
        bound )
  | Errdefer body -> (free_block bound body, bound)
  | Break | Continue -> ([], bound)

and free_block bound statements =
  let _, free =
    List.fold_left
      (fun (bound, free) statement ->
        let statement_free, bound = free_statement bound statement in
        (bound, free @ statement_free))
      (bound, []) statements
  in
  free

let closure_environment ?(dictionary_captures = []) (closure : mir_closure_decl)
    =
  let param_names =
    List.map (fun (name, _, _) -> name) closure.closure_params
  in
  let scoped =
    List.sort_uniq String.compare
      (List.filter
         (fun name -> not (List.mem name param_names))
         (closure.closure_captures @ dictionary_captures))
  in
  let defaults_free =
    List.concat_map
      (fun (_, _, default) ->
        match default with
        | None -> []
        | Some expression -> free_expression [] expression)
      closure.closure_params
  in
  let used = defaults_free @ free_block param_names closure.closure_body in
  List.sort_uniq String.compare
    (List.filter (fun name -> List.mem name used) scoped)


let rec pure_expression (expression : mir_expression) =
  match expression.node with
  | Literal _ | Variable _ | Constructor _ | ConstructorValue _ -> true
  | List items | Tuple items -> List.for_all pure_expression items
  | FString parts ->
      List.for_all
        (function FLiteral _ -> true | FExpression _ -> false)
        parts
  | _ -> false

let rec bound_names_expression expression =
  match expression.node with
  | Match (_, cases) -> List.concat_map bound_names_case cases
  | Try (body, cases) ->
      bound_names_block body @ List.concat_map bound_names_case cases
  | TryFinally (body, cases, finalizer) ->
      bound_names_block body
      @ List.concat_map bound_names_case cases
      @ bound_names_block finalizer
  | _ -> []

and bound_names_case case =
  pattern_bound_names case.pattern @ bound_names_block case.body

and bound_names_statement = function
  | Let let_decl ->
      let_decl.let_name :: bound_names_expression let_decl.let_value
  | Expr expression -> bound_names_expression expression
  | Assign (_, value, _)
  | FieldAssign (_, _, value, _)
  | NestedFieldAssign (_, _, value, _) ->
      bound_names_expression value
  | IndexAssign (_, index, value, _) ->
      bound_names_expression index @ bound_names_expression value
  | Return (value, _) -> (
      match value with None -> [] | Some value -> bound_names_expression value)
  | If if_stmt -> (
      bound_names_block if_stmt.then_body
      @ List.concat_map (fun (_, body) -> bound_names_block body) if_stmt.elifs
      @
      match if_stmt.else_body with
      | None -> []
      | Some body -> bound_names_block body)
  | While (_, body, _) | With (_, body, _) | Borrow (_, _, _, body, _)
  | SpawnScope (body, _) | Errdefer body ->
      bound_names_block body
  | Select (cases, _) ->
      List.concat_map
        (fun (case : mir_select_case) ->
          (match case.select_name with Some name -> [ name ] | None -> [])
          @ bound_names_block case.select_body)
        cases
  | For (name, _, body, _) -> name :: bound_names_block body
  | Break | Continue -> []
  | Phi _ -> []

and bound_names_block statements =
  List.concat_map bound_names_statement statements

(* Evaluation-order traversal, formerly Mir_order. *)
let rec expression_order expression =
  let concat_map transform items = List.concat (List.map transform items) in
  let own = [ Expression_value ] in
  match expression.Hir.node with
  | Hir.Literal _ | Hir.Variable _ | Hir.Constructor _ | Hir.ConstructorValue _
    ->
      own
  | Hir.List items ->
      own @ concat_map (fun item -> List_item :: expression_order item) items
  | Hir.MapLiteral entries ->
      own
      @ concat_map
          (fun (k, v) ->
            List_item :: expression_order k @ (List_item :: expression_order v))
          entries
  | Hir.SetLiteral items ->
      own @ concat_map (fun item -> List_item :: expression_order item) items
  | Hir.ArrayLiteral items ->
      own @ concat_map (fun item -> List_item :: expression_order item) items
  | Hir.Tuple items ->
      own @ concat_map (fun item -> Tuple_item :: expression_order item) items
  | Hir.Call (callee, arguments) ->
      own @ [ Call_callee ] @ expression_order callee
      @ concat_map
          (fun argument -> Call_argument :: expression_order argument.Hir.value)
          arguments
  | Hir.CallIndirect (callee, arguments) ->
      own @ [ Call_callee ] @ expression_order callee
      @ concat_map
          (fun argument -> Call_argument :: expression_order argument.Hir.value)
          arguments
  | Hir.Closure closure ->
      own
      @ concat_map
          (fun (_, _, default) ->
            match default with
            | None -> []
            | Some default -> Closure_default :: expression_order default)
          closure.Hir.closure_params
      @ [ Closure_body ]
  | Hir.Field (record, _) -> own @ [ Field_value ] @ expression_order record
  | Hir.Binary (_, left, right) ->
      own @ [ Binary_left ] @ expression_order left @ [ Binary_right ]
      @ expression_order right
  | Hir.Unary (_, operand) -> own @ [ Unary_operand ] @ expression_order operand
  | Hir.Conditional (condition, then_value, else_value) ->
      own @ [ Conditional_condition ] @ expression_order condition
      @ [ Conditional_then ]
      @ expression_order then_value
      @ [ Conditional_else ]
      @ expression_order else_value
  | Hir.Match (scrutinee, cases) ->
      own @ [ Match_scrutinee ] @ expression_order scrutinee
      @ concat_map
          (fun (case : Hir.case) ->
            (match case.guard with
            | None -> []
            | Some guard -> [ Match_guard ] @ expression_order guard)
            @ [ Match_body ])
          cases
  | Hir.Raise value -> own @ [ Exception_value ] @ expression_order value
  | Hir.Try (body, cases) ->
      let _ = body in
      own @ [ Try_body ]
      @ concat_map
          (fun (case : Hir.case) ->
            (match case.guard with
            | None -> []
            | Some guard -> [ Try_guard ] @ expression_order guard)
            @ [ Try_case ])
          cases
  | Hir.TryFinally (body, cases, finalizer) ->
      let _ = body in
      let _ = finalizer in
      own @ [ Try_body ]
      @ concat_map
          (fun (case : Hir.case) ->
            (match case.guard with
            | None -> []
            | Some guard -> [ Try_guard ] @ expression_order guard)
            @ [ Try_case ])
          cases
      @ [ Finalizer ]
  | Hir.FString parts ->
      own
      @ concat_map
          (fun part ->
            match part with
            | Hir.FLiteral _ -> []
            | Hir.FExpression expression ->
                FString_expression :: expression_order expression)
          parts
  | Hir.Index (collection, index) ->
      own @ [ Index_collection ]
      @ expression_order collection
      @ [ Index_value ] @ expression_order index

let evaluation_order expression = expression_order expression
