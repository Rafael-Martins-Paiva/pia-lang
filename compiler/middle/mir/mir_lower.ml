open Mir_types
open Mir_analysis

let fresh_temp = Check_session.fresh_temp
let with_fresh_counter = Check_session.with_fresh_counter

(* Loop back-edge safepoint: lets compute-only loops observe task
   cancellation and stop-the-world collection requests. *)
let safepoint_statement =
  Expr (mir_call (mir_var "pia_gc_safepoint") [])

let rec lower_mir_expression (expression : mir_expression) =
  match expression.node with
  | Binary (Ast.And, left, right) ->
      let node =
        Conditional
          ( lower_mir_expression left,
            lower_mir_expression right,
            bool_literal false )
      in
      { expression with node }
  | Binary (Ast.Or, left, right) ->
      let node =
        Conditional
          ( lower_mir_expression left,
            bool_literal true,
            lower_mir_expression right )
      in
      { expression with node }
  | _ ->
      let node =
        match expression.node with
        | Literal _ | Variable _ | Constructor _ | ConstructorValue _ ->
            expression.node
        | List items -> List (List.map lower_mir_expression items)
        | MapLiteral entries ->
            MapLiteral
              (List.map
                 (fun (k, v) -> (lower_mir_expression k, lower_mir_expression v))
                 entries)
        | SetLiteral items -> SetLiteral (List.map lower_mir_expression items)
        | ArrayLiteral items ->
            ArrayLiteral (List.map lower_mir_expression items)
        | Tuple items -> Tuple (List.map lower_mir_expression items)
        | Call (callee, arguments) ->
            Call
              ( lower_mir_expression callee,
                List.map lower_mir_argument arguments )
        | CallIndirect (callee, arguments) ->
            CallIndirect
              ( lower_mir_expression callee,
                List.map lower_mir_argument arguments )
        | Closure closure -> Closure (lower_mir_closure closure)
        | Field (record, field) -> Field (lower_mir_expression record, field)
        | Binary (operator, left, right) ->
            Binary
              (operator, lower_mir_expression left, lower_mir_expression right)
        | Unary (operator, operand) ->
            Unary (operator, lower_mir_expression operand)
        | Conditional (condition, then_value, else_value) ->
            Conditional
              ( lower_mir_expression condition,
                lower_mir_expression then_value,
                lower_mir_expression else_value )
        | Match (scrutinee, cases) ->
            Match (lower_mir_expression scrutinee, lower_mir_cases cases)
        | Raise value -> Raise (lower_mir_expression value)
        | Try (body, cases) -> Try (lower_mir_block body, lower_mir_cases cases)
        | TryFinally (body, cases, finalizer) ->
            TryFinally
              ( lower_mir_block body,
                lower_mir_cases cases,
                lower_mir_block finalizer )
        | FString parts -> FString (List.map lower_mir_fstring_part parts)
        | Index (collection, index) ->
            Index (lower_mir_expression collection, lower_mir_expression index)
      in
      { expression with node }

and lower_mir_argument (argument : mir_argument) =
  { argument with value = lower_mir_expression argument.value }

and lower_mir_fstring_part = function
  | FLiteral value -> FLiteral value
  | FExpression expression -> FExpression (lower_mir_expression expression)

and lower_mir_case (case : mir_case) =
  {
    case with
    guard = Option.map lower_mir_expression case.guard;
    body = lower_mir_block case.body;
  }

and lower_mir_cases cases = List.concat_map lower_mir_case_and_expand cases

and lower_mir_case_and_expand (case : mir_case) =
  let case = lower_mir_case case in
  let rec alternatives pattern =
    match pattern with
    | Ast.OrPattern (left, right) -> alternatives left @ alternatives right
    | other -> [ other ]
  in
  match case.pattern with
  | Ast.OrPattern _ ->
      List.map
        (fun pattern -> { case with pattern })
        (alternatives case.pattern)
  | _ -> [ case ]

and lower_mir_closure (closure : mir_closure_decl) =
  let lowered =
    {
      closure with
      closure_params =
        List.map
          (fun (name, type_, default) ->
            (name, type_, Option.map lower_mir_expression default))
          closure.closure_params;
      closure_body = lower_mir_block closure.closure_body;
    }
  in
  { lowered with closure_captures = closure_environment lowered }

and lower_mir_statement = function
  | Expr expression -> Expr (lower_mir_expression expression)
  | Let let_decl ->
      Let { let_decl with let_value = lower_mir_expression let_decl.let_value }
  | Assign (name, value, span) -> Assign (name, lower_mir_expression value, span)
  | FieldAssign (name, field, value, span) ->
      FieldAssign (name, field, lower_mir_expression value, span)
  | NestedFieldAssign (name, field_path, value, span) ->
      NestedFieldAssign (name, field_path, lower_mir_expression value, span)
  | IndexAssign (name, index, value, span) ->
      IndexAssign
        (name, lower_mir_expression index, lower_mir_expression value, span)
  | Return (value, span) -> Return (Option.map lower_mir_expression value, span)
  | If if_stmt -> lower_mir_if if_stmt
  | While (condition, body, span) ->
      While
        ( lower_mir_expression condition,
          safepoint_statement :: lower_mir_block body,
          span )
  | For (name, collection, body, span) ->
      For (name, lower_mir_expression collection, lower_mir_block body, span)
  | With (capabilities, body, span) ->
      With (capabilities, lower_mir_block body, span)
  | Borrow (name, mutable_, region, body, span) ->
      Borrow (name, mutable_, region, lower_mir_block body, span)
  | SpawnScope (body, span) -> SpawnScope (lower_mir_block body, span)
  | Select (cases, span) ->
      Select
        ( List.map
            (fun (case : mir_select_case) ->
              {
                case with
                select_expr =
                  Option.map lower_mir_expression case.select_expr;
                select_body = lower_mir_block case.select_body;
              })
            cases,
          span )
  | Phi phi -> Phi phi
  | Errdefer body -> Errdefer (lower_mir_block body)
  | Break -> Break
  | Continue -> Continue

and lower_mir_if if_stmt =
  let original_else = if_stmt.else_body in
  match if_stmt.elifs with
  | [] ->
      If
        {
          if_stmt with
          condition = lower_mir_expression if_stmt.condition;
          then_body = lower_mir_block if_stmt.then_body;
          elifs = [];
          else_body = Option.map lower_mir_block original_else;
        }
  | (next_condition, next_body) :: rest ->
      let nested =
        lower_mir_if
          {
            if_stmt with
            condition = next_condition;
            then_body = next_body;
            elifs = rest;
            else_body = original_else;
          }
      in
      If
        {
          if_stmt with
          condition = lower_mir_expression if_stmt.condition;
          then_body = lower_mir_block if_stmt.then_body;
          elifs = [];
          else_body = Some [ nested ];
        }

and lower_mir_statement_or_for = function
  | For (name, collection, body, span) ->
      desugar_mir_for name collection body span
  | statement -> normalize_statement (lower_mir_statement statement)

and desugar_mir_for name collection body span =
  let list_name = fresh_temp "mir_for_list_" in
  let index_name = fresh_temp "mir_for_index_" in
  let collection = lower_mir_expression collection in
  let body = lower_mir_block body in
  let condition =
    mir_binary Ast.Less (mir_var index_name)
      (mir_call (mir_var "len") [ { name = None; value = mir_var list_name } ])
  in
  let item =
    temp_let name (mir_index (mir_var list_name) (mir_var index_name)) false
  in
  let increment =
    Assign
      ( index_name,
        mir_binary Ast.Add (mir_var index_name) (mir_int_literal "1"),
        span )
  in
  let iterated =
    mir_call (mir_var "pia_iter_items") [ { name = None; value = collection } ]
  in
  [
    temp_let list_name iterated false;
    temp_let index_name (mir_int_literal "0") true;
    (* The increment runs before the user body so `continue` (which
       jumps straight to the loop head) still advances the index;
       the index is synthetic and unobservable in the body, whose
       element binding is read before the increment. *)
    While
      (condition, safepoint_statement :: item :: increment :: body, span);
  ]

and is_simple (expression : mir_expression) =
  match expression.node with
  | Literal _ | Variable _ | Constructor _ | ConstructorValue _ -> true
  | _ -> false

and hoist_and_bind (expression : mir_expression) =
  if is_simple expression then ([], expression)
  else
    let prefix, expression = hoist_expression expression in
    let name = fresh_temp "mir_eval_" in
    ( prefix @ [ temp_let name expression false ],
      { type_ = expression.type_; node = Variable name } )

and hoist_many (expressions : mir_expression list) =
  match expressions with
  | [] -> ([], [])
  | expression :: rest ->
      let prefix, expression = hoist_and_bind expression in
      let rest_prefix, rest = hoist_many rest in
      (prefix @ rest_prefix, expression :: rest)

and hoist_arguments (arguments : mir_argument list) =
  match arguments with
  | [] -> ([], [])
  | argument :: rest ->
      let prefix, value =
        if argument.name = Some "__pia_dictionary" then
          hoist_expression argument.value
        else hoist_and_bind argument.value
      in
      let rest_prefix, rest = hoist_arguments rest in
      (prefix @ rest_prefix, { argument with value } :: rest)

and hoist_fstring_parts parts =
  match parts with
  | [] -> ([], [])
  | FLiteral value :: rest ->
      let prefix, rest = hoist_fstring_parts rest in
      (prefix, FLiteral value :: rest)
  | FExpression expression :: rest ->
      let prefix, expression = hoist_and_bind expression in
      let rest_prefix, rest = hoist_fstring_parts rest in
      (prefix @ rest_prefix, FExpression expression :: rest)

and hoist_expression (expression : mir_expression) =
  match expression.node with
  | Binary (Ast.And, _, _) | Binary (Ast.Or, _, _) ->
      hoist_expression (lower_mir_expression expression)
  | Literal _ | Variable _ | Constructor _ | ConstructorValue _ ->
      ([], expression)
  | List items ->
      let prefix, items = hoist_many items in
      (prefix, { expression with node = List items })
  | MapLiteral entries ->
      let flattened =
        List.concat_map (fun (k, v) -> [ k; v ]) entries
      in
      let prefix, flattened = hoist_many flattened in
      let rec regroup = function
        | k :: v :: rest -> (k, v) :: regroup rest
        | _ -> []
      in
      (prefix, { expression with node = MapLiteral (regroup flattened) })
  | SetLiteral items ->
      let prefix, items = hoist_many items in
      (prefix, { expression with node = SetLiteral items })
  | ArrayLiteral items ->
      let prefix, items = hoist_many items in
      (prefix, { expression with node = ArrayLiteral items })
  | Tuple items ->
      let prefix, items = hoist_many items in
      (prefix, { expression with node = Tuple items })
  | Call (callee, arguments) -> (
      match callee.node with
      | Variable _ | Constructor _ | ConstructorValue _ ->
          let prefix, arguments = hoist_arguments arguments in
          (prefix, { expression with node = Call (callee, arguments) })
      | _ ->
          let callee_prefix, callee = hoist_and_bind callee in
          let argument_prefix, arguments = hoist_arguments arguments in
          ( callee_prefix @ argument_prefix,
            { expression with node = CallIndirect (callee, arguments) } ))
  | CallIndirect (callee, arguments) ->
      let callee_prefix, callee = hoist_and_bind callee in
      let argument_prefix, arguments = hoist_arguments arguments in
      ( callee_prefix @ argument_prefix,
        { expression with node = CallIndirect (callee, arguments) } )
  | Closure _ | Try _ | TryFinally _ -> ([], expression)
  | Field (record, field) ->
      let prefix, record = hoist_and_bind record in
      (prefix, { expression with node = Field (record, field) })
  | Binary (operator, left, right) ->
      let left_prefix, left = hoist_and_bind left in
      let right_prefix, right = hoist_and_bind right in
      ( left_prefix @ right_prefix,
        { expression with node = Binary (operator, left, right) } )
  | Unary (operator, operand) ->
      let prefix, operand = hoist_and_bind operand in
      (prefix, { expression with node = Unary (operator, operand) })
  | Conditional (condition, then_value, else_value) ->
      let prefix, condition = hoist_expression condition in
      ( prefix,
        {
          expression with
          node = Conditional (condition, then_value, else_value);
        } )
  | Match (scrutinee, cases) ->
      let prefix, scrutinee = hoist_expression scrutinee in
      (prefix, { expression with node = Match (scrutinee, cases) })
  | Raise value ->
      let prefix, value = hoist_and_bind value in
      (prefix, { expression with node = Raise value })
  | FString parts ->
      let prefix, parts = hoist_fstring_parts parts in
      (prefix, { expression with node = FString parts })
  | Index (collection, index) ->
      let collection_prefix, collection = hoist_and_bind collection in
      let index_prefix, index = hoist_and_bind index in
      ( collection_prefix @ index_prefix,
        { expression with node = Index (collection, index) } )

and normalize_statement = function
  | Expr expression ->
      let prefix, expression = hoist_expression expression in
      prefix @ [ Expr expression ]
  | Let let_decl ->
      let prefix, let_value = hoist_expression let_decl.let_value in
      prefix @ [ Let { let_decl with let_value } ]
  | Assign (name, value, span) ->
      let prefix, value = hoist_expression value in
      prefix @ [ Assign (name, value, span) ]
  | FieldAssign (name, field, value, span) ->
      let prefix, value = hoist_expression value in
      prefix @ [ FieldAssign (name, field, value, span) ]
  | NestedFieldAssign (name, field_path, value, span) ->
      let prefix, value = hoist_expression value in
      prefix @ [ NestedFieldAssign (name, field_path, value, span) ]
  | IndexAssign (name, index, value, span) ->
      let index_prefix, index = hoist_and_bind index in
      let value_prefix, value = hoist_and_bind value in
      index_prefix @ value_prefix @ [ IndexAssign (name, index, value, span) ]
  | Return (value, span) -> (
      match value with
      | None -> [ Return (None, span) ]
      | Some value ->
          let prefix, value = hoist_expression value in
          prefix @ [ Return (Some value, span) ])
  | If if_stmt ->
      let prefix, condition = hoist_expression if_stmt.condition in
      prefix @ [ If { if_stmt with condition } ]
  | statement -> [ statement ]

and lower_mir_block statements =
  with_fresh_counter (fun () ->
      List.concat_map lower_mir_statement_or_for statements)



