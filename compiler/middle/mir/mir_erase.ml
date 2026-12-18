open Mir_types

let rec erase_expression_types (expression : mir_expression) : mir_expression =
  { type_ = None; node = erase_node expression.node }

and erase_node = function
  | (Literal _ | Variable _ | Constructor _ | ConstructorValue _) as node ->
      node
  | List items -> List (List.map erase_expression_types items)
  | MapLiteral entries ->
      MapLiteral
        (List.map
           (fun (k, v) ->
             (erase_expression_types k, erase_expression_types v))
           entries)
  | SetLiteral items -> SetLiteral (List.map erase_expression_types items)
  | ArrayLiteral items ->
      ArrayLiteral (List.map erase_expression_types items)
  | Tuple items -> Tuple (List.map erase_expression_types items)
  | Call (callee, arguments) ->
      Call
        (erase_expression_types callee, List.map erase_argument_types arguments)
  | CallIndirect (callee, arguments) ->
      CallIndirect
        (erase_expression_types callee, List.map erase_argument_types arguments)
  | Closure closure -> Closure (erase_closure_types closure)
  | Field (record, field) -> Field (erase_expression_types record, field)
  | Binary (operator, left, right) ->
      Binary
        (operator, erase_expression_types left, erase_expression_types right)
  | Unary (operator, operand) -> Unary (operator, erase_expression_types operand)
  | Conditional (condition, then_value, else_value) ->
      Conditional
        ( erase_expression_types condition,
          erase_expression_types then_value,
          erase_expression_types else_value )
  | Match (scrutinee, cases) ->
      Match (erase_expression_types scrutinee, List.map erase_case_types cases)
  | Raise value -> Raise (erase_expression_types value)
  | Try (body, cases) ->
      Try (List.map erase_statement_types body, List.map erase_case_types cases)
  | TryFinally (body, cases, finalizer) ->
      TryFinally
        ( List.map erase_statement_types body,
          List.map erase_case_types cases,
          List.map erase_statement_types finalizer )
  | FString parts -> FString (List.map erase_fstring_part_types parts)
  | Index (collection, index) ->
      Index (erase_expression_types collection, erase_expression_types index)

and erase_argument_types (argument : mir_argument) : mir_argument =
  { argument with value = erase_expression_types argument.value }

and erase_fstring_part_types = function
  | FLiteral value -> FLiteral value
  | FExpression expression -> FExpression (erase_expression_types expression)

and erase_case_types (case : mir_case) : mir_case =
  {
    case with
    guard = Option.map erase_expression_types case.guard;
    body = List.map erase_statement_types case.body;
  }

and erase_closure_types (closure : mir_closure_decl) : mir_closure_decl =
  {
    closure with
    closure_params =
      List.map
        (fun (name, type_, default) ->
          (name, type_, Option.map erase_expression_types default))
        closure.closure_params;
    closure_body = List.map erase_statement_types closure.closure_body;
  }

and erase_statement_types = function
  | Expr expression -> Expr (erase_expression_types expression)
  | Let let_decl ->
      Let
        { let_decl with let_value = erase_expression_types let_decl.let_value }
  | Assign (name, value, span) ->
      Assign (name, erase_expression_types value, span)
  | FieldAssign (name, field, value, span) ->
      FieldAssign (name, field, erase_expression_types value, span)
  | NestedFieldAssign (name, field_path, value, span) ->
      NestedFieldAssign (name, field_path, erase_expression_types value, span)
  | IndexAssign (name, index, value, span) ->
      IndexAssign
        (name, erase_expression_types index, erase_expression_types value, span)
  | Return (value, span) ->
      Return (Option.map erase_expression_types value, span)
  | If if_stmt ->
      If
        {
          if_stmt with
          condition = erase_expression_types if_stmt.condition;
          then_body = List.map erase_statement_types if_stmt.then_body;
          elifs =
            List.map
              (fun (condition, body) ->
                ( erase_expression_types condition,
                  List.map erase_statement_types body ))
              if_stmt.elifs;
          else_body =
            Option.map (List.map erase_statement_types) if_stmt.else_body;
        }
  | While (condition, body, span) ->
      While
        ( erase_expression_types condition,
          List.map erase_statement_types body,
          span )
  | For (name, collection, body, span) ->
      For
        ( name,
          erase_expression_types collection,
          List.map erase_statement_types body,
          span )
  | With (capabilities, body, span) ->
      With (capabilities, List.map erase_statement_types body, span)
  | Borrow (name, mutable_, region, body, span) ->
      Borrow (name, mutable_, region, List.map erase_statement_types body, span)
  | SpawnScope (body, span) ->
      SpawnScope (List.map erase_statement_types body, span)
  | Select (cases, span) ->
      Select
        ( List.map
            (fun (case : mir_select_case) ->
              {
                case with
                select_expr =
                  Option.map erase_expression_types case.select_expr;
                select_body = List.map erase_statement_types case.select_body;
              })
            cases,
          span )
  | Phi phi -> Phi phi
  | Errdefer body -> Errdefer (List.map erase_statement_types body)
  | Break -> Break
  | Continue -> Continue

let erase_block_types statements = List.map erase_statement_types statements
