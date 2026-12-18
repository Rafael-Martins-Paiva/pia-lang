open Mir_types
open Mir_analysis

let is_terminator_statement = function
  | Return _ -> true
  | Expr expression -> (
      match expression.node with Raise _ -> true | _ -> false)
  | _ -> false

let rec eliminate_dead_code_expression (expression : mir_expression) :
    mir_expression =
  { type_ = expression.type_; node = eliminate_node expression.node }

and eliminate_node = function
  | (Literal _ | Variable _ | Constructor _ | ConstructorValue _) as node ->
      node
  | List items -> List (List.map eliminate_dead_code_expression items)
  | MapLiteral entries ->
      MapLiteral
        (List.map
           (fun (k, v) ->
             (eliminate_dead_code_expression k, eliminate_dead_code_expression v))
           entries)
  | SetLiteral items -> SetLiteral (List.map eliminate_dead_code_expression items)
  | ArrayLiteral items ->
      ArrayLiteral (List.map eliminate_dead_code_expression items)
  | Tuple items -> Tuple (List.map eliminate_dead_code_expression items)
  | Call (callee, arguments) ->
      Call
        ( eliminate_dead_code_expression callee,
          List.map eliminate_argument arguments )
  | CallIndirect (callee, arguments) ->
      CallIndirect
        ( eliminate_dead_code_expression callee,
          List.map eliminate_argument arguments )
  | Closure closure -> Closure (eliminate_closure closure)
  | Field (record, field) -> Field (eliminate_dead_code_expression record, field)
  | Binary (operator, left, right) ->
      Binary
        ( operator,
          eliminate_dead_code_expression left,
          eliminate_dead_code_expression right )
  | Unary (operator, operand) ->
      Unary (operator, eliminate_dead_code_expression operand)
  | Conditional (condition, then_value, else_value) ->
      Conditional
        ( eliminate_dead_code_expression condition,
          eliminate_dead_code_expression then_value,
          eliminate_dead_code_expression else_value )
  | Match (scrutinee, cases) ->
      Match
        (eliminate_dead_code_expression scrutinee, List.map eliminate_case cases)
  | Raise value -> Raise (eliminate_dead_code_expression value)
  | Try (body, cases) ->
      Try (eliminate_dead_code_block body, List.map eliminate_case cases)
  | TryFinally (body, cases, finalizer) ->
      TryFinally
        ( eliminate_dead_code_block body,
          List.map eliminate_case cases,
          eliminate_dead_code_block finalizer )
  | FString parts -> FString (List.map eliminate_fstring_part parts)
  | Index (collection, index) ->
      Index
        ( eliminate_dead_code_expression collection,
          eliminate_dead_code_expression index )

and eliminate_argument (argument : mir_argument) : mir_argument =
  { argument with value = eliminate_dead_code_expression argument.value }

and eliminate_fstring_part = function
  | FLiteral value -> FLiteral value
  | FExpression expression ->
      FExpression (eliminate_dead_code_expression expression)

and eliminate_case (case : mir_case) : mir_case =
  {
    case with
    guard = Option.map eliminate_dead_code_expression case.guard;
    body = eliminate_dead_code_block case.body;
  }

and eliminate_closure (closure : mir_closure_decl) : mir_closure_decl =
  {
    closure with
    closure_params =
      List.map
        (fun (name, type_, default) ->
          (name, type_, Option.map eliminate_dead_code_expression default))
        closure.closure_params;
    closure_body = eliminate_dead_code_block closure.closure_body;
  }

and eliminate_dead_code_statement = function
  | Expr expression -> Expr (eliminate_dead_code_expression expression)
  | Let let_decl ->
      Let
        {
          let_decl with
          let_value = eliminate_dead_code_expression let_decl.let_value;
        }
  | Assign (name, value, span) ->
      Assign (name, eliminate_dead_code_expression value, span)
  | FieldAssign (name, field, value, span) ->
      FieldAssign (name, field, eliminate_dead_code_expression value, span)
  | NestedFieldAssign (name, field_path, value, span) ->
      NestedFieldAssign
        (name, field_path, eliminate_dead_code_expression value, span)
  | IndexAssign (name, index, value, span) ->
      IndexAssign
        ( name,
          eliminate_dead_code_expression index,
          eliminate_dead_code_expression value,
          span )
  | Return (value, span) ->
      Return (Option.map eliminate_dead_code_expression value, span)
  | If if_stmt ->
      If
        {
          if_stmt with
          condition = eliminate_dead_code_expression if_stmt.condition;
          then_body = eliminate_dead_code_block if_stmt.then_body;
          elifs =
            List.map
              (fun (condition, body) ->
                ( eliminate_dead_code_expression condition,
                  eliminate_dead_code_block body ))
              if_stmt.elifs;
          else_body = Option.map eliminate_dead_code_block if_stmt.else_body;
        }
  | While (condition, body, span) ->
      While
        ( eliminate_dead_code_expression condition,
          eliminate_dead_code_block body,
          span )
  | For (name, collection, body, span) ->
      For
        ( name,
          eliminate_dead_code_expression collection,
          eliminate_dead_code_block body,
          span )
  | With (capabilities, body, span) ->
      With (capabilities, eliminate_dead_code_block body, span)
  | Borrow (name, mutable_, region, body, span) ->
      Borrow (name, mutable_, region, eliminate_dead_code_block body, span)
  | SpawnScope (body, span) ->
      SpawnScope (eliminate_dead_code_block body, span)
  | Select (cases, span) ->
      Select
        ( List.map
            (fun (case : mir_select_case) ->
              {
                case with
                select_expr =
                  Option.map eliminate_dead_code_expression case.select_expr;
                select_body = eliminate_dead_code_block case.select_body;
              })
            cases,
          span )
  | Phi phi -> Phi phi
  | Errdefer body -> Errdefer (eliminate_dead_code_block body)
  | Break -> Break
  | Continue -> Continue

and eliminate_dead_code_block statements =
  let statements = List.map eliminate_dead_code_statement statements in
  let rec truncate = function
    | [] -> []
    | statement :: rest ->
        statement
        :: (if is_terminator_statement statement then [] else truncate rest)
  in
  let statements = truncate statements in
  let _, kept_rev =
    List.fold_left
      (fun (live, kept_rev) statement ->
        match statement with
        | Let let_decl
          when pure_expression let_decl.let_value
               && not (List.mem let_decl.let_name live) ->
            (live, kept_rev)
        | Let let_decl ->
            let live =
              List.filter (fun name -> name <> let_decl.let_name) live
            in
            let live = live @ free_expression [] let_decl.let_value in
            (live, statement :: kept_rev)
        | Expr expression when pure_expression expression && kept_rev <> [] ->
            (live, kept_rev)
        | Assign (name, value, _) ->
            let live = (name :: live) @ free_expression [] value in
            (live, statement :: kept_rev)
        | statement ->
            let free, _ = free_statement [] statement in
            (live @ free, statement :: kept_rev))
      ([], []) (List.rev statements)
  in
  kept_rev

let eliminate_dead_code = eliminate_dead_code_block
