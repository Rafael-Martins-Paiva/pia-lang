open Mir_types

let closure_captures (closure : Hir.closure_decl) =
  let param_names =
    List.map (fun (name, _, _) -> name) closure.Hir.closure_params
  in
  List.sort_uniq String.compare
    (List.filter
       (fun name -> not (List.mem name param_names))
       closure.Hir.closure_captures)

let rec of_hir_expression (expression : Hir.expression) : mir_expression =
  { type_ = expression.Hir.type_; node = of_hir_node expression.Hir.node }

and of_hir_node = function
  | Hir.Literal value -> Literal value
  | Hir.Variable name -> Variable name
  | Hir.Constructor name -> Constructor name
  | Hir.ConstructorValue name -> ConstructorValue name
  | Hir.List items -> List (List.map of_hir_expression items)
  | Hir.MapLiteral entries ->
      MapLiteral
        (List.map
           (fun (k, v) -> (of_hir_expression k, of_hir_expression v))
           entries)
  | Hir.SetLiteral items -> SetLiteral (List.map of_hir_expression items)
  | Hir.ArrayLiteral items ->
      ArrayLiteral (List.map of_hir_expression items)
  | Hir.Tuple items -> Tuple (List.map of_hir_expression items)
  | Hir.Call (callee, arguments) ->
      Call (of_hir_expression callee, List.map of_hir_argument arguments)
  | Hir.CallIndirect (callee, arguments) ->
      CallIndirect (of_hir_expression callee, List.map of_hir_argument arguments)
  | Hir.Closure closure -> Closure (of_hir_closure_decl closure)
  | Hir.Field (record, field) -> Field (of_hir_expression record, field)
  | Hir.Binary (operator, left, right) ->
      Binary (operator, of_hir_expression left, of_hir_expression right)
  | Hir.Unary (operator, operand) -> Unary (operator, of_hir_expression operand)
  | Hir.Conditional (condition, then_value, else_value) ->
      Conditional
        ( of_hir_expression condition,
          of_hir_expression then_value,
          of_hir_expression else_value )
  | Hir.Match (scrutinee, cases) ->
      Match (of_hir_expression scrutinee, List.map of_hir_case cases)
  | Hir.Raise value -> Raise (of_hir_expression value)
  | Hir.Try (body, cases) ->
      Try (List.map of_hir_statement body, List.map of_hir_case cases)
  | Hir.TryFinally (body, cases, finalizer) ->
      TryFinally
        ( List.map of_hir_statement body,
          List.map of_hir_case cases,
          List.map of_hir_statement finalizer )
  | Hir.FString parts -> FString (List.map of_hir_fstring_part parts)
  | Hir.Index (collection, index) ->
      Index (of_hir_expression collection, of_hir_expression index)

and of_hir_argument (argument : Hir.argument) : mir_argument =
  { name = argument.Hir.name; value = of_hir_expression argument.Hir.value }

and of_hir_fstring_part = function
  | Hir.FLiteral value -> FLiteral value
  | Hir.FExpression expression -> FExpression (of_hir_expression expression)

and of_hir_case (case : Hir.case) : mir_case =
  {
    pattern = case.Hir.pattern;
    guard = Option.map of_hir_expression case.Hir.guard;
    body = List.map of_hir_statement case.Hir.body;
    span = case.Hir.span;
  }

and of_hir_closure_decl (closure : Hir.closure_decl) : mir_closure_decl =
  {
    closure_type_params = closure.Hir.closure_type_params;
    closure_type_constraints = closure.Hir.closure_type_constraints;
    closure_type_constraint_args = closure.Hir.closure_type_constraint_args;
    closure_params =
      List.map
        (fun (name, type_, default) ->
          (name, type_, Option.map of_hir_expression default))
        closure.Hir.closure_params;
    closure_mutable_params = closure.Hir.closure_mutable_params;
    closure_return = closure.Hir.closure_return;
    closure_body = List.map of_hir_statement closure.Hir.closure_body;
    closure_captures = closure.Hir.closure_captures;
  }

and of_hir_statement = function
  | Hir.Expr expression -> Expr (of_hir_expression expression)
  | Hir.Let let_decl ->
      Let
        {
          let_name = let_decl.Hir.let_name;
          let_type = let_decl.Hir.let_type;
          let_value = of_hir_expression let_decl.Hir.let_value;
          let_mutable = let_decl.Hir.let_mutable;
          let_recursive = let_decl.Hir.let_recursive;
          let_span = let_decl.Hir.let_span;
        }
  | Hir.Assign (name, value, span) ->
      Assign (name, of_hir_expression value, span)
  | Hir.FieldAssign (name, field, value, span) ->
      FieldAssign (name, field, of_hir_expression value, span)
  | Hir.NestedFieldAssign (name, field_path, value, span) ->
      NestedFieldAssign (name, field_path, of_hir_expression value, span)
  | Hir.IndexAssign (name, index, value, span) ->
      IndexAssign (name, of_hir_expression index, of_hir_expression value, span)
  | Hir.Return (value, span) -> Return (Option.map of_hir_expression value, span)
  | Hir.If if_stmt ->
      If
        {
          condition = of_hir_expression if_stmt.Hir.condition;
          then_body = List.map of_hir_statement if_stmt.Hir.then_body;
          elifs =
            List.map
              (fun (condition, body) ->
                (of_hir_expression condition, List.map of_hir_statement body))
              if_stmt.Hir.elifs;
          else_body =
            Option.map (List.map of_hir_statement) if_stmt.Hir.else_body;
          if_span = if_stmt.Hir.if_span;
        }
  | Hir.While (condition, body, span) ->
      While (of_hir_expression condition, List.map of_hir_statement body, span)
  | Hir.For (name, collection, body, span) ->
      For
        ( name,
          of_hir_expression collection,
          List.map of_hir_statement body,
          span )
  | Hir.With (capabilities, body, span) ->
      With (capabilities, List.map of_hir_statement body, span)
  | Hir.Borrow (name, mutable_, region, body, span) ->
      Borrow (name, mutable_, region, List.map of_hir_statement body, span)
  | Hir.SpawnScope (body, span) ->
      SpawnScope (List.map of_hir_statement body, span)
  | Hir.Select (cases, span) ->
      Select
        ( List.map
            (fun (case : Hir.select_case) ->
              {
                select_kind = case.Hir.select_kind;
                select_name = case.Hir.select_name;
                select_expr =
                  Option.map of_hir_expression case.Hir.select_expr;
                select_body = List.map of_hir_statement case.Hir.select_body;
                select_span = case.Hir.select_span;
              })
            cases,
          span )
  | Hir.Errdefer body -> Errdefer (List.map of_hir_statement body)
  | Hir.Break -> Break
  | Hir.Continue -> Continue

let rec to_hir_mir_expression (expression : mir_expression) : Hir.expression =
  { type_ = expression.type_; node = to_hir_mir_node expression.node }

and to_hir_mir_node = function
  | Literal value -> Hir.Literal value
  | Variable name -> Hir.Variable name
  | Constructor name -> Hir.Constructor name
  | ConstructorValue name -> Hir.ConstructorValue name
  | List items -> Hir.List (List.map to_hir_mir_expression items)
  | MapLiteral entries ->
      Hir.MapLiteral
        (List.map
           (fun (k, v) ->
             (to_hir_mir_expression k, to_hir_mir_expression v))
           entries)
  | SetLiteral items -> Hir.SetLiteral (List.map to_hir_mir_expression items)
  | ArrayLiteral items ->
      Hir.ArrayLiteral (List.map to_hir_mir_expression items)
  | Tuple items -> Hir.Tuple (List.map to_hir_mir_expression items)
  | Call (callee, arguments) ->
      Hir.Call
        (to_hir_mir_expression callee, List.map to_hir_mir_argument arguments)
  | CallIndirect (callee, arguments) ->
      Hir.CallIndirect
        (to_hir_mir_expression callee, List.map to_hir_mir_argument arguments)
  | Closure closure -> Hir.Closure (to_hir_mir_closure_decl closure)
  | Field (record, field) -> Hir.Field (to_hir_mir_expression record, field)
  | Binary (operator, left, right) ->
      Hir.Binary
        (operator, to_hir_mir_expression left, to_hir_mir_expression right)
  | Unary (operator, operand) ->
      Hir.Unary (operator, to_hir_mir_expression operand)
  | Conditional (condition, then_value, else_value) ->
      Hir.Conditional
        ( to_hir_mir_expression condition,
          to_hir_mir_expression then_value,
          to_hir_mir_expression else_value )
  | Match (scrutinee, cases) ->
      Hir.Match (to_hir_mir_expression scrutinee, List.map to_hir_mir_case cases)
  | Raise value -> Hir.Raise (to_hir_mir_expression value)
  | Try (body, cases) ->
      Hir.Try
        (List.map to_hir_mir_statement body, List.map to_hir_mir_case cases)
  | TryFinally (body, cases, finalizer) ->
      Hir.TryFinally
        ( List.map to_hir_mir_statement body,
          List.map to_hir_mir_case cases,
          List.map to_hir_mir_statement finalizer )
  | FString parts -> Hir.FString (List.map to_hir_mir_fstring_part parts)
  | Index (collection, index) ->
      Hir.Index (to_hir_mir_expression collection, to_hir_mir_expression index)

and to_hir_mir_argument (argument : mir_argument) : Hir.argument =
  { name = argument.name; value = to_hir_mir_expression argument.value }

and to_hir_mir_fstring_part = function
  | FLiteral value -> Hir.FLiteral value
  | FExpression expression -> Hir.FExpression (to_hir_mir_expression expression)

and to_hir_mir_case (case : mir_case) : Hir.case =
  {
    Hir.pattern = case.pattern;
    guard = Option.map to_hir_mir_expression case.guard;
    body = List.map to_hir_mir_statement case.body;
    span = case.span;
  }

and to_hir_mir_closure_decl (closure : mir_closure_decl) : Hir.closure_decl =
  {
    Hir.closure_type_params = closure.closure_type_params;
    Hir.closure_type_constraints = closure.closure_type_constraints;
    Hir.closure_type_constraint_args = closure.closure_type_constraint_args;
    Hir.closure_params =
      List.map
        (fun (name, type_, default) ->
          (name, type_, Option.map to_hir_mir_expression default))
        closure.closure_params;
    Hir.closure_mutable_params = closure.closure_mutable_params;
    closure_return = closure.closure_return;
    closure_body = List.map to_hir_mir_statement closure.closure_body;
    closure_captures = closure.closure_captures;
  }

and to_hir_mir_statement = function
  | Expr expression -> Hir.Expr (to_hir_mir_expression expression)
  | Let let_decl ->
      Hir.Let
        {
          let_name = let_decl.let_name;
          let_type = let_decl.let_type;
          let_value = to_hir_mir_expression let_decl.let_value;
          let_mutable = let_decl.let_mutable;
          let_recursive = let_decl.let_recursive;
          let_span = let_decl.let_span;
        }
  | Assign (name, value, span) ->
      Hir.Assign (name, to_hir_mir_expression value, span)
  | FieldAssign (name, field, value, span) ->
      Hir.FieldAssign (name, field, to_hir_mir_expression value, span)
  | NestedFieldAssign (name, field_path, value, span) ->
      Hir.NestedFieldAssign (name, field_path, to_hir_mir_expression value, span)
  | IndexAssign (name, index, value, span) ->
      Hir.IndexAssign
        (name, to_hir_mir_expression index, to_hir_mir_expression value, span)
  | Return (value, span) ->
      Hir.Return (Option.map to_hir_mir_expression value, span)
  | If if_stmt ->
      Hir.If
        {
          condition = to_hir_mir_expression if_stmt.condition;
          then_body = List.map to_hir_mir_statement if_stmt.then_body;
          elifs =
            List.map
              (fun (condition, body) ->
                ( to_hir_mir_expression condition,
                  List.map to_hir_mir_statement body ))
              if_stmt.elifs;
          else_body =
            Option.map (List.map to_hir_mir_statement) if_stmt.else_body;
          if_span = if_stmt.if_span;
        }
  | While (condition, body, span) ->
      Hir.While
        ( to_hir_mir_expression condition,
          List.map to_hir_mir_statement body,
          span )
  | For (name, collection, body, span) ->
      Hir.For
        ( name,
          to_hir_mir_expression collection,
          List.map to_hir_mir_statement body,
          span )
  | With (capabilities, body, span) ->
      Hir.With (capabilities, List.map to_hir_mir_statement body, span)
  | Borrow (name, mutable_, region, body, span) ->
      Hir.Borrow (name, mutable_, region, List.map to_hir_mir_statement body, span)
  | SpawnScope (body, span) ->
      Hir.SpawnScope (List.map to_hir_mir_statement body, span)
  | Select (cases, span) ->
      Hir.Select
        ( List.map
            (fun (case : mir_select_case) ->
              {
                Hir.select_kind = case.select_kind;
                Hir.select_name = case.select_name;
                Hir.select_expr =
                  Option.map to_hir_mir_expression case.select_expr;
                Hir.select_body =
                  List.map to_hir_mir_statement case.select_body;
                Hir.select_span = case.select_span;
              })
            cases,
          span )
  | Phi phi -> Hir.Expr { type_ = None; node = Hir.Variable phi.phi_target }
  | Errdefer body -> Hir.Errdefer (List.map to_hir_mir_statement body)
  | Break -> Hir.Break
  | Continue -> Hir.Continue

