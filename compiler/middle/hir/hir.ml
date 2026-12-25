type expression = { type_ : Check_types.ty option; node : expression_node }

and expression_node =
  | Literal of Ast.literal
  | Variable of Ast.ident
  | Constructor of Ast.ident
  | ConstructorValue of Ast.ident
  | List of expression list
  | MapLiteral of (expression * expression) list
  | SetLiteral of expression list
  | ArrayLiteral of expression list
  | Tuple of expression list
  | Call of expression * argument list
  | CallIndirect of expression * argument list
  | Closure of closure_decl
  | Field of expression * Ast.ident
  | Binary of Ast.binary_op * expression * expression
  | Unary of Ast.unary_op * expression
  | Conditional of expression * expression * expression
  | Match of expression * case list
  | Raise of expression
  | Try of statement list * case list
  | TryFinally of statement list * case list * statement list
  | FString of fstring_part list
  | Index of expression * expression

and argument = { name : Ast.ident option; value : expression }
and fstring_part = FLiteral of string | FExpression of expression

and case = {
  pattern : Ast.pattern;
  guard : expression option;
  body : statement list;
  span : Span.t option;
}

and closure_decl = {
  closure_type_params : Ast.ident list;
  closure_type_constraints : (Ast.ident * Ast.ident list) list;
  closure_type_constraint_args :
    (Ast.ident * Ast.ident * Check_types.ty list) list;
  closure_params : (Ast.ident * Ast.type_expr * expression option) list;
  closure_mutable_params : Ast.ident list;
  closure_return : Ast.type_expr option;
  closure_body : statement list;
  closure_captures : Ast.ident list;
}

and statement =
  | Expr of expression
  | Let of let_decl
  | Assign of Ast.ident * expression * Span.t option
  | FieldAssign of Ast.ident * Ast.ident * expression * Span.t option
  | NestedFieldAssign of Ast.ident * Ast.ident list * expression * Span.t option
  | IndexAssign of Ast.ident * expression * expression * Span.t option
  | Return of expression option * Span.t option
  | If of if_stmt
  | While of expression * statement list * Span.t option
  | For of Ast.ident * expression * statement list * Span.t option
  | With of (Ast.ident * Ast.type_expr) list * statement list * Span.t option
  | Borrow of
      Ast.ident * bool * Ast.ident option * statement list * Span.t option
  | SpawnScope of statement list * Span.t option
  | Select of select_case list * Span.t option
  | Errdefer of statement list
  | Break
  | Continue

and select_case = {
  select_kind : Ast.select_kind;
  select_name : Ast.ident option;
  select_expr : expression option;
  select_body : statement list;
  select_span : Span.t option;
}

and let_decl = {
  let_name : Ast.ident;
  let_type : Ast.type_expr option;
  let_value : expression;
  let_mutable : bool;
  let_recursive : bool;
  let_span : Span.t option;
}

and if_stmt = {
  condition : expression;
  then_body : statement list;
  elifs : (expression * statement list) list;
  else_body : statement list option;
  if_span : Span.t option;
}

let rec lower expression =
  let node =
    match expression with
    | Ast.Literal value -> Literal value
    | Ast.Variable name -> Variable name
    | Ast.Constructor name -> Constructor name
    | Ast.ConstructorValue name -> ConstructorValue name
    | Ast.List items -> List (List.map lower items)
    | Ast.MapLiteral entries ->
        MapLiteral (List.map (fun (k, v) -> (lower k, lower v)) entries)
    | Ast.SetLiteral items -> SetLiteral (List.map lower items)
    | Ast.ArrayLiteral items -> ArrayLiteral (List.map lower items)
    | Ast.Tuple items -> Tuple (List.map lower items)
    | Ast.Call (callee, arguments) ->
        Call (lower callee, List.map lower_argument arguments)
    | Ast.CallIndirect (callee, arguments) ->
        CallIndirect (lower callee, List.map lower_argument arguments)
    | Ast.Closure closure -> Closure (lower_closure closure)
    | Ast.Field (record, field) -> Field (lower record, field)
    | Ast.Binary (operator, left, right) ->
        Binary (operator, lower left, lower right)
    | Ast.Unary (operator, operand) -> Unary (operator, lower operand)
    | Ast.Conditional (condition, then_value, else_value) ->
        Conditional (lower condition, lower then_value, lower else_value)
    | Ast.Match (scrutinee, cases) ->
        Match (lower scrutinee, List.map lower_case cases)
    | Ast.Raise value -> Raise (lower value)
    | Ast.Try (body, cases) ->
        Try (List.map lower_statement body, List.map lower_case cases)
    | Ast.TryFinally (body, cases, finalizer) ->
        TryFinally
          ( List.map lower_statement body,
            List.map lower_case cases,
            List.map lower_statement finalizer )
    | Ast.FString parts -> FString (List.map lower_fstring_part parts)
    | Ast.Index (collection, index) -> Index (lower collection, lower index)
    | Ast.Propagate _ ->
        (* The checker rewrites `?` to a match before HIR lowering
           in the real pipeline; reaching here means unchecked Ast
           was lowered directly, which has no typed meaning. *)
        failwith "internal: propagate reached unchecked HIR lowering"
  in
  (* Unchecked lowering carries no types: typed Hir for checked programs
     is built structurally by Check_synthetic.typed_*; this entry point
     is for plain Ast (tests, roundtrips) and never consults a table. *)
  { type_ = None; node }

and lower_argument argument =
  { name = argument.Ast.name; value = lower argument.Ast.value }

and lower_fstring_part = function
  | Ast.FLiteral value -> FLiteral value
  | Ast.FExpression expression -> FExpression (lower expression)

and lower_case (case : Ast.case) =
  {
    pattern = case.pattern;
    guard = Option.map lower case.guard;
    body = List.map lower_statement case.body;
    span = case.span;
  }

and lower_closure (closure : Ast.closure_decl) =
  {
    closure_params =
      List.map
        (fun (name, type_, default) -> (name, type_, Option.map lower default))
        closure.closure_params;
    closure_mutable_params = closure.closure_mutable_params;
    closure_return = closure.closure_return;
    closure_body = List.map lower_statement closure.closure_body;
    closure_captures = closure.closure_captures;
    closure_type_params = closure.closure_type_params;
    closure_type_constraints = closure.closure_type_param_constraints;
    (* Unchecked lowering has no environment to resolve constraint
       argument types; typed lowering (Check_synthetic) fills them. *)
    closure_type_constraint_args = [];
  }

and lower_statement = function
  | Ast.Expr expression -> Expr (lower expression)
  | Ast.Let let_decl ->
      Let
        {
          let_name = let_decl.let_name;
          let_type = let_decl.let_type;
          let_value = lower let_decl.let_value;
          let_mutable = let_decl.let_mutable;
          let_recursive = let_decl.let_recursive;
          let_span = let_decl.let_span;
        }
  | Ast.Assign (name, value, span) -> Assign (name, lower value, span)
  | Ast.FieldAssign (name, field, value, span) ->
      FieldAssign (name, field, lower value, span)
  | Ast.NestedFieldAssign (name, field_path, value, span) ->
      NestedFieldAssign (name, field_path, lower value, span)
  | Ast.IndexAssign (name, index, value, span) ->
      IndexAssign (name, lower index, lower value, span)
  | Ast.Return (value, span) -> Return (Option.map lower value, span)
  | Ast.If if_stmt ->
      If
        {
          condition = lower if_stmt.condition;
          then_body = List.map lower_statement if_stmt.then_body;
          elifs =
            List.map
              (fun (condition, body) ->
                (lower condition, List.map lower_statement body))
              if_stmt.elifs;
          else_body = Option.map (List.map lower_statement) if_stmt.else_body;
          if_span = if_stmt.if_span;
        }
  | Ast.Break -> Break
  | Ast.Continue -> Continue
  | Ast.While (condition, body, span) ->
      While (lower condition, List.map lower_statement body, span)
  | Ast.For (name, collection, body, span) ->
      For (name, lower collection, List.map lower_statement body, span)
  | Ast.With (capabilities, body, span) ->
      With (capabilities, List.map lower_statement body, span)
  | Ast.Borrow (name, mutable_, region, body, span) ->
      Borrow (name, mutable_, region, List.map lower_statement body, span)
  | Ast.SpawnScope (body, span) ->
      SpawnScope (List.map lower_statement body, span)
  | Ast.Select (cases, span) ->
      Select
        ( List.map
            (fun (case : Ast.select_case) ->
              {
                select_kind = case.Ast.select_kind;
                select_name = case.Ast.select_name;
                select_expr = Option.map lower case.Ast.select_expr;
                select_body = List.map lower_statement case.Ast.select_body;
                select_span = case.Ast.select_span;
              })
            cases,
          span )
  | Ast.Errdefer body -> Errdefer (List.map lower_statement body)

let lower_with_type type_ expression =
  let lowered = lower expression in
  { lowered with type_ = Some type_ }

let rec to_ast expression =
  let ast =
    match expression.node with
    | Literal value -> Ast.Literal value
    | Variable name -> Ast.Variable name
    | Constructor name -> Ast.Constructor name
    | ConstructorValue name -> Ast.ConstructorValue name
    | List items -> Ast.List (List.map to_ast items)
    | MapLiteral entries ->
        Ast.MapLiteral (List.map (fun (k, v) -> (to_ast k, to_ast v)) entries)
    | SetLiteral items -> Ast.SetLiteral (List.map to_ast items)
    | ArrayLiteral items -> Ast.ArrayLiteral (List.map to_ast items)
    | Tuple items -> Ast.Tuple (List.map to_ast items)
    | Call (callee, arguments) ->
        Ast.Call (to_ast callee, List.map to_ast_argument arguments)
    | CallIndirect (callee, arguments) ->
        Ast.CallIndirect (to_ast callee, List.map to_ast_argument arguments)
    | Closure closure -> Ast.Closure (to_ast_closure closure)
    | Field (record, field) -> Ast.Field (to_ast record, field)
    | Binary (operator, left, right) ->
        Ast.Binary (operator, to_ast left, to_ast right)
    | Unary (operator, operand) -> Ast.Unary (operator, to_ast operand)
    | Conditional (condition, then_value, else_value) ->
        Ast.Conditional (to_ast condition, to_ast then_value, to_ast else_value)
    | Match (scrutinee, cases) ->
        Ast.Match (to_ast scrutinee, List.map to_ast_case cases)
    | Raise value -> Ast.Raise (to_ast value)
    | Try (body, cases) ->
        Ast.Try (List.map to_ast_statement body, List.map to_ast_case cases)
    | TryFinally (body, cases, finalizer) ->
        Ast.TryFinally
          ( List.map to_ast_statement body,
            List.map to_ast_case cases,
            List.map to_ast_statement finalizer )
    | FString parts -> Ast.FString (List.map to_ast_fstring_part parts)
    | Index (collection, index) -> Ast.Index (to_ast collection, to_ast index)
  in
  (* Ast carries no types; stripping Hir to Ast is lossy by design. Codegen
     consumes Hir/MIR nodes directly and never re-lowers a stripped Ast to
     recover types through the identity table. *)
  ast

and to_ast_argument argument =
  { Ast.name = argument.name; value = to_ast argument.value }

and to_ast_fstring_part = function
  | FLiteral value -> Ast.FLiteral value
  | FExpression expression -> Ast.FExpression (to_ast expression)

and to_ast_case (case : case) =
  {
    Ast.pattern = case.pattern;
    guard = Option.map to_ast case.guard;
    body = List.map to_ast_statement case.body;
    span = case.span;
  }

and to_ast_closure (closure : closure_decl) =
  {
    Ast.closure_type_params = closure.closure_type_params;
    Ast.closure_type_param_constraints = closure.closure_type_constraints;
    Ast.closure_type_param_constraint_args =
      List.map
        (fun (param, cname, tys) ->
          (param, cname, List.map Check_types.checked_type_to_ast tys))
        closure.closure_type_constraint_args;
    Ast.closure_params =
      List.map
        (fun (name, type_, default) -> (name, type_, Option.map to_ast default))
        closure.closure_params;
    Ast.closure_mutable_params = closure.closure_mutable_params;
    closure_return = closure.closure_return;
    closure_body = List.map to_ast_statement closure.closure_body;
    closure_captures = closure.closure_captures;
  }

and to_ast_statement = function
  | Expr expression -> Ast.Expr (to_ast expression)
  | Let let_decl ->
      Ast.Let
        {
          let_name = let_decl.let_name;
          let_type = let_decl.let_type;
          let_value = to_ast let_decl.let_value;
          let_mutable = let_decl.let_mutable;
          let_recursive = let_decl.let_recursive;
          let_span = let_decl.let_span;
        }
  | Assign (name, value, span) -> Ast.Assign (name, to_ast value, span)
  | FieldAssign (name, field, value, span) ->
      Ast.FieldAssign (name, field, to_ast value, span)
  | NestedFieldAssign (name, field_path, value, span) ->
      Ast.NestedFieldAssign (name, field_path, to_ast value, span)
  | IndexAssign (name, index, value, span) ->
      Ast.IndexAssign (name, to_ast index, to_ast value, span)
  | Return (value, span) -> Ast.Return (Option.map to_ast value, span)
  | If if_stmt ->
      Ast.If
        {
          condition = to_ast if_stmt.condition;
          then_body = List.map to_ast_statement if_stmt.then_body;
          elifs =
            List.map
              (fun (condition, body) ->
                (to_ast condition, List.map to_ast_statement body))
              if_stmt.elifs;
          else_body = Option.map (List.map to_ast_statement) if_stmt.else_body;
          if_span = if_stmt.if_span;
        }
  | Break -> Ast.Break
  | Continue -> Ast.Continue
  | While (condition, body, span) ->
      Ast.While (to_ast condition, List.map to_ast_statement body, span)
  | For (name, collection, body, span) ->
      Ast.For (name, to_ast collection, List.map to_ast_statement body, span)
  | With (capabilities, body, span) ->
      Ast.With (capabilities, List.map to_ast_statement body, span)
  | Borrow (name, mutable_, region, body, span) ->
      Ast.Borrow (name, mutable_, region, List.map to_ast_statement body, span)
  | SpawnScope (body, span) ->
      Ast.SpawnScope (List.map to_ast_statement body, span)
  | Select (cases, span) ->
      Ast.Select
        ( List.map
            (fun (case : select_case) ->
              {
                Ast.select_kind = case.select_kind;
                Ast.select_name = case.select_name;
                Ast.select_expr = Option.map to_ast case.select_expr;
                Ast.select_body = List.map to_ast_statement case.select_body;
                Ast.select_span = case.select_span;
              })
            cases,
          span )
  | Errdefer body -> Ast.Errdefer (List.map to_ast_statement body)

let roundtrip expression = to_ast (lower expression)
let roundtrip_statement statement = to_ast_statement (lower_statement statement)

let roundtrip_block statements =
  List.map to_ast_statement (List.map lower_statement statements)

let type_of expression = expression.type_
