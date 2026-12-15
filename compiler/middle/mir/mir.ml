type mir_expression = {
  type_ : Check_types.ty option;
  node : mir_expression_node;
}

and mir_expression_node =
  | Literal of Ast.literal
  | Variable of Ast.ident
  | Constructor of Ast.ident
  | ConstructorValue of Ast.ident
  | List of mir_expression list
  | Tuple of mir_expression list
  | Call of mir_expression * mir_argument list
  | CallIndirect of mir_expression * mir_argument list
  | Closure of mir_closure_decl
  | Field of mir_expression * Ast.ident
  | Binary of Ast.binary_op * mir_expression * mir_expression
  | Unary of Ast.unary_op * mir_expression
  | Conditional of mir_expression * mir_expression * mir_expression
  | Match of mir_expression * mir_case list
  | Raise of mir_expression
  | Try of mir_statement list * mir_case list
  | TryFinally of mir_statement list * mir_case list * mir_statement list
  | FString of mir_fstring_part list
  | Index of mir_expression * mir_expression

and mir_argument = { name : Ast.ident option; value : mir_expression }
and mir_fstring_part = FLiteral of string | FExpression of mir_expression

and mir_case = {
  pattern : Ast.pattern;
  guard : mir_expression option;
  body : mir_statement list;
  span : Span.t option;
}

and mir_closure_decl = {
  closure_params : (Ast.ident * Ast.type_expr * mir_expression option) list;
  closure_return : Ast.type_expr option;
  closure_body : mir_statement list;
  closure_captures : Ast.ident list;
}

and mir_phi = { phi_target : Ast.ident; phi_inputs : (string * Ast.ident) list }

and mir_statement =
  | Expr of mir_expression
  | Phi of mir_phi
  | Let of mir_let_decl
  | Assign of Ast.ident * mir_expression * Span.t option
  | FieldAssign of Ast.ident * Ast.ident * mir_expression * Span.t option
  | NestedFieldAssign of
      Ast.ident * Ast.ident list * mir_expression * Span.t option
  | IndexAssign of Ast.ident * mir_expression * mir_expression * Span.t option
  | Return of mir_expression option * Span.t option
  | If of mir_if_stmt
  | While of mir_expression * mir_statement list * Span.t option
  | For of Ast.ident * mir_expression * mir_statement list * Span.t option
  | With of
      (Ast.ident * Ast.type_expr) list * mir_statement list * Span.t option
  | Errdefer of mir_statement list

and mir_let_decl = {
  let_name : Ast.ident;
  let_type : Ast.type_expr option;
  let_value : mir_expression;
  let_mutable : bool;
  let_recursive : bool;
  let_span : Span.t option;
}

and mir_if_stmt = {
  condition : mir_expression;
  then_body : mir_statement list;
  elifs : (mir_expression * mir_statement list) list;
  else_body : mir_statement list option;
  if_span : Span.t option;
}

type mir_block = mir_statement list

type expression = mir_expression
and statement = mir_statement
and case = mir_case
and closure_decl = mir_closure_decl
and block = mir_block

type converted_param = { name : Ast.ident; default : mir_expression option }

type converted_closure = {
  params : converted_param list;
  body : mir_block;
  environment : Ast.ident list;
}

type event =
  | Expression_value
  | List_item
  | Tuple_item
  | Call_callee
  | Call_argument
  | Closure_default
  | Closure_body
  | Field_value
  | Binary_left
  | Binary_right
  | Unary_operand
  | Conditional_condition
  | Conditional_then
  | Conditional_else
  | Match_scrutinee
  | Match_guard
  | Match_body
  | Exception_value
  | Try_body
  | Try_guard
  | Try_case
  | Finalizer
  | FString_expression
  | Index_collection
  | Index_value

let bool_literal value : mir_expression =
  { type_ = None; node = Literal (Ast.BoolLiteral value) }

let fresh_depth = ref 0
let fresh_counter = ref 0

let fresh_temp prefix =
  incr fresh_counter;
  "$" ^ prefix ^ string_of_int !fresh_counter

let with_fresh_counter f =
  if !fresh_depth = 0 then (
    fresh_counter := 0;
    incr fresh_depth;
    let result =
      try f ()
      with exn ->
        decr fresh_depth;
        raise exn
    in
    decr fresh_depth;
    result)
  else f ()

let temp_let name value let_mutable : mir_statement =
  Let
    {
      let_name = name;
      let_type = None;
      let_value = value;
      let_mutable;
      let_recursive = false;
      let_span = None;
    }

let mir_var name : mir_expression = { type_ = None; node = Variable name }

let mir_int_literal value : mir_expression =
  { type_ = None; node = Literal (Ast.IntLiteral value) }

let mir_binary operator left right : mir_expression =
  { type_ = None; node = Binary (operator, left, right) }

let mir_call callee arguments : mir_expression =
  { type_ = None; node = Call (callee, arguments) }

let mir_index collection index : mir_expression =
  { type_ = None; node = Index (collection, index) }

let closure_captures (closure : Hir.closure_decl) =
  let param_names =
    List.map (fun (name, _, _) -> name) closure.Hir.closure_params
  in
  List.sort_uniq String.compare
    (List.filter
       (fun name -> not (List.mem name param_names))
       closure.Hir.closure_captures)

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
  | List items | Tuple items -> List.concat_map (free_expression bound) items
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
  | Phi phi ->
      ( List.filter
          (fun name -> not (List.mem name bound))
          (List.map snd phi.phi_inputs),
        bound )
  | Errdefer body -> (free_block bound body, bound)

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
      While (lower_mir_expression condition, lower_mir_block body, span)
  | For (name, collection, body, span) ->
      For (name, lower_mir_expression collection, lower_mir_block body, span)
  | With (capabilities, body, span) ->
      With (capabilities, lower_mir_block body, span)
  | Phi phi -> Phi phi
  | Errdefer body -> Errdefer (lower_mir_block body)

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
  [
    temp_let list_name collection false;
    temp_let index_name (mir_int_literal "0") true;
    While (condition, [ item ] @ body @ [ increment ], span);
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

let rec expression_order expression =
  let concat_map transform items = List.concat (List.map transform items) in
  let own = [ Expression_value ] in
  match expression.Hir.node with
  | Hir.Literal _ | Hir.Variable _ | Hir.Constructor _ | Hir.ConstructorValue _
    ->
      own
  | Hir.List items ->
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

let rec of_hir_expression (expression : Hir.expression) : mir_expression =
  { type_ = expression.Hir.type_; node = of_hir_node expression.Hir.node }

and of_hir_node = function
  | Hir.Literal value -> Literal value
  | Hir.Variable name -> Variable name
  | Hir.Constructor name -> Constructor name
  | Hir.ConstructorValue name -> ConstructorValue name
  | Hir.List items -> List (List.map of_hir_expression items)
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
    closure_params =
      List.map
        (fun (name, type_, default) ->
          (name, type_, Option.map of_hir_expression default))
        closure.Hir.closure_params;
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
  | Hir.Errdefer body -> Errdefer (List.map of_hir_statement body)

let rec to_hir_mir_expression (expression : mir_expression) : Hir.expression =
  { type_ = expression.type_; node = to_hir_mir_node expression.node }

and to_hir_mir_node = function
  | Literal value -> Hir.Literal value
  | Variable name -> Hir.Variable name
  | Constructor name -> Hir.Constructor name
  | ConstructorValue name -> Hir.ConstructorValue name
  | List items -> Hir.List (List.map to_hir_mir_expression items)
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
    Hir.closure_params =
      List.map
        (fun (name, type_, default) ->
          (name, type_, Option.map to_hir_mir_expression default))
        closure.closure_params;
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
  | Phi phi -> Hir.Expr { type_ = None; node = Hir.Variable phi.phi_target }
  | Errdefer body -> Hir.Errdefer (List.map to_hir_mir_statement body)

let rec erase_expression_types (expression : mir_expression) : mir_expression =
  { type_ = None; node = erase_node expression.node }

and erase_node = function
  | (Literal _ | Variable _ | Constructor _ | ConstructorValue _) as node ->
      node
  | List items -> List (List.map erase_expression_types items)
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
  | Phi phi -> Phi phi
  | Errdefer body -> Errdefer (List.map erase_statement_types body)

let erase_block_types statements = List.map erase_statement_types statements

let int_literal_value = function
  | Literal (Ast.IntLiteral raw) -> Int64.of_string_opt raw
  | _ -> None

let checked_add_int64 a b =
  if
    (b > 0L && a > Int64.sub Int64.max_int b)
    || (b < 0L && a < Int64.sub Int64.min_int b)
  then None
  else Some (Int64.add a b)

let checked_sub_int64 a b =
  if
    (b < 0L && a > Int64.add Int64.max_int b)
    || (b > 0L && a < Int64.add Int64.min_int b)
  then None
  else Some (Int64.sub a b)

let checked_mul_int64 a b =
  if a = 0L || b = 0L then Some 0L
  else if a = 1L then Some b
  else if b = 1L then Some a
  else if a = -1L then if b = Int64.min_int then None else Some (Int64.neg b)
  else if b = -1L then if a = Int64.min_int then None else Some (Int64.neg a)
  else if a = Int64.min_int || b = Int64.min_int then None
  else
    let result = Int64.mul a b in
    if Int64.div result a <> b then None else Some result

let fold_int_result type_ value : mir_expression =
  { type_; node = Literal (Ast.IntLiteral (Int64.to_string value)) }

let fold_bool_result type_ value : mir_expression =
  { type_; node = Literal (Ast.BoolLiteral value) }

let with_type_of expression folded =
  match expression.type_ with
  | Some _ -> { folded with type_ = expression.type_ }
  | None -> folded

let fold_expression (expression : mir_expression) : mir_expression =
  match expression.node with
  | Binary (Ast.And, left, right) -> (
      match left.node with
      | Literal (Ast.BoolLiteral true) -> with_type_of expression right
      | Literal (Ast.BoolLiteral false) ->
          fold_bool_result expression.type_ false
      | _ -> expression)
  | Binary (Ast.Or, left, right) -> (
      match left.node with
      | Literal (Ast.BoolLiteral true) -> fold_bool_result expression.type_ true
      | Literal (Ast.BoolLiteral false) -> with_type_of expression right
      | _ -> expression)
  | Binary (operator, left, right) -> (
      match (int_literal_value left.node, int_literal_value right.node) with
      | Some a, Some b -> (
          match operator with
          | Ast.Add -> (
              match checked_add_int64 a b with
              | Some value -> fold_int_result expression.type_ value
              | None -> expression)
          | Ast.Subtract -> (
              match checked_sub_int64 a b with
              | Some value -> fold_int_result expression.type_ value
              | None -> expression)
          | Ast.Multiply -> (
              match checked_mul_int64 a b with
              | Some value -> fold_int_result expression.type_ value
              | None -> expression)
          | Ast.Equal -> fold_bool_result expression.type_ (Int64.equal a b)
          | Ast.NotEqual ->
              fold_bool_result expression.type_ (Int64.compare a b <> 0)
          | Ast.Less -> fold_bool_result expression.type_ (Int64.compare a b < 0)
          | Ast.LessEqual ->
              fold_bool_result expression.type_ (Int64.compare a b <= 0)
          | Ast.Greater ->
              fold_bool_result expression.type_ (Int64.compare a b > 0)
          | Ast.GreaterEqual ->
              fold_bool_result expression.type_ (Int64.compare a b >= 0)
          | Ast.Divide | Ast.Modulo | Ast.And | Ast.Or | Ast.In -> expression)
      | _ -> (
          match (left.node, right.node) with
          | Literal (Ast.BoolLiteral a), Literal (Ast.BoolLiteral b) -> (
              match operator with
              | Ast.Equal -> fold_bool_result expression.type_ (a = b)
              | Ast.NotEqual -> fold_bool_result expression.type_ (a <> b)
              | _ -> expression)
          | _ -> expression))
  | Unary (Ast.Not, operand) -> (
      match operand.node with
      | Literal (Ast.BoolLiteral value) ->
          fold_bool_result expression.type_ (not value)
      | _ -> expression)
  | Unary (Ast.Negate, operand) -> (
      match int_literal_value operand.node with
      | Some value when value <> Int64.min_int ->
          fold_int_result expression.type_ (Int64.neg value)
      | _ -> expression)
  | Conditional (condition, then_value, else_value) -> (
      match condition.node with
      | Literal (Ast.BoolLiteral true) -> with_type_of expression then_value
      | Literal (Ast.BoolLiteral false) -> with_type_of expression else_value
      | _ -> expression)
  | _ -> expression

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
  | While (_, body, _) | With (_, body, _) | Errdefer body ->
      bound_names_block body
  | For (name, _, body, _) -> name :: bound_names_block body
  | Phi _ -> []

and bound_names_block statements =
  List.concat_map bound_names_statement statements

let rec inline_expression_size (expression : mir_expression) =
  1
  +
  match expression.node with
  | Literal _ | Variable _ | Constructor _ | ConstructorValue _ -> 0
  | List items | Tuple items ->
      List.fold_left
        (fun total item -> total + inline_expression_size item)
        0 items
  | Call (callee, arguments) | CallIndirect (callee, arguments) ->
      inline_expression_size callee
      + List.fold_left
          (fun total argument -> total + inline_expression_size argument.value)
          0 arguments
  | Closure closure ->
      List.fold_left
        (fun total (_, _, default) ->
          total
          +
          match default with
          | None -> 0
          | Some default -> inline_expression_size default)
        0 closure.closure_params
      + List.fold_left
          (fun total statement -> total + inline_statement_size statement)
          0 closure.closure_body
  | Field (record, _) -> inline_expression_size record
  | Binary (_, left, right) ->
      inline_expression_size left + inline_expression_size right
  | Unary (_, operand) -> inline_expression_size operand
  | Conditional (condition, then_value, else_value) ->
      inline_expression_size condition
      + inline_expression_size then_value
      + inline_expression_size else_value
  | Match (scrutinee, cases) ->
      inline_expression_size scrutinee
      + List.fold_left (fun total case -> total + inline_case_size case) 0 cases
  | Raise value -> inline_expression_size value
  | Try (body, cases) ->
      List.fold_left
        (fun total statement -> total + inline_statement_size statement)
        0 body
      + List.fold_left (fun total case -> total + inline_case_size case) 0 cases
  | TryFinally (body, cases, finalizer) ->
      List.fold_left
        (fun total statement -> total + inline_statement_size statement)
        0 body
      + List.fold_left (fun total case -> total + inline_case_size case) 0 cases
      + List.fold_left
          (fun total statement -> total + inline_statement_size statement)
          0 finalizer
  | FString parts ->
      List.fold_left
        (fun total part ->
          total
          +
          match part with
          | FLiteral _ -> 0
          | FExpression expression -> inline_expression_size expression)
        0 parts
  | Index (collection, index) ->
      inline_expression_size collection + inline_expression_size index

and inline_case_size (case : mir_case) =
  (match case.guard with
  | None -> 0
  | Some guard -> inline_expression_size guard)
  + List.fold_left
      (fun total statement -> total + inline_statement_size statement)
      0 case.body

and inline_statement_size = function
  | Expr expression -> inline_expression_size expression
  | Let let_decl -> inline_expression_size let_decl.let_value
  | Assign (_, value, _)
  | FieldAssign (_, _, value, _)
  | NestedFieldAssign (_, _, value, _) ->
      inline_expression_size value
  | IndexAssign (_, index, value, _) ->
      inline_expression_size index + inline_expression_size value
  | Return (value, _) -> (
      match value with None -> 0 | Some value -> inline_expression_size value)
  | If if_stmt -> (
      inline_expression_size if_stmt.condition
      + List.fold_left
          (fun total statement -> total + inline_statement_size statement)
          0 if_stmt.then_body
      + List.fold_left
          (fun total (condition, body) ->
            total
            + inline_expression_size condition
            + List.fold_left
                (fun inner statement -> inner + inline_statement_size statement)
                0 body)
          0 if_stmt.elifs
      +
      match if_stmt.else_body with
      | None -> 0
      | Some body ->
          List.fold_left
            (fun total statement -> total + inline_statement_size statement)
            0 body)
  | While (condition, body, _) ->
      inline_expression_size condition
      + List.fold_left
          (fun total statement -> total + inline_statement_size statement)
          0 body
  | For (_, collection, body, _) ->
      inline_expression_size collection
      + List.fold_left
          (fun total statement -> total + inline_statement_size statement)
          0 body
  | With (_, body, _) | Errdefer body ->
      List.fold_left
        (fun total statement -> total + inline_statement_size statement)
        0 body
  | Phi phi -> 1 + List.length phi.phi_inputs

let rec inline_subst_expression subs expression =
  match expression.node with
  | Variable name -> (
      match List.assoc_opt name subs with
      | Some argument -> Some argument
      | None -> Some expression)
  | Literal _ | Constructor _ | ConstructorValue _ -> Some expression
  | Closure _ -> None
  | List items | Tuple items -> (
      match inline_subst_list subs items with
      | None -> None
      | Some items ->
          Some
            {
              expression with
              node =
                (match expression.node with
                | List _ -> List items
                | _ -> Tuple items);
            })
  | Call (callee, arguments) | CallIndirect (callee, arguments) -> (
      match
        ( inline_subst_expression subs callee,
          inline_subst_arguments subs arguments )
      with
      | Some callee, Some arguments ->
          Some
            {
              expression with
              node =
                (match expression.node with
                | Call _ -> Call (callee, arguments)
                | _ -> CallIndirect (callee, arguments));
            }
      | _ -> None)
  | Field (record, field) -> (
      match inline_subst_expression subs record with
      | Some record -> Some { expression with node = Field (record, field) }
      | None -> None)
  | Binary (operator, left, right) -> (
      match
        (inline_subst_expression subs left, inline_subst_expression subs right)
      with
      | Some left, Some right ->
          Some { expression with node = Binary (operator, left, right) }
      | _ -> None)
  | Unary (operator, operand) -> (
      match inline_subst_expression subs operand with
      | Some operand ->
          Some { expression with node = Unary (operator, operand) }
      | None -> None)
  | Conditional (condition, then_value, else_value) -> (
      match
        ( inline_subst_expression subs condition,
          inline_subst_expression subs then_value,
          inline_subst_expression subs else_value )
      with
      | Some condition, Some then_value, Some else_value ->
          Some
            {
              expression with
              node = Conditional (condition, then_value, else_value);
            }
      | _ -> None)
  | Match (scrutinee, cases) -> (
      match inline_subst_expression subs scrutinee with
      | None -> None
      | Some scrutinee -> (
          match inline_subst_cases subs cases with
          | Some cases ->
              Some { expression with node = Match (scrutinee, cases) }
          | None -> None))
  | Raise value -> (
      match inline_subst_expression subs value with
      | Some value -> Some { expression with node = Raise value }
      | None -> None)
  | Try (body, cases) -> (
      match (inline_subst_block subs body, inline_subst_cases subs cases) with
      | Some body, Some cases ->
          Some { expression with node = Try (body, cases) }
      | _ -> None)
  | TryFinally (body, cases, finalizer) -> (
      match
        ( inline_subst_block subs body,
          inline_subst_cases subs cases,
          inline_subst_block subs finalizer )
      with
      | Some body, Some cases, Some finalizer ->
          Some { expression with node = TryFinally (body, cases, finalizer) }
      | _ -> None)
  | FString parts -> (
      match inline_subst_fstring_parts subs parts with
      | Some parts -> Some { expression with node = FString parts }
      | None -> None)
  | Index (collection, index) -> (
      match
        ( inline_subst_expression subs collection,
          inline_subst_expression subs index )
      with
      | Some collection, Some index ->
          Some { expression with node = Index (collection, index) }
      | _ -> None)

and inline_subst_list subs expressions =
  List.fold_right
    (fun expression acc ->
      match (inline_subst_expression subs expression, acc) with
      | Some expression, Some expressions -> Some (expression :: expressions)
      | _ -> None)
    expressions (Some [])

and inline_subst_arguments subs arguments =
  List.fold_right
    (fun argument acc ->
      match (inline_subst_expression subs argument.value, acc) with
      | Some value, Some arguments -> Some ({ argument with value } :: arguments)
      | _ -> None)
    arguments (Some [])

and inline_subst_fstring_parts subs parts =
  List.fold_right
    (fun part acc ->
      match (inline_subst_fstring_part subs part, acc) with
      | Some part, Some parts -> Some (part :: parts)
      | _ -> None)
    parts (Some [])

and inline_subst_fstring_part subs = function
  | FLiteral value -> Some (FLiteral value)
  | FExpression expression -> (
      match inline_subst_expression subs expression with
      | Some expression -> Some (FExpression expression)
      | None -> None)

and inline_subst_cases subs cases =
  List.fold_right
    (fun case acc ->
      match (inline_subst_case subs case, acc) with
      | Some case, Some cases -> Some (case :: cases)
      | _ -> None)
    cases (Some [])

and inline_subst_case subs case =
  let subs =
    List.filter
      (fun (name, _) -> not (List.mem name (pattern_bound_names case.pattern)))
      subs
  in
  let guard =
    match case.guard with
    | None -> Some None
    | Some guard -> (
        match inline_subst_expression subs guard with
        | Some guard -> Some (Some guard)
        | None -> None)
  in
  match guard with
  | None -> None
  | Some guard -> (
      match inline_subst_block subs case.body with
      | Some body -> Some { case with guard; body }
      | None -> None)

and inline_subst_statement subs = function
  | Expr expression -> (
      match inline_subst_expression subs expression with
      | Some expression -> Some (Expr expression)
      | None -> None)
  | Let let_decl -> (
      let value_subs =
        if let_decl.let_recursive then List.remove_assoc let_decl.let_name subs
        else subs
      in
      match inline_subst_expression value_subs let_decl.let_value with
      | Some let_value -> Some (Let { let_decl with let_value })
      | None -> None)
  | Assign _ | FieldAssign _ | NestedFieldAssign _ | IndexAssign _ -> None
  | Return (value, span) -> (
      match value with
      | None -> Some (Return (None, span))
      | Some value -> (
          match inline_subst_expression subs value with
          | Some value -> Some (Return (Some value, span))
          | None -> None))
  | If if_stmt -> (
      match inline_subst_expression subs if_stmt.condition with
      | None -> None
      | Some condition -> (
          match inline_subst_block subs if_stmt.then_body with
          | None -> None
          | Some then_body -> (
              let elifs =
                List.fold_right
                  (fun (elif_condition, elif_body) acc ->
                    match acc with
                    | None -> None
                    | Some elifs -> (
                        match
                          ( inline_subst_expression subs elif_condition,
                            inline_subst_block subs elif_body )
                        with
                        | Some elif_condition, Some elif_body ->
                            Some ((elif_condition, elif_body) :: elifs)
                        | _ -> None))
                  if_stmt.elifs (Some [])
              in
              match elifs with
              | None -> None
              | Some elifs -> (
                  let else_body =
                    match if_stmt.else_body with
                    | None -> Some None
                    | Some body -> (
                        match inline_subst_block subs body with
                        | Some body -> Some (Some body)
                        | None -> None)
                  in
                  match else_body with
                  | Some else_body ->
                      Some
                        (If
                           {
                             if_stmt with
                             condition;
                             then_body;
                             elifs;
                             else_body;
                           })
                  | None -> None))))
  | While (condition, body, span) -> (
      match
        (inline_subst_expression subs condition, inline_subst_block subs body)
      with
      | Some condition, Some body -> Some (While (condition, body, span))
      | _ -> None)
  | For (name, collection, body, span) -> (
      match inline_subst_expression subs collection with
      | None -> None
      | Some collection -> (
          match inline_subst_block (List.remove_assoc name subs) body with
          | Some body -> Some (For (name, collection, body, span))
          | None -> None))
  | With (capabilities, body, span) -> (
      match inline_subst_block subs body with
      | Some body -> Some (With (capabilities, body, span))
      | None -> None)
  | Phi _ -> None
  | Errdefer body -> (
      match inline_subst_block subs body with
      | Some body -> Some (Errdefer body)
      | None -> None)

and inline_subst_block subs statements =
  let result =
    List.fold_left
      (fun acc statement ->
        match acc with
        | None -> None
        | Some (rev_statements, subs) -> (
            match inline_subst_statement subs statement with
            | None -> None
            | Some statement ->
                let subs =
                  match statement with
                  | Let let_decl -> List.remove_assoc let_decl.let_name subs
                  | _ -> subs
                in
                Some (statement :: rev_statements, subs)))
      (Some ([], subs))
      statements
  in
  match result with
  | Some (rev_statements, _) -> Some (List.rev rev_statements)
  | None -> None

let rec inline_expression_has_return (expression : mir_expression) =
  match expression.node with
  | Match (_, cases) -> List.exists inline_case_has_return cases
  | Try (body, cases) ->
      inline_block_has_return body || List.exists inline_case_has_return cases
  | TryFinally (body, cases, finalizer) ->
      inline_block_has_return body
      || List.exists inline_case_has_return cases
      || inline_block_has_return finalizer
  | _ -> false

and inline_case_has_return (case : mir_case) =
  (match case.guard with
  | None -> false
  | Some guard -> inline_expression_has_return guard)
  || inline_block_has_return case.body

and inline_block_has_return statements =
  List.exists inline_statement_has_return statements

and inline_statement_has_return = function
  | Return _ -> true
  | Expr expression -> inline_expression_has_return expression
  | Let let_decl -> inline_expression_has_return let_decl.let_value
  | Assign (_, value, _)
  | FieldAssign (_, _, value, _)
  | NestedFieldAssign (_, _, value, _) ->
      inline_expression_has_return value
  | IndexAssign (_, index, value, _) ->
      inline_expression_has_return index || inline_expression_has_return value
  | If if_stmt -> (
      inline_block_has_return if_stmt.then_body
      || List.exists
           (fun (condition, body) ->
             inline_expression_has_return condition
             || inline_block_has_return body)
           if_stmt.elifs
      ||
      match if_stmt.else_body with
      | None -> false
      | Some body -> inline_block_has_return body)
  | While (condition, body, _) ->
      inline_expression_has_return condition || inline_block_has_return body
  | With (_, body, _) | Errdefer body -> inline_block_has_return body
  | For (_, collection, body, _) ->
      inline_expression_has_return collection || inline_block_has_return body
  | Phi _ -> false

let inline_candidate let_decl let_value =
  match let_value.node with
  | Closure closure
    when (not let_decl.let_recursive) && closure.closure_captures = [] -> (
      match closure.closure_body with
      | [ Return (Some body, _) ] | [ Expr body ] ->
          let params =
            List.map (fun (name, _, _) -> name) closure.closure_params
          in
          if
            List.length params <= 4
            && List.length params
               = List.length (List.sort_uniq String.compare params)
            && inline_expression_size body <= 16
            && (not (inline_expression_has_return body))
            && not (List.mem let_decl.let_name (free_expression [] body))
          then Some (params, body)
          else None
      | _ -> None)
  | _ -> None

let inline_call (inline_env : (string * (string list * mir_expression)) list)
    (callee : mir_expression) (arguments : mir_argument list) =
  match callee.node with
  | Variable name -> (
      match List.assoc_opt name inline_env with
      | None -> None
      | Some (params, body) ->
          if
            List.length params <> List.length arguments
            || List.exists
                 (fun (argument : mir_argument) -> argument.name <> None)
                 arguments
            || not
                 (List.for_all
                    (fun argument -> pure_expression argument.value)
                    arguments)
          then None
          else
            let arg_free =
              List.concat_map
                (fun argument -> free_expression [] argument.value)
                arguments
            in
            let bound = bound_names_expression body in
            if List.exists (fun name -> List.mem name bound) arg_free then None
            else
              inline_subst_expression
                (List.combine params (List.map (fun a -> a.value) arguments))
                body)
  | _ -> None

let rec optimize_expression_with_env env inline_env
    (expression : mir_expression) : mir_expression =
  match expression.node with
  | Variable name -> (
      match List.assoc_opt name env with
      | Some literal -> literal
      | None -> expression)
  | _ ->
      let node = optimize_node_with_env env inline_env expression.node in
      fold_expression { expression with node }

and optimize_node_with_env env inline_env = function
  | (Literal _ | Variable _ | Constructor _ | ConstructorValue _) as node ->
      node
  | List items ->
      List (List.map (optimize_expression_with_env env inline_env) items)
  | Tuple items ->
      Tuple (List.map (optimize_expression_with_env env inline_env) items)
  | Call (callee, arguments) -> (
      let callee = optimize_expression_with_env env inline_env callee in
      let arguments =
        List.map (optimize_argument_with_env env inline_env) arguments
      in
      match inline_call inline_env callee arguments with
      | Some inlined -> inlined.node
      | None -> Call (callee, arguments))
  | CallIndirect (callee, arguments) ->
      CallIndirect
        ( optimize_expression_with_env env inline_env callee,
          List.map (optimize_argument_with_env env inline_env) arguments )
  | Closure closure ->
      Closure (optimize_closure_with_env env inline_env closure)
  | Field (record, field) ->
      Field (optimize_expression_with_env env inline_env record, field)
  | Binary (operator, left, right) ->
      Binary
        ( operator,
          optimize_expression_with_env env inline_env left,
          optimize_expression_with_env env inline_env right )
  | Unary (operator, operand) ->
      Unary (operator, optimize_expression_with_env env inline_env operand)
  | Conditional (condition, then_value, else_value) ->
      Conditional
        ( optimize_expression_with_env env inline_env condition,
          optimize_expression_with_env env inline_env then_value,
          optimize_expression_with_env env inline_env else_value )
  | Match (scrutinee, cases) ->
      Match
        ( optimize_expression_with_env env inline_env scrutinee,
          List.map (optimize_case_with_env env inline_env) cases )
  | Raise value -> Raise (optimize_expression_with_env env inline_env value)
  | Try (body, cases) ->
      Try
        ( optimize_block_only env inline_env body,
          List.map (optimize_case_with_env env inline_env) cases )
  | TryFinally (body, cases, finalizer) ->
      TryFinally
        ( optimize_block_only env inline_env body,
          List.map (optimize_case_with_env env inline_env) cases,
          optimize_block_only env inline_env finalizer )
  | FString parts ->
      FString (List.map (optimize_fstring_part_with_env env inline_env) parts)
  | Index (collection, index) ->
      Index
        ( optimize_expression_with_env env inline_env collection,
          optimize_expression_with_env env inline_env index )

and optimize_argument_with_env env inline_env (argument : mir_argument) :
    mir_argument =
  {
    argument with
    value = optimize_expression_with_env env inline_env argument.value;
  }

and optimize_fstring_part_with_env env inline_env = function
  | FLiteral value -> FLiteral value
  | FExpression expression ->
      FExpression (optimize_expression_with_env env inline_env expression)

and optimize_case_with_env env inline_env (case : mir_case) : mir_case =
  let pattern_names = pattern_bound_names case.pattern in
  let case_env =
    List.filter (fun (name, _) -> not (List.mem name pattern_names)) env
  in
  let case_inline_env =
    List.filter (fun (name, _) -> not (List.mem name pattern_names)) inline_env
  in
  {
    case with
    guard =
      Option.map
        (optimize_expression_with_env case_env case_inline_env)
        case.guard;
    body = optimize_block_only case_env case_inline_env case.body;
  }

and optimize_closure_with_env env inline_env (closure : mir_closure_decl) :
    mir_closure_decl =
  {
    closure with
    closure_params =
      List.map
        (fun (name, type_, default) ->
          ( name,
            type_,
            Option.map (optimize_expression_with_env env inline_env) default ))
        closure.closure_params;
    closure_body = optimize_block_only [] [] closure.closure_body;
  }

and optimize_statement_with_env env inline_env = function
  | Expr expression ->
      ( Expr (optimize_expression_with_env env inline_env expression),
        env,
        inline_env )
  | Let let_decl ->
      let rhs_env = List.remove_assoc let_decl.let_name env in
      let rhs_inline_env = List.remove_assoc let_decl.let_name inline_env in
      let let_value =
        optimize_expression_with_env rhs_env rhs_inline_env let_decl.let_value
      in
      let env' =
        if let_decl.let_mutable then rhs_env
        else
          match let_value.node with
          | Literal _ -> (let_decl.let_name, let_value) :: rhs_env
          | _ -> rhs_env
      in
      let inline_env' =
        match inline_candidate let_decl let_value with
        | Some candidate -> (let_decl.let_name, candidate) :: rhs_inline_env
        | None -> rhs_inline_env
      in
      (Let { let_decl with let_value }, env', inline_env')
  | Assign (name, value, span) ->
      ( Assign (name, optimize_expression_with_env env inline_env value, span),
        List.remove_assoc name env,
        List.remove_assoc name inline_env )
  | FieldAssign (name, field, value, span) ->
      ( FieldAssign
          (name, field, optimize_expression_with_env env inline_env value, span),
        env,
        inline_env )
  | NestedFieldAssign (name, field_path, value, span) ->
      ( NestedFieldAssign
          ( name,
            field_path,
            optimize_expression_with_env env inline_env value,
            span ),
        env,
        inline_env )
  | IndexAssign (name, index, value, span) ->
      ( IndexAssign
          ( name,
            optimize_expression_with_env env inline_env index,
            optimize_expression_with_env env inline_env value,
            span ),
        env,
        inline_env )
  | Return (value, span) ->
      ( Return
          (Option.map (optimize_expression_with_env env inline_env) value, span),
        env,
        inline_env )
  | If if_stmt ->
      ( If
          {
            if_stmt with
            condition =
              optimize_expression_with_env env inline_env if_stmt.condition;
            then_body = optimize_block_only env inline_env if_stmt.then_body;
            elifs =
              List.map
                (fun (condition, body) ->
                  ( optimize_expression_with_env env inline_env condition,
                    optimize_block_only env inline_env body ))
                if_stmt.elifs;
            else_body =
              Option.map (optimize_block_only env inline_env) if_stmt.else_body;
          },
        env,
        inline_env )
  | While (condition, body, span) ->
      ( While
          ( optimize_expression_with_env env inline_env condition,
            optimize_block_only env inline_env body,
            span ),
        env,
        inline_env )
  | For (name, collection, body, span) ->
      ( For
          ( name,
            optimize_expression_with_env env inline_env collection,
            optimize_block_only
              (List.remove_assoc name env)
              (List.remove_assoc name inline_env)
              body,
            span ),
        env,
        inline_env )
  | With (capabilities, body, span) ->
      ( With (capabilities, optimize_block_only env inline_env body, span),
        env,
        inline_env )
  | Phi phi -> (Phi phi, env, inline_env)
  | Errdefer body ->
      (Errdefer (optimize_block_only env inline_env body), env, inline_env)

and optimize_block_with_env env inline_env statements =
  let optimized, env, inline_env =
    List.fold_left
      (fun (optimized, env, inline_env) statement ->
        let statement, env, inline_env =
          optimize_statement_with_env env inline_env statement
        in
        (optimized @ [ statement ], env, inline_env))
      ([], env, inline_env) statements
  in
  (optimized, env, inline_env)

and optimize_block_only env inline_env statements =
  let optimized, _, _ = optimize_block_with_env env inline_env statements in
  optimized

let optimize_expression expression =
  optimize_expression_with_env [] [] expression

let optimize_statement statement =
  let statement, _, _ = optimize_statement_with_env [] [] statement in
  statement

let optimize_block statements = optimize_block_only [] [] statements
let optimize_case case = optimize_case_with_env [] [] case

type inline_candidate = string list * mir_expression

let single_return_inline params block =
  match block with
  | [ Return (Some body, _) ] | [ Expr body ] ->
      if
        List.length params <= 4
        && List.length params
           = List.length (List.sort_uniq String.compare params)
        && inline_expression_size body <= 16
        && (not (inline_expression_has_return body))
        && List.for_all
             (fun name -> List.mem name params)
             (free_expression [] body)
      then Some (params, body)
      else None
  | _ -> None

let inline_named_key current_module name =
  if String.contains name ':' then name
  else if String.contains name '.' then
    String.concat "::" (String.split_on_char '.' name)
  else current_module ^ "::" ^ name

let rec inline_named_expression_rec bound named current_module expression =
  match expression.node with
  | Call (callee, arguments) -> (
      let callee =
        inline_named_expression_rec bound named current_module callee
      in
      let arguments =
        List.map
          (fun argument ->
            {
              argument with
              value =
                inline_named_expression_rec bound named current_module
                  argument.value;
            })
          arguments
      in
      let inlined =
        match callee.node with
        | Variable name when not (List.mem name bound) -> (
            let key = inline_named_key current_module name in
            match List.assoc_opt key named with
            | Some candidate ->
                inline_call
                  [ (key, candidate) ]
                  { callee with node = Variable key }
                  arguments
            | None -> None)
        | _ -> None
      in
      match inlined with
      | Some inlined -> inlined
      | None -> { expression with node = Call (callee, arguments) })
  | CallIndirect (callee, arguments) ->
      {
        expression with
        node =
          CallIndirect
            ( inline_named_expression_rec bound named current_module callee,
              List.map
                (fun argument ->
                  {
                    argument with
                    value =
                      inline_named_expression_rec bound named current_module
                        argument.value;
                  })
                arguments );
      }
  | Closure closure ->
      {
        expression with
        node =
          Closure
            {
              closure with
              closure_params =
                List.map
                  (fun (name, type_, default) ->
                    ( name,
                      type_,
                      Option.map
                        (inline_named_expression_rec bound named current_module)
                        default ))
                  closure.closure_params;
              closure_body =
                inline_named_block
                  (List.map (fun (name, _, _) -> name) closure.closure_params
                  @ closure.closure_captures)
                  named current_module closure.closure_body;
            };
      }
  | List items | Tuple items ->
      let items =
        List.map (inline_named_expression_rec bound named current_module) items
      in
      {
        expression with
        node =
          (match expression.node with List _ -> List items | _ -> Tuple items);
      }
  | Field (record, field) ->
      {
        expression with
        node =
          Field
            ( inline_named_expression_rec bound named current_module record,
              field );
      }
  | Binary (operator, left, right) ->
      {
        expression with
        node =
          Binary
            ( operator,
              inline_named_expression_rec bound named current_module left,
              inline_named_expression_rec bound named current_module right );
      }
  | Unary (operator, operand) ->
      {
        expression with
        node =
          Unary
            ( operator,
              inline_named_expression_rec bound named current_module operand );
      }
  | Conditional (condition, then_value, else_value) ->
      {
        expression with
        node =
          Conditional
            ( inline_named_expression_rec bound named current_module condition,
              inline_named_expression_rec bound named current_module then_value,
              inline_named_expression_rec bound named current_module else_value
            );
      }
  | Match (scrutinee, cases) ->
      {
        expression with
        node =
          Match
            ( inline_named_expression_rec bound named current_module scrutinee,
              List.map (inline_named_case_rec bound named current_module) cases
            );
      }
  | Raise value ->
      {
        expression with
        node =
          Raise (inline_named_expression_rec bound named current_module value);
      }
  | Try (body, cases) ->
      {
        expression with
        node =
          Try
            ( inline_named_block bound named current_module body,
              List.map (inline_named_case_rec bound named current_module) cases
            );
      }
  | TryFinally (body, cases, finalizer) ->
      {
        expression with
        node =
          TryFinally
            ( inline_named_block bound named current_module body,
              List.map (inline_named_case_rec bound named current_module) cases,
              inline_named_block bound named current_module finalizer );
      }
  | FString parts ->
      {
        expression with
        node =
          FString
            (List.map
               (function
                 | FLiteral value -> FLiteral value
                 | FExpression expression ->
                     FExpression
                       (inline_named_expression_rec bound named current_module
                          expression))
               parts);
      }
  | Index (collection, index) ->
      {
        expression with
        node =
          Index
            ( inline_named_expression_rec bound named current_module collection,
              inline_named_expression_rec bound named current_module index );
      }
  | Literal _ | Variable _ | Constructor _ | ConstructorValue _ -> expression

and inline_named_case_rec bound named current_module case =
  let bound = pattern_bound_names case.pattern @ bound in
  {
    case with
    guard =
      Option.map
        (inline_named_expression_rec bound named current_module)
        case.guard;
    body = inline_named_block bound named current_module case.body;
  }

and inline_named_statement bound named current_module = function
  | Expr expression ->
      ( Expr (inline_named_expression_rec bound named current_module expression),
        bound )
  | Let let_decl ->
      let value_bound =
        if let_decl.let_recursive then let_decl.let_name :: bound else bound
      in
      ( Let
          {
            let_decl with
            let_value =
              inline_named_expression_rec value_bound named current_module
                let_decl.let_value;
          },
        let_decl.let_name :: bound )
  | Assign (name, value, span) ->
      ( Assign
          ( name,
            inline_named_expression_rec bound named current_module value,
            span ),
        bound )
  | FieldAssign (name, field, value, span) ->
      ( FieldAssign
          ( name,
            field,
            inline_named_expression_rec bound named current_module value,
            span ),
        bound )
  | NestedFieldAssign (name, field_path, value, span) ->
      ( NestedFieldAssign
          ( name,
            field_path,
            inline_named_expression_rec bound named current_module value,
            span ),
        bound )
  | IndexAssign (name, index, value, span) ->
      ( IndexAssign
          ( name,
            inline_named_expression_rec bound named current_module index,
            inline_named_expression_rec bound named current_module value,
            span ),
        bound )
  | Return (value, span) ->
      ( Return
          ( Option.map
              (inline_named_expression_rec bound named current_module)
              value,
            span ),
        bound )
  | If if_stmt ->
      ( If
          {
            if_stmt with
            condition =
              inline_named_expression_rec bound named current_module
                if_stmt.condition;
            then_body =
              inline_named_block bound named current_module if_stmt.then_body;
            elifs =
              List.map
                (fun (condition, body) ->
                  ( inline_named_expression_rec bound named current_module
                      condition,
                    inline_named_block bound named current_module body ))
                if_stmt.elifs;
            else_body =
              Option.map
                (inline_named_block bound named current_module)
                if_stmt.else_body;
          },
        bound )
  | While (condition, body, span) ->
      ( While
          ( inline_named_expression_rec bound named current_module condition,
            inline_named_block bound named current_module body,
            span ),
        bound )
  | For (name, collection, body, span) ->
      ( For
          ( name,
            inline_named_expression_rec bound named current_module collection,
            inline_named_block (name :: bound) named current_module body,
            span ),
        bound )
  | With (capabilities, body, span) ->
      ( With
          ( capabilities,
            inline_named_block bound named current_module body,
            span ),
        bound )
  | Phi phi -> (Phi phi, bound)
  | Errdefer body ->
      (Errdefer (inline_named_block bound named current_module body), bound)

and inline_named_block bound named current_module statements =
  let statements, _ =
    List.fold_left
      (fun (statements, bound) statement ->
        let statement, bound =
          inline_named_statement bound named current_module statement
        in
        (statements @ [ statement ], bound))
      ([], bound) statements
  in
  statements

let inline_named_calls ~current_module named block =
  inline_named_block [] named current_module block

let inline_named_expression ~current_module named expression =
  inline_named_expression_rec [] named current_module expression

let inline_named_case ~current_module named case =
  inline_named_case_rec [] named current_module case

let ssa_depth = ref 0
let ssa_counter = ref 0

let with_ssa_counter f =
  if !ssa_depth = 0 then (
    ssa_counter := 0;
    incr ssa_depth;
    let result =
      try f ()
      with exn ->
        decr ssa_depth;
        raise exn
    in
    decr ssa_depth;
    result)
  else f ()

let ssa_fresh_name original =
  incr ssa_counter;
  "$mir_ssa_" ^ string_of_int !ssa_counter ^ "_" ^ original

let rec collect_closure_captures_expression (expression : mir_expression) =
  match expression.node with
  | Closure closure ->
      closure.closure_captures @ collect_closure_captures_closure closure
  | Literal _ | Variable _ | Constructor _ | ConstructorValue _ -> []
  | List items | Tuple items ->
      List.concat_map collect_closure_captures_expression items
  | Call (callee, arguments) | CallIndirect (callee, arguments) ->
      collect_closure_captures_expression callee
      @ List.concat_map
          (fun argument -> collect_closure_captures_expression argument.value)
          arguments
  | Field (record, _) -> collect_closure_captures_expression record
  | Binary (_, left, right) ->
      collect_closure_captures_expression left
      @ collect_closure_captures_expression right
  | Unary (_, operand) -> collect_closure_captures_expression operand
  | Conditional (condition, then_value, else_value) ->
      collect_closure_captures_expression condition
      @ collect_closure_captures_expression then_value
      @ collect_closure_captures_expression else_value
  | Match (scrutinee, cases) ->
      collect_closure_captures_expression scrutinee
      @ List.concat_map collect_closure_captures_case cases
  | Raise value -> collect_closure_captures_expression value
  | Try (body, cases) ->
      collect_closure_captures_block body
      @ List.concat_map collect_closure_captures_case cases
  | TryFinally (body, cases, finalizer) ->
      collect_closure_captures_block body
      @ List.concat_map collect_closure_captures_case cases
      @ collect_closure_captures_block finalizer
  | FString parts ->
      List.concat_map
        (function
          | FLiteral _ -> []
          | FExpression expression ->
              collect_closure_captures_expression expression)
        parts
  | Index (collection, index) ->
      collect_closure_captures_expression collection
      @ collect_closure_captures_expression index

and collect_closure_captures_case (case : mir_case) =
  (match case.guard with
  | None -> []
  | Some guard -> collect_closure_captures_expression guard)
  @ collect_closure_captures_block case.body

and collect_closure_captures_closure (closure : mir_closure_decl) =
  List.concat_map
    (fun (_, _, default) ->
      match default with
      | None -> []
      | Some expression -> collect_closure_captures_expression expression)
    closure.closure_params
  @ collect_closure_captures_block closure.closure_body

and collect_closure_captures_statement = function
  | Expr expression -> collect_closure_captures_expression expression
  | Let let_decl -> collect_closure_captures_expression let_decl.let_value
  | Assign (_, value, _)
  | FieldAssign (_, _, value, _)
  | NestedFieldAssign (_, _, value, _) ->
      collect_closure_captures_expression value
  | IndexAssign (_, index, value, _) ->
      collect_closure_captures_expression index
      @ collect_closure_captures_expression value
  | Return (value, _) -> (
      match value with
      | None -> []
      | Some value -> collect_closure_captures_expression value)
  | If if_stmt -> (
      collect_closure_captures_expression if_stmt.condition
      @ collect_closure_captures_block if_stmt.then_body
      @ List.concat_map
          (fun (condition, body) ->
            collect_closure_captures_expression condition
            @ collect_closure_captures_block body)
          if_stmt.elifs
      @
      match if_stmt.else_body with
      | None -> []
      | Some body -> collect_closure_captures_block body)
  | While (condition, body, _) ->
      collect_closure_captures_expression condition
      @ collect_closure_captures_block body
  | For (_, collection, body, _) ->
      collect_closure_captures_expression collection
      @ collect_closure_captures_block body
  | Phi _ -> []
  | With (_, body, _) | Errdefer body -> collect_closure_captures_block body

and collect_closure_captures_block statements =
  List.concat_map collect_closure_captures_statement statements

type ssa_context = {
  ssa_bindings : (string * string) list;
  ssa_captured : string list;
  ssa_versioning : bool;
  ssa_no_version : string list;
}

let ssa_initial_context : ssa_context =
  {
    ssa_bindings = [];
    ssa_captured = [];
    ssa_versioning = true;
    ssa_no_version = [];
  }

let ssa_lookup ctx name = List.assoc_opt name ctx.ssa_bindings
let ssa_current ctx name = Option.value ~default:name (ssa_lookup ctx name)

let ssa_bind ctx name renamed =
  {
    ctx with
    ssa_bindings = (name, renamed) :: List.remove_assoc name ctx.ssa_bindings;
  }

let ssa_unbind ctx name =
  { ctx with ssa_bindings = List.remove_assoc name ctx.ssa_bindings }

let ssa_versionable ctx name =
  ctx.ssa_versioning
  && (not (List.mem name ctx.ssa_captured))
  && (not (List.mem name ctx.ssa_no_version))
  &&
  match ssa_lookup ctx name with
  | Some renamed -> renamed <> name
  | None -> false

let ssa_join_candidates ctx assigned bound =
  List.filter
    (fun name -> ssa_versionable ctx name && not (List.mem name bound))
    (List.sort_uniq String.compare assigned)

let ssa_exclude_bound ctx assigned bound =
  let excluded =
    List.filter
      (fun name -> ssa_versionable ctx name && List.mem name bound)
      (List.sort_uniq String.compare assigned)
  in
  { ctx with ssa_no_version = excluded @ ctx.ssa_no_version }

let ssa_final_version ctx name fallback =
  Option.value ~default:fallback (ssa_lookup ctx name)

let ssa_join_infos ctx candidates =
  List.map
    (fun name ->
      let current = ssa_current ctx name in
      (name, ssa_fresh_name name, current))
    candidates

let ssa_variable_expression name = { type_ = None; node = Variable name }

let ssa_join_let (_, join, current) =
  Let
    {
      let_name = join;
      let_type = None;
      let_value = ssa_variable_expression current;
      let_mutable = true;
      let_recursive = false;
      let_span = None;
    }

let ssa_join_lets infos = List.map ssa_join_let infos

let ssa_branch_finals infos after =
  List.map
    (fun (name, join, current) ->
      (name, join, ssa_final_version after name current))
    infos

let ssa_append_join_copies body finals =
  let copies =
    List.filter_map
      (fun (_, join, final) ->
        if final = join then None
        else Some (Assign (join, ssa_variable_expression final, None)))
      finals
  in
  let rec collect_trailing_phis = function
    | Phi phi :: rest ->
        let phis, rest = collect_trailing_phis rest in
        (phi :: phis, rest)
    | other -> ([], other)
  in
  let trailing_phis, rev_rest = collect_trailing_phis (List.rev body) in
  match rev_rest with
  | Expr expression :: rev_prefix -> (
      (* The trailing expression is the block value (match/try result), and
         Cgen only reads it when it is the final statement. Phi reads are
         discarded, so move them before the value expression; when copies
         exist, bind the value first so the copies run after it. *)
      let prefix =
        List.rev rev_prefix
        @ List.map (fun phi -> Phi phi) (List.rev trailing_phis)
      in
      match copies with
      | [] -> prefix @ [ Expr expression ]
      | _ ->
          let temp = ssa_fresh_name "value" in
          prefix
          @ [
              Let
                {
                  let_name = temp;
                  let_type = None;
                  let_value = expression;
                  let_mutable = false;
                  let_recursive = false;
                  let_span = None;
                };
            ]
          @ copies
          @ [ Expr (ssa_variable_expression temp) ])
  | _ -> body @ copies

let ssa_final_for finals name =
  match List.find_opt (fun (candidate, _, _) -> candidate = name) finals with
  | Some (_, _, value) -> value
  | None -> name

let ssa_bind_infos ctx infos =
  List.fold_left (fun ctx (name, join, _) -> ssa_bind ctx name join) ctx infos

let rec scoped_assign_targets_expression bound expression =
  match expression.node with
  | Match (_, cases) -> List.concat_map (scoped_assign_targets_case bound) cases
  | Try (body, cases) ->
      scoped_assign_targets_block bound body
      @ List.concat_map (scoped_assign_targets_case bound) cases
  | TryFinally (body, cases, finalizer) ->
      scoped_assign_targets_block bound body
      @ List.concat_map (scoped_assign_targets_case bound) cases
      @ scoped_assign_targets_block bound finalizer
  | Closure _ -> []
  | _ -> []

and scoped_assign_targets_case bound case =
  scoped_assign_targets_block
    (pattern_bound_names case.pattern @ bound)
    case.body

and scoped_assign_targets_statement bound = function
  | Assign (name, value, _) ->
      (if List.mem name bound then [] else [ name ])
      @ scoped_assign_targets_expression bound value
  | FieldAssign (_, _, value, _) | NestedFieldAssign (_, _, value, _) ->
      scoped_assign_targets_expression bound value
  | IndexAssign (_, index, value, _) ->
      scoped_assign_targets_expression bound index
      @ scoped_assign_targets_expression bound value
  | Expr expression -> scoped_assign_targets_expression bound expression
  | Let let_decl -> scoped_assign_targets_expression bound let_decl.let_value
  | Return (value, _) -> (
      match value with
      | None -> []
      | Some value -> scoped_assign_targets_expression bound value)
  | If if_stmt -> (
      scoped_assign_targets_block bound if_stmt.then_body
      @ List.concat_map
          (fun (_, body) -> scoped_assign_targets_block bound body)
          if_stmt.elifs
      @
      match if_stmt.else_body with
      | None -> []
      | Some body -> scoped_assign_targets_block bound body)
  | While (_, body, _) | With (_, body, _) | Errdefer body ->
      scoped_assign_targets_block bound body
  | For (name, collection, body, _) ->
      scoped_assign_targets_expression bound collection
      @ scoped_assign_targets_block (name :: bound) body
  | Phi _ -> []

and scoped_assign_targets_block bound statements =
  let _, targets =
    List.fold_left
      (fun (bound, targets) statement ->
        let bound =
          match statement with
          | Let let_decl -> let_decl.let_name :: bound
          | _ -> bound
        in
        (bound, targets @ scoped_assign_targets_statement bound statement))
      (bound, []) statements
  in
  targets

let rec ssa_rename_expression_env ctx expression =
  match expression.node with
  | Variable name ->
      ([], [], { expression with node = Variable (ssa_current ctx name) }, ctx)
  | Match (scrutinee, cases) when ctx.ssa_versioning ->
      ssa_rename_match_expression ctx expression scrutinee cases
  | Try _ when ctx.ssa_versioning -> ssa_rename_try_expression ctx expression
  | TryFinally _ when ctx.ssa_versioning ->
      ssa_rename_try_expression ctx expression
  | Conditional (condition, then_value, else_value) when ctx.ssa_versioning ->
      ssa_rename_conditional_expression ctx expression condition then_value
        else_value
  | _ ->
      let prelude, phis, node, ctx = ssa_rename_node_env ctx expression.node in
      (prelude, phis, { expression with node }, ctx)

and ssa_rename_expression_shared ctx expression =
  let _, _, expression, _ = ssa_rename_expression_env ctx expression in
  expression

and ssa_thread_expressions ctx items =
  let prelude, phis, ctx, rev_items =
    List.fold_left
      (fun (prelude, phis, ctx, rev_items) item ->
        let item_prelude, item_phis, item, ctx =
          ssa_rename_expression_env ctx item
        in
        (prelude @ item_prelude, phis @ item_phis, ctx, item :: rev_items))
      ([], [], ctx, []) items
  in
  (prelude, phis, List.rev rev_items, ctx)

and ssa_thread_arguments ctx arguments =
  let prelude, phis, ctx, rev_arguments =
    List.fold_left
      (fun (prelude, phis, ctx, rev_arguments) argument ->
        let arg_prelude, arg_phis, argument, ctx =
          ssa_rename_argument_env ctx argument
        in
        (prelude @ arg_prelude, phis @ arg_phis, ctx, argument :: rev_arguments))
      ([], [], ctx, []) arguments
  in
  (prelude, phis, List.rev rev_arguments, ctx)

and ssa_thread_fstring_parts ctx parts =
  let prelude, phis, ctx, rev_parts =
    List.fold_left
      (fun (prelude, phis, ctx, rev_parts) part ->
        let part_prelude, part_phis, part, ctx =
          ssa_rename_fstring_part_env ctx part
        in
        (prelude @ part_prelude, phis @ part_phis, ctx, part :: rev_parts))
      ([], [], ctx, []) parts
  in
  (prelude, phis, List.rev rev_parts, ctx)

and ssa_rename_node_env ctx = function
  | (Literal _ | Variable _ | Constructor _ | ConstructorValue _) as node ->
      ([], [], node, ctx)
  | List items ->
      let prelude, phis, items, ctx = ssa_thread_expressions ctx items in
      (prelude, phis, List items, ctx)
  | Tuple items ->
      let prelude, phis, items, ctx = ssa_thread_expressions ctx items in
      (prelude, phis, Tuple items, ctx)
  | Call (callee, arguments) ->
      let callee_prelude, callee_phis, callee, ctx =
        ssa_rename_expression_env ctx callee
      in
      let arguments_prelude, arguments_phis, arguments, ctx =
        ssa_thread_arguments ctx arguments
      in
      ( callee_prelude @ arguments_prelude,
        callee_phis @ arguments_phis,
        Call (callee, arguments),
        ctx )
  | CallIndirect (callee, arguments) ->
      let callee_prelude, callee_phis, callee, ctx =
        ssa_rename_expression_env ctx callee
      in
      let arguments_prelude, arguments_phis, arguments, ctx =
        ssa_thread_arguments ctx arguments
      in
      ( callee_prelude @ arguments_prelude,
        callee_phis @ arguments_phis,
        CallIndirect (callee, arguments),
        ctx )
  | Closure closure -> ([], [], Closure (ssa_rename_closure ctx closure), ctx)
  | Field (record, field) ->
      let prelude, phis, record, ctx = ssa_rename_expression_env ctx record in
      (prelude, phis, Field (record, field), ctx)
  | Binary (operator, left, right) ->
      let left_prelude, left_phis, left, ctx =
        ssa_rename_expression_env ctx left
      in
      let right_prelude, right_phis, right, ctx =
        ssa_rename_expression_env ctx right
      in
      ( left_prelude @ right_prelude,
        left_phis @ right_phis,
        Binary (operator, left, right),
        ctx )
  | Unary (operator, operand) ->
      let prelude, phis, operand, ctx = ssa_rename_expression_env ctx operand in
      (prelude, phis, Unary (operator, operand), ctx)
  | Conditional (condition, then_value, else_value) ->
      (* Arms evaluate conditionally, so no statement prelude can be hoisted
         around them; keep shared assigns there. *)
      let shared = { ctx with ssa_versioning = false } in
      ( [],
        [],
        Conditional
          ( ssa_rename_expression_shared shared condition,
            ssa_rename_expression_shared shared then_value,
            ssa_rename_expression_shared shared else_value ),
        ctx )
  | Match (scrutinee, cases) ->
      (* Only reached with versioning disabled; versioning contexts are
         intercepted by ssa_rename_expression_env. *)
      let shared = { ctx with ssa_versioning = false } in
      ( [],
        [],
        Match
          ( ssa_rename_expression_shared shared scrutinee,
            List.map (ssa_rename_case shared) cases ),
        ctx )
  | Raise value ->
      let prelude, phis, value, ctx = ssa_rename_expression_env ctx value in
      (prelude, phis, Raise value, ctx)
  | Try (body, cases) ->
      let shared = { ctx with ssa_versioning = false } in
      ( [],
        [],
        Try
          ( ssa_rename_block_only shared body,
            List.map (ssa_rename_case shared) cases ),
        ctx )
  | TryFinally (body, cases, finalizer) ->
      let shared = { ctx with ssa_versioning = false } in
      ( [],
        [],
        TryFinally
          ( ssa_rename_block_only shared body,
            List.map (ssa_rename_case shared) cases,
            ssa_rename_block_only shared finalizer ),
        ctx )
  | FString parts ->
      let prelude, phis, parts, ctx = ssa_thread_fstring_parts ctx parts in
      (prelude, phis, FString parts, ctx)
  | Index (collection, index) ->
      let collection_prelude, collection_phis, collection, ctx =
        ssa_rename_expression_env ctx collection
      in
      let index_prelude, index_phis, index, ctx =
        ssa_rename_expression_env ctx index
      in
      ( collection_prelude @ index_prelude,
        collection_phis @ index_phis,
        Index (collection, index),
        ctx )

and ssa_rename_argument_env ctx argument =
  let prelude, phis, value, ctx =
    ssa_rename_expression_env ctx argument.value
  in
  (prelude, phis, { argument with value }, ctx)

and ssa_rename_fstring_part_env ctx = function
  | FLiteral value -> ([], [], FLiteral value, ctx)
  | FExpression expression ->
      let prelude, phis, expression, ctx =
        ssa_rename_expression_env ctx expression
      in
      (prelude, phis, FExpression expression, ctx)

and ssa_rename_case_env entry_ctx case =
  let pattern_names = pattern_bound_names case.pattern in
  let case_ctx = List.fold_left ssa_unbind entry_ctx pattern_names in
  let guard, guard_after_ctx =
    match case.guard with
    | None -> (None, case_ctx)
    | Some guard ->
        if case_ctx.ssa_versioning then
          let prelude, phis, guard', after_ctx =
            ssa_rename_expression_env case_ctx guard
          in
          if prelude = [] && phis = [] then (Some guard', after_ctx)
          else
            ( Some
                {
                  type_ = guard.type_;
                  node = Try (prelude @ phis @ [ Expr guard' ], []);
                },
              after_ctx )
        else
          ( Some
              (ssa_rename_expression_shared
                 { case_ctx with ssa_versioning = false }
                 guard),
            case_ctx )
  in
  let body, after = ssa_rename_block_env guard_after_ctx case.body in
  let fallthrough_ctx =
    List.fold_left
      (fun ctx name ->
        match ssa_lookup entry_ctx name with
        | Some renamed -> ssa_bind ctx name renamed
        | None -> ctx)
      guard_after_ctx pattern_names
  in
  ({ case with guard = Option.map Fun.id guard; body }, after, fallthrough_ctx)

and ssa_rename_case ctx case =
  match ssa_rename_case_env ctx case with case', _, _ -> case'

and ssa_rename_closure ctx closure =
  {
    closure with
    closure_params =
      List.map
        (fun (name, type_, default) ->
          ( name,
            type_,
            match default with
            | None -> None
            | Some default ->
                if ctx.ssa_versioning then
                  let prelude, phis, default', _ =
                    ssa_rename_expression_env ctx default
                  in
                  if prelude = [] && phis = [] then Some default'
                  else
                    Some
                      {
                        type_ = default.type_;
                        node = Try (prelude @ phis @ [ Expr default' ], []);
                      }
                else
                  Some
                    (ssa_rename_expression_shared
                       { ctx with ssa_versioning = false }
                       default) ))
        closure.closure_params;
    closure_body =
      fst (ssa_rename_block_env ssa_initial_context closure.closure_body);
  }

and ssa_rename_block_env ctx statements =
  let ctx =
    {
      ctx with
      ssa_captured =
        ctx.ssa_captured @ collect_closure_captures_block statements;
    }
  in
  let rec loop ctx = function
    | [] -> ([], ctx)
    | statement :: rest ->
        let statement_list, ctx = ssa_rename_statement_list ctx statement in
        let rest_list, ctx = loop ctx rest in
        (statement_list @ rest_list, ctx)
  in
  loop ctx statements

and ssa_rename_block_only ctx statements =
  fst (ssa_rename_block_env ctx statements)

and ssa_rename_if_statement ctx if_stmt =
  let cond_prelude, cond_phis, condition, cond_ctx =
    ssa_rename_expression_env ctx if_stmt.condition
  in
  let branch_bodies =
    if_stmt.then_body
    :: (List.map snd if_stmt.elifs
       @ match if_stmt.else_body with None -> [] | Some body -> [ body ])
  in
  let assigned =
    List.concat_map
      (fun body -> scoped_assign_targets_block [] body)
      branch_bodies
  in
  let bound = List.concat_map bound_names_block branch_bodies in
  let infos =
    ssa_join_infos cond_ctx (ssa_join_candidates cond_ctx assigned bound)
  in
  let body_ctx = ssa_exclude_bound cond_ctx assigned bound in
  let process_body body =
    let body, after = ssa_rename_block_env body_ctx body in
    let finals = ssa_branch_finals infos after in
    (ssa_append_join_copies body finals, finals)
  in
  let then_body, then_finals = process_body if_stmt.then_body in
  let elif_results =
    List.map
      (fun (elif_condition, body) ->
        let body, finals = process_body body in
        ( ( ssa_rename_expression_shared
              { cond_ctx with ssa_versioning = false }
              elif_condition,
            body ),
          finals ))
      if_stmt.elifs
  in
  let else_body, else_finals =
    match if_stmt.else_body with
    | Some body ->
        let body, finals = process_body body in
        (Some body, finals)
    | None ->
        let finals =
          List.map (fun (name, join, current) -> (name, join, current)) infos
        in
        ( (if infos = [] then None else Some (ssa_append_join_copies [] finals)),
          finals )
  in
  let phis =
    List.map
      (fun (name, join, _) ->
        Phi
          {
            phi_target = join;
            phi_inputs =
              ("then", ssa_final_for then_finals name)
              :: (List.mapi
                    (fun index (_, finals) ->
                      ( "elif" ^ string_of_int (index + 1),
                        ssa_final_for finals name ))
                    elif_results
                 @ [ ("else", ssa_final_for else_finals name) ]);
          })
      infos
  in
  let statement =
    If
      {
        if_stmt with
        condition;
        then_body;
        elifs = List.map fst elif_results;
        else_body;
      }
  in
  ( cond_prelude @ ssa_join_lets infos @ (statement :: (phis @ cond_phis)),
    ssa_bind_infos cond_ctx infos )

and ssa_rename_while_statement ctx condition body span =
  let assigned = scoped_assign_targets_block [] body in
  let bound = bound_names_block body in
  let infos = ssa_join_infos ctx (ssa_join_candidates ctx assigned bound) in
  let start_ctx = ssa_bind_infos (ssa_exclude_bound ctx assigned bound) infos in
  let cond_prelude, cond_phis, condition, cond_ctx =
    ssa_rename_expression_env start_ctx condition
  in
  let body, after = ssa_rename_block_env cond_ctx body in
  let finals = ssa_branch_finals infos after in
  let body = ssa_append_join_copies body finals in
  let phis =
    List.map
      (fun (name, join, current) ->
        Phi
          {
            phi_target = join;
            phi_inputs =
              [ ("entry", current); ("loop", ssa_final_for finals name) ];
          })
      infos
  in
  ( ssa_join_lets infos @ cond_prelude @ phis
    @ [ While (condition, body, span) ]
    @ cond_phis,
    { ctx with ssa_bindings = cond_ctx.ssa_bindings } )

and ssa_rename_conditional_expression ctx expression condition then_value
    else_value =
  let cond_prelude, cond_phis, condition, cond_ctx =
    ssa_rename_expression_env ctx condition
  in
  let assigned =
    scoped_assign_targets_expression [] then_value
    @ scoped_assign_targets_expression [] else_value
  in
  let bound =
    bound_names_expression then_value @ bound_names_expression else_value
  in
  let infos =
    ssa_join_infos cond_ctx (ssa_join_candidates cond_ctx assigned bound)
  in
  match infos with
  | [] ->
      let shared = { cond_ctx with ssa_versioning = false } in
      ( cond_prelude,
        cond_phis,
        {
          expression with
          node =
            Conditional
              ( condition,
                ssa_rename_expression_shared shared then_value,
                ssa_rename_expression_shared shared else_value );
        },
        cond_ctx )
  | _ ->
      let body_ctx = ssa_exclude_bound cond_ctx assigned bound in
      let process_arm arm =
        let body, after = ssa_rename_block_env body_ctx [ Expr arm ] in
        let finals = ssa_branch_finals infos after in
        (ssa_append_join_copies body finals, finals)
      in
      let then_body, then_finals = process_arm then_value in
      let else_body, else_finals = process_arm else_value in
      let cases =
        [
          {
            pattern = Ast.LiteralPattern (Ast.BoolLiteral true);
            guard = None;
            body = then_body;
            span = None;
          };
          {
            pattern = Ast.LiteralPattern (Ast.BoolLiteral false);
            guard = None;
            body = else_body;
            span = None;
          };
        ]
      in
      let phis =
        List.map
          (fun (name, join, _) ->
            Phi
              {
                phi_target = join;
                phi_inputs =
                  [
                    ("then", ssa_final_for then_finals name);
                    ("else", ssa_final_for else_finals name);
                  ];
              })
          infos
      in
      ( cond_prelude @ ssa_join_lets infos,
        cond_phis @ phis,
        { type_ = expression.type_; node = Match (condition, cases) },
        ssa_bind_infos cond_ctx infos )

and ssa_rename_match_expression ctx expression scrutinee cases =
  let scrut_prelude, scrut_phis, scrutinee, scrut_ctx =
    ssa_rename_expression_env ctx scrutinee
  in
  let assigned =
    List.concat_map
      (fun case ->
        (match case.guard with
        | None -> []
        | Some guard ->
            scoped_assign_targets_expression
              (pattern_bound_names case.pattern)
              guard)
        @ scoped_assign_targets_case [] case)
      cases
  in
  let bound =
    List.concat_map
      (fun case ->
        bound_names_case case
        @
        match case.guard with
        | None -> []
        | Some guard -> bound_names_expression guard)
      cases
  in
  let infos =
    ssa_join_infos scrut_ctx (ssa_join_candidates scrut_ctx assigned bound)
  in
  let body_ctx = ssa_exclude_bound scrut_ctx assigned bound in
  let case_results =
    let rev_results, _fallthrough_ctx =
      List.fold_left
        (fun (rev_results, entry_ctx) case ->
          let case, after, fallthrough_ctx =
            ssa_rename_case_env entry_ctx case
          in
          let finals = ssa_branch_finals infos after in
          ( ( { case with body = ssa_append_join_copies case.body finals },
              finals )
            :: rev_results,
            fallthrough_ctx ))
        ([], body_ctx) cases
    in
    List.rev rev_results
  in
  let cases = List.map fst case_results in
  let finals_by_case = List.map snd case_results in
  let phis =
    List.map
      (fun (name, join, _) ->
        Phi
          {
            phi_target = join;
            phi_inputs =
              List.mapi
                (fun index finals ->
                  ("case" ^ string_of_int (index + 1), ssa_final_for finals name))
                finals_by_case;
          })
      infos
  in
  let expression =
    { type_ = expression.type_; node = Match (scrutinee, cases) }
  in
  ( scrut_prelude @ ssa_join_lets infos,
    scrut_phis @ phis,
    expression,
    ssa_bind_infos scrut_ctx infos )

and ssa_rename_try_expression ctx expression =
  let body, cases, finalizer =
    match expression.node with
    | Try (body, cases) -> (body, cases, None)
    | TryFinally (body, cases, finalizer) -> (body, cases, Some finalizer)
    | _ -> ([], [], None)
  in
  let assigned =
    scoped_assign_targets_block [] body
    @ List.concat_map
        (fun case ->
          (match case.guard with
          | None -> []
          | Some guard ->
              scoped_assign_targets_expression
                (pattern_bound_names case.pattern)
                guard)
          @ scoped_assign_targets_case [] case)
        cases
  in
  let bound =
    bound_names_block body
    @ List.concat_map
        (fun case ->
          bound_names_case case
          @
          match case.guard with
          | None -> []
          | Some guard -> bound_names_expression guard)
        cases
    @
    match finalizer with
    | None -> []
    | Some finalizer -> bound_names_block finalizer
  in
  let infos = ssa_join_infos ctx (ssa_join_candidates ctx assigned bound) in
  let base_ctx = ssa_exclude_bound ctx assigned bound in
  let try_body_ctx =
    {
      base_ctx with
      ssa_no_version =
        List.map (fun (name, _, _) -> name) infos @ base_ctx.ssa_no_version;
    }
  in
  let body, after_body = ssa_rename_block_env try_body_ctx body in
  let try_finals = ssa_branch_finals infos after_body in
  let body = ssa_append_join_copies body try_finals in
  let case_results =
    let rev_results, _fallthrough_ctx =
      List.fold_left
        (fun (rev_results, entry_ctx) case ->
          let case, after, fallthrough_ctx =
            ssa_rename_case_env entry_ctx case
          in
          let finals = ssa_branch_finals infos after in
          ( ( { case with body = ssa_append_join_copies case.body finals },
              finals )
            :: rev_results,
            fallthrough_ctx ))
        ([], base_ctx) cases
    in
    List.rev rev_results
  in
  let cases = List.map fst case_results in
  let finals_by_case = List.map snd case_results in
  let finalizer, finalizer_finals =
    match finalizer with
    | None -> (None, List.map (fun (name, join, _) -> (name, join, join)) infos)
    | Some finalizer ->
        let finalizer_ctx =
          List.fold_left
            (fun ctx (name, join, _) -> ssa_bind ctx name join)
            base_ctx infos
        in
        let finalizer_ctx = { finalizer_ctx with ssa_versioning = false } in
        let finalizer, after = ssa_rename_block_env finalizer_ctx finalizer in
        let finals =
          List.map
            (fun (name, join, _) ->
              (name, join, ssa_final_version after name join))
            infos
        in
        (Some finalizer, finals)
  in
  let phis =
    List.map
      (fun (name, _, _) ->
        let finalizer_final = ssa_final_for finalizer_finals name in
        Phi
          {
            phi_target = finalizer_final;
            phi_inputs =
              ("try", ssa_final_for try_finals name)
              :: (List.mapi
                    (fun index finals ->
                      ( "case" ^ string_of_int (index + 1),
                        ssa_final_for finals name ))
                    finals_by_case
                 @
                 match finalizer with
                 | None -> []
                 | Some _ -> [ ("finalizer", finalizer_final) ]);
          })
      infos
  in
  let node =
    match finalizer with
    | None -> Try (body, cases)
    | Some finalizer -> TryFinally (body, cases, finalizer)
  in
  let expression = { type_ = expression.type_; node } in
  let ctx =
    List.fold_left
      (fun ctx (name, _, _) ->
        ssa_bind ctx name (ssa_final_for finalizer_finals name))
      ctx infos
  in
  (ssa_join_lets infos, phis, expression, ctx)

and ssa_rename_statement_list ctx = function
  | Expr expression ->
      let prelude, phis, expression, ctx =
        ssa_rename_expression_env ctx expression
      in
      (prelude @ [ Expr expression ] @ phis, ctx)
  | Let let_decl ->
      let rhs_ctx =
        if let_decl.let_recursive then ssa_unbind ctx let_decl.let_name else ctx
      in
      let prelude, phis, let_value, after_ctx =
        ssa_rename_expression_env rhs_ctx let_decl.let_value
      in
      if let_decl.let_recursive || List.mem let_decl.let_name ctx.ssa_captured
      then
        ( prelude @ [ Let { let_decl with let_value } ] @ phis,
          ssa_bind after_ctx let_decl.let_name let_decl.let_name )
      else
        let renamed = ssa_fresh_name let_decl.let_name in
        ( prelude
          @ [ Let { let_decl with let_name = renamed; let_value } ]
          @ phis,
          ssa_bind after_ctx let_decl.let_name renamed )
  | Assign (name, value, span) ->
      let prelude, phis, value, after_ctx =
        ssa_rename_expression_env ctx value
      in
      if ssa_versionable after_ctx name then
        let renamed = ssa_fresh_name name in
        ( prelude
          @ [
              Let
                {
                  let_name = renamed;
                  let_type = None;
                  let_value = value;
                  let_mutable = true;
                  let_recursive = false;
                  let_span = span;
                };
            ]
          @ phis,
          ssa_bind after_ctx name renamed )
      else
        ( prelude @ [ Assign (ssa_current after_ctx name, value, span) ] @ phis,
          after_ctx )
  | FieldAssign (name, field, value, span) ->
      let prelude, phis, value, after_ctx =
        ssa_rename_expression_env ctx value
      in
      ( prelude
        @ [ FieldAssign (ssa_current after_ctx name, field, value, span) ]
        @ phis,
        after_ctx )
  | NestedFieldAssign (name, field_path, value, span) ->
      let prelude, phis, value, after_ctx =
        ssa_rename_expression_env ctx value
      in
      ( prelude
        @ [
            NestedFieldAssign
              (ssa_current after_ctx name, field_path, value, span);
          ]
        @ phis,
        after_ctx )
  | IndexAssign (name, index, value, span) ->
      let index_prelude, index_phis, index, ctx1 =
        ssa_rename_expression_env ctx index
      in
      let value_prelude, value_phis, value, after_ctx =
        ssa_rename_expression_env ctx1 value
      in
      ( (index_prelude @ value_prelude)
        @ [ IndexAssign (ssa_current after_ctx name, index, value, span) ]
        @ index_phis @ value_phis,
        after_ctx )
  | Return (value, span) ->
      let prelude, phis, value, after_ctx =
        match value with
        | None -> ([], [], None, ctx)
        | Some value ->
            let prelude, phis, value, ctx' =
              ssa_rename_expression_env ctx value
            in
            (prelude, phis, Some value, ctx')
      in
      (prelude @ [ Return (value, span) ] @ phis, after_ctx)
  | If if_stmt -> ssa_rename_if_statement ctx if_stmt
  | While (condition, body, span) ->
      ssa_rename_while_statement ctx condition body span
  | For (name, collection, body, span) ->
      let prelude, phis, collection, after_ctx =
        ssa_rename_expression_env ctx collection
      in
      let shared = { after_ctx with ssa_versioning = false } in
      ( prelude
        @ [
            For
              ( name,
                collection,
                ssa_rename_block_only (ssa_unbind shared name) body,
                span );
          ]
        @ phis,
        after_ctx )
  | With (capabilities, body, span) ->
      let shared = { ctx with ssa_versioning = false } in
      ([ With (capabilities, ssa_rename_block_only shared body, span) ], ctx)
  | Phi phi ->
      ( [
          Phi
            {
              phi_target = ssa_current ctx phi.phi_target;
              phi_inputs =
                List.map
                  (fun (label, name) -> (label, ssa_current ctx name))
                  phi.phi_inputs;
            };
        ],
        ctx )
  | Errdefer body ->
      let shared = { ctx with ssa_versioning = false } in
      ([ Errdefer (ssa_rename_block_only shared body) ], ctx)

let ssa_rename_block_top statements =
  with_ssa_counter (fun () ->
      fst (ssa_rename_block_env ssa_initial_context statements))

let ssa_rename_expression_top expression =
  with_ssa_counter (fun () ->
      (* The initial context binds no variables, so nested match/try cannot
         produce join candidates and the prelude/phis are always empty. *)
      let _, _, expression, _ =
        ssa_rename_expression_env ssa_initial_context expression
      in
      expression)

let ssa_rename_statement_top statement =
  with_ssa_counter (fun () ->
      match fst (ssa_rename_statement_list ssa_initial_context statement) with
      | [ single ] -> single
      | statements -> With ([], statements, None))

let ssa_rename_block statements = ssa_rename_block_top statements
let ssa_rename_expression = ssa_rename_expression_top
let ssa_rename_statement = ssa_rename_statement_top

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
  | Phi phi -> Phi phi
  | Errdefer body -> Errdefer (eliminate_dead_code_block body)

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

let call_instantiation_key callee arguments =
  let is_builtin =
    match callee.node with
    | Variable name ->
        List.mem name
          [
            "print";
            "secure_log";
            "len";
            "to_str";
            "to_int";
            "to_float";
            "panic";
            "assert";
            "clone";
            "declassify";
          ]
    | _ -> false
  in
  if is_builtin then []
  else
    let from_callee =
      match callee.type_ with
      | None -> []
      | Some type_ -> (
          match Check_types.prune type_ with
          | Check_types.TFunNamed (params, _) ->
              [
                String.concat ","
                  (List.map
                     (fun (_, param_type, _) ->
                       Check_types.type_name (Check_types.prune param_type))
                     params);
              ]
          | Check_types.TFun (params, _) ->
              [
                String.concat ","
                  (List.map
                     (fun param_type ->
                       Check_types.type_name (Check_types.prune param_type))
                     params);
              ]
          | _ -> [])
    in
    match from_callee with
    | _ :: _ -> from_callee
    | [] -> (
        match callee.node with
        | Variable name ->
            let argument_types =
              List.map
                (fun argument ->
                  match argument.value.type_ with
                  | Some type_ ->
                      Some (Check_types.type_name (Check_types.prune type_))
                  | None -> None)
                arguments
            in
            if List.exists Option.is_some argument_types then
              [
                name ^ "("
                ^ String.concat ","
                    (List.map
                       (function Some type_name -> type_name | None -> "_")
                       argument_types)
                ^ ")";
              ]
            else []
        | _ -> [])

let rec monomorphization_keys_expression (expression : mir_expression) =
  let own =
    match expression.node with
    | Call (callee, arguments) | CallIndirect (callee, arguments) ->
        call_instantiation_key callee arguments
    | _ -> []
  in
  own
  @
  match expression.node with
  | Literal _ | Variable _ | Constructor _ | ConstructorValue _ -> []
  | List items | Tuple items ->
      List.concat_map monomorphization_keys_expression items
  | Call (callee, arguments) | CallIndirect (callee, arguments) ->
      monomorphization_keys_expression callee
      @ List.concat_map
          (fun argument -> monomorphization_keys_expression argument.value)
          arguments
  | Closure closure -> monomorphization_keys_closure closure
  | Field (record, _) -> monomorphization_keys_expression record
  | Binary (_, left, right) ->
      monomorphization_keys_expression left
      @ monomorphization_keys_expression right
  | Unary (_, operand) -> monomorphization_keys_expression operand
  | Conditional (condition, then_value, else_value) ->
      monomorphization_keys_expression condition
      @ monomorphization_keys_expression then_value
      @ monomorphization_keys_expression else_value
  | Match (scrutinee, cases) ->
      monomorphization_keys_expression scrutinee
      @ List.concat_map monomorphization_keys_case cases
  | Raise value -> monomorphization_keys_expression value
  | Try (body, cases) ->
      monomorphization_keys_block body
      @ List.concat_map monomorphization_keys_case cases
  | TryFinally (body, cases, finalizer) ->
      monomorphization_keys_block body
      @ List.concat_map monomorphization_keys_case cases
      @ monomorphization_keys_block finalizer
  | FString parts ->
      List.concat_map
        (fun part ->
          match part with
          | FLiteral _ -> []
          | FExpression expression ->
              monomorphization_keys_expression expression)
        parts
  | Index (collection, index) ->
      monomorphization_keys_expression collection
      @ monomorphization_keys_expression index

and monomorphization_keys_case (case : mir_case) =
  (match case.guard with
  | None -> []
  | Some guard -> monomorphization_keys_expression guard)
  @ monomorphization_keys_block case.body

and monomorphization_keys_closure (closure : mir_closure_decl) =
  List.concat_map
    (fun (_, _, default) ->
      match default with
      | None -> []
      | Some expression -> monomorphization_keys_expression expression)
    closure.closure_params
  @ monomorphization_keys_block closure.closure_body

and monomorphization_keys_statement = function
  | Expr expression -> monomorphization_keys_expression expression
  | Let let_decl -> monomorphization_keys_expression let_decl.let_value
  | Assign (_, value, _)
  | FieldAssign (_, _, value, _)
  | NestedFieldAssign (_, _, value, _)
  | Return (Some value, _) ->
      monomorphization_keys_expression value
  | Return (None, _) -> []
  | IndexAssign (_, index, value, _) ->
      monomorphization_keys_expression index
      @ monomorphization_keys_expression value
  | If if_stmt -> (
      monomorphization_keys_expression if_stmt.condition
      @ monomorphization_keys_block if_stmt.then_body
      @ List.concat_map
          (fun (condition, body) ->
            monomorphization_keys_expression condition
            @ monomorphization_keys_block body)
          if_stmt.elifs
      @
      match if_stmt.else_body with
      | None -> []
      | Some body -> monomorphization_keys_block body)
  | While (condition, body, _) ->
      monomorphization_keys_expression condition
      @ monomorphization_keys_block body
  | For (_, collection, body, _) ->
      monomorphization_keys_expression collection
      @ monomorphization_keys_block body
  | Phi _ -> []
  | With (_, body, _) | Errdefer body -> monomorphization_keys_block body

and monomorphization_keys_block statements =
  List.concat_map monomorphization_keys_statement statements

let monomorphization_keys statements =
  List.sort_uniq String.compare (monomorphization_keys_block statements)

type call_instantiation = {
  callee : string;
  argument_types : Check_types.ty list;
}

let rec ty_has_var ty =
  match Check_types.prune ty with
  | Check_types.TVar _ -> true
  | Check_types.TList element -> ty_has_var element
  | Check_types.TTuple elements -> List.exists ty_has_var elements
  | Check_types.TOption element -> ty_has_var element
  | Check_types.TResult (left, right) -> ty_has_var left || ty_has_var right
  | Check_types.TNamed (_, args) -> List.exists ty_has_var args
  | Check_types.TFun (params, return_type) ->
      List.exists ty_has_var params || ty_has_var return_type
  | Check_types.TFunNamed (params, return_type) ->
      List.exists (fun (_, param_type, _) -> ty_has_var param_type) params
      || ty_has_var return_type
  | Check_types.TUnit | Check_types.TBool | Check_types.TInt
  | Check_types.TFloat | Check_types.TStr | Check_types.TBytes
  | Check_types.TError ->
      false

let function_value_params expression =
  match expression.type_ with
  | None -> None
  | Some type_ -> (
      match Check_types.prune type_ with
      | Check_types.TFunNamed (params, _) ->
          let param_types =
            List.map (fun (_, param_type, _) -> param_type) params
          in
          if List.exists ty_has_var param_types then None else Some param_types
      | Check_types.TFun (params, _) ->
          if List.exists ty_has_var params then None else Some params
      | _ -> None)

let rec call_instantiations_expression (expression : mir_expression) =
  let own =
    match expression.node with
    | Variable name -> (
        match function_value_params expression with
        | Some param_types when param_types <> [] ->
            [ { callee = name; argument_types = param_types } ]
        | _ -> [])
    | Call (callee, arguments) -> (
        match callee.node with
        | Variable name -> (
            let rec collect = function
              | [] -> Some []
              | argument :: rest -> (
                  match argument.value.type_ with
                  | None -> None
                  | Some type_ ->
                      Option.map (fun types -> type_ :: types) (collect rest))
            in
            match collect arguments with
            | Some types when types <> [] ->
                [ { callee = name; argument_types = types } ]
            | _ -> [])
        | _ -> [])
    | _ -> []
  in
  own
  @
  match expression.node with
  | Literal _ | Variable _ | Constructor _ | ConstructorValue _ -> []
  | List items | Tuple items ->
      List.concat_map call_instantiations_expression items
  | Call (callee, arguments) | CallIndirect (callee, arguments) ->
      call_instantiations_expression callee
      @ List.concat_map
          (fun argument -> call_instantiations_expression argument.value)
          arguments
  | Closure closure -> call_instantiations_closure closure
  | Field (record, _) -> call_instantiations_expression record
  | Binary (_, left, right) ->
      call_instantiations_expression left @ call_instantiations_expression right
  | Unary (_, operand) -> call_instantiations_expression operand
  | Conditional (condition, then_value, else_value) ->
      call_instantiations_expression condition
      @ call_instantiations_expression then_value
      @ call_instantiations_expression else_value
  | Match (scrutinee, cases) ->
      call_instantiations_expression scrutinee
      @ List.concat_map call_instantiations_case cases
  | Raise value -> call_instantiations_expression value
  | Try (body, cases) ->
      call_instantiations_block body
      @ List.concat_map call_instantiations_case cases
  | TryFinally (body, cases, finalizer) ->
      call_instantiations_block body
      @ List.concat_map call_instantiations_case cases
      @ call_instantiations_block finalizer
  | FString parts ->
      List.concat_map
        (fun part ->
          match part with
          | FLiteral _ -> []
          | FExpression expression -> call_instantiations_expression expression)
        parts
  | Index (collection, index) ->
      call_instantiations_expression collection
      @ call_instantiations_expression index

and call_instantiations_case (case : mir_case) =
  (match case.guard with
  | None -> []
  | Some guard -> call_instantiations_expression guard)
  @ call_instantiations_block case.body

and call_instantiations_closure (closure : mir_closure_decl) =
  List.concat_map
    (fun (_, _, default) ->
      match default with
      | None -> []
      | Some expression -> call_instantiations_expression expression)
    closure.closure_params
  @ call_instantiations_block closure.closure_body

and call_instantiations_statement = function
  | Expr expression -> call_instantiations_expression expression
  | Let let_decl -> call_instantiations_expression let_decl.let_value
  | Assign (_, value, _)
  | FieldAssign (_, _, value, _)
  | NestedFieldAssign (_, _, value, _) ->
      call_instantiations_expression value
  | IndexAssign (_, index, value, _) ->
      call_instantiations_expression index
      @ call_instantiations_expression value
  | Return (value, _) -> (
      match value with
      | None -> []
      | Some value -> call_instantiations_expression value)
  | If if_stmt -> (
      call_instantiations_expression if_stmt.condition
      @ call_instantiations_block if_stmt.then_body
      @ List.concat_map
          (fun (condition, body) ->
            call_instantiations_expression condition
            @ call_instantiations_block body)
          if_stmt.elifs
      @
      match if_stmt.else_body with
      | None -> []
      | Some body -> call_instantiations_block body)
  | While (condition, body, _) ->
      call_instantiations_expression condition @ call_instantiations_block body
  | For (_, collection, body, _) ->
      call_instantiations_expression collection @ call_instantiations_block body
  | Phi _ -> []
  | With (_, body, _) | Errdefer body -> call_instantiations_block body

and call_instantiations_block statements =
  List.concat_map call_instantiations_statement statements

let call_instantiations statements =
  let key_of inst =
    inst.callee ^ "("
    ^ String.concat ","
        (List.map
           (fun type_ -> Check_types.type_name (Check_types.prune type_))
           inst.argument_types)
    ^ ")"
  in
  let seen = Hashtbl.create 16 in
  List.filter
    (fun inst ->
      let key = key_of inst in
      if Hashtbl.mem seen key then false
      else (
        Hashtbl.add seen key ();
        true))
    (call_instantiations_block statements)
  |> List.sort (fun left right -> String.compare (key_of left) (key_of right))

let rec value_instantiations_expression as_value (expression : mir_expression) =
  let own =
    match expression.node with
    | Variable name when as_value -> (
        match function_value_params expression with
        | Some param_types when param_types <> [] ->
            [ { callee = name; argument_types = param_types } ]
        | _ -> [])
    | _ -> []
  in
  own
  @
  match expression.node with
  | Literal _ | Variable _ | Constructor _ | ConstructorValue _ -> []
  | List items | Tuple items ->
      List.concat_map (value_instantiations_expression true) items
  | Call (callee, arguments) ->
      value_instantiations_expression false callee
      @ List.concat_map
          (fun argument -> value_instantiations_expression true argument.value)
          arguments
  | CallIndirect (callee, arguments) ->
      value_instantiations_expression true callee
      @ List.concat_map
          (fun argument -> value_instantiations_expression true argument.value)
          arguments
  | Closure closure -> value_instantiations_closure closure
  | Field (record, _) -> value_instantiations_expression true record
  | Binary (_, left, right) ->
      value_instantiations_expression true left
      @ value_instantiations_expression true right
  | Unary (_, operand) -> value_instantiations_expression true operand
  | Conditional (condition, then_value, else_value) ->
      value_instantiations_expression true condition
      @ value_instantiations_expression true then_value
      @ value_instantiations_expression true else_value
  | Match (scrutinee, cases) ->
      value_instantiations_expression true scrutinee
      @ List.concat_map value_instantiations_case cases
  | Raise value -> value_instantiations_expression true value
  | Try (body, cases) ->
      value_instantiations_block body
      @ List.concat_map value_instantiations_case cases
  | TryFinally (body, cases, finalizer) ->
      value_instantiations_block body
      @ List.concat_map value_instantiations_case cases
      @ value_instantiations_block finalizer
  | FString parts ->
      List.concat_map
        (fun part ->
          match part with
          | FLiteral _ -> []
          | FExpression expression ->
              value_instantiations_expression true expression)
        parts
  | Index (collection, index) ->
      value_instantiations_expression true collection
      @ value_instantiations_expression true index

and value_instantiations_case (case : mir_case) =
  (match case.guard with
  | None -> []
  | Some guard -> value_instantiations_expression true guard)
  @ value_instantiations_block case.body

and value_instantiations_closure (closure : mir_closure_decl) =
  List.concat_map
    (fun (_, _, default) ->
      match default with
      | None -> []
      | Some expression -> value_instantiations_expression true expression)
    closure.closure_params
  @ value_instantiations_block closure.closure_body

and value_instantiations_statement = function
  | Expr expression -> value_instantiations_expression true expression
  | Let let_decl -> value_instantiations_expression true let_decl.let_value
  | Assign (_, value, _)
  | FieldAssign (_, _, value, _)
  | NestedFieldAssign (_, _, value, _) ->
      value_instantiations_expression true value
  | IndexAssign (_, index, value, _) ->
      value_instantiations_expression true index
      @ value_instantiations_expression true value
  | Return (value, _) -> (
      match value with
      | None -> []
      | Some value -> value_instantiations_expression true value)
  | If if_stmt -> (
      value_instantiations_expression true if_stmt.condition
      @ value_instantiations_block if_stmt.then_body
      @ List.concat_map
          (fun (condition, body) ->
            value_instantiations_expression true condition
            @ value_instantiations_block body)
          if_stmt.elifs
      @
      match if_stmt.else_body with
      | None -> []
      | Some body -> value_instantiations_block body)
  | While (condition, body, _) ->
      value_instantiations_expression true condition
      @ value_instantiations_block body
  | For (_, collection, body, _) ->
      value_instantiations_expression true collection
      @ value_instantiations_block body
  | Phi _ -> []
  | With (_, body, _) | Errdefer body -> value_instantiations_block body

and value_instantiations_block statements =
  List.concat_map value_instantiations_statement statements

let function_value_instantiations statements =
  let key_of inst =
    inst.callee ^ "("
    ^ String.concat ","
        (List.map
           (fun type_ -> Check_types.type_name (Check_types.prune type_))
           inst.argument_types)
    ^ ")"
  in
  let seen = Hashtbl.create 16 in
  List.filter
    (fun inst ->
      let key = key_of inst in
      if Hashtbl.mem seen key then false
      else (
        Hashtbl.add seen key ();
        true))
    (value_instantiations_block statements)
  |> List.sort (fun left right -> String.compare (key_of left) (key_of right))

let rec rewrite_mir_expression callback (expression : mir_expression) :
    mir_expression =
  { expression with node = rewrite_mir_node callback expression.node }

and rewrite_mir_node callback = function
  | (Literal _ | Variable _ | Constructor _ | ConstructorValue _) as node ->
      node
  | List items -> List (List.map (rewrite_mir_expression callback) items)
  | Tuple items -> Tuple (List.map (rewrite_mir_expression callback) items)
  | Call (callee, arguments) -> (
      let rewritten_arguments =
        List.map (rewrite_mir_argument callback) arguments
      in
      let replacement =
        match callee.node with
        | Variable name -> (
            let rec collect = function
              | [] -> Some []
              | argument :: rest -> (
                  match argument.value.type_ with
                  | None -> None
                  | Some type_ ->
                      Option.map (fun types -> type_ :: types) (collect rest))
            in
            match collect arguments with
            | Some types when types <> [] -> callback name types
            | _ -> None)
        | _ -> None
      in
      match replacement with
      | Some new_name ->
          Call ({ callee with node = Variable new_name }, rewritten_arguments)
      | None ->
          Call (rewrite_mir_expression callback callee, rewritten_arguments))
  | CallIndirect (callee, arguments) ->
      CallIndirect
        ( rewrite_mir_expression callback callee,
          List.map (rewrite_mir_argument callback) arguments )
  | Closure closure -> Closure (rewrite_mir_closure callback closure)
  | Field (record, field) ->
      Field (rewrite_mir_expression callback record, field)
  | Binary (operator, left, right) ->
      Binary
        ( operator,
          rewrite_mir_expression callback left,
          rewrite_mir_expression callback right )
  | Unary (operator, operand) ->
      Unary (operator, rewrite_mir_expression callback operand)
  | Conditional (condition, then_value, else_value) ->
      Conditional
        ( rewrite_mir_expression callback condition,
          rewrite_mir_expression callback then_value,
          rewrite_mir_expression callback else_value )
  | Match (scrutinee, cases) ->
      Match
        ( rewrite_mir_expression callback scrutinee,
          List.map (rewrite_mir_case callback) cases )
  | Raise value -> Raise (rewrite_mir_expression callback value)
  | Try (body, cases) ->
      Try
        ( rewrite_mir_block callback body,
          List.map (rewrite_mir_case callback) cases )
  | TryFinally (body, cases, finalizer) ->
      TryFinally
        ( rewrite_mir_block callback body,
          List.map (rewrite_mir_case callback) cases,
          rewrite_mir_block callback finalizer )
  | FString parts ->
      FString (List.map (rewrite_mir_fstring_part callback) parts)
  | Index (collection, index) ->
      Index
        ( rewrite_mir_expression callback collection,
          rewrite_mir_expression callback index )

and rewrite_mir_argument callback (argument : mir_argument) : mir_argument =
  { argument with value = rewrite_mir_expression callback argument.value }

and rewrite_mir_fstring_part callback = function
  | FLiteral value -> FLiteral value
  | FExpression expression ->
      FExpression (rewrite_mir_expression callback expression)

and rewrite_mir_case callback (case : mir_case) : mir_case =
  {
    case with
    guard = Option.map (rewrite_mir_expression callback) case.guard;
    body = rewrite_mir_block callback case.body;
  }

and rewrite_mir_closure callback (closure : mir_closure_decl) : mir_closure_decl
    =
  {
    closure with
    closure_params =
      List.map
        (fun (name, type_, default) ->
          (name, type_, Option.map (rewrite_mir_expression callback) default))
        closure.closure_params;
    closure_body = rewrite_mir_block callback closure.closure_body;
  }

and rewrite_mir_statement callback = function
  | Expr expression -> Expr (rewrite_mir_expression callback expression)
  | Let let_decl ->
      Let
        {
          let_decl with
          let_value = rewrite_mir_expression callback let_decl.let_value;
        }
  | Assign (name, value, span) ->
      Assign (name, rewrite_mir_expression callback value, span)
  | FieldAssign (name, field, value, span) ->
      FieldAssign (name, field, rewrite_mir_expression callback value, span)
  | NestedFieldAssign (name, field_path, value, span) ->
      NestedFieldAssign
        (name, field_path, rewrite_mir_expression callback value, span)
  | IndexAssign (name, index, value, span) ->
      IndexAssign
        ( name,
          rewrite_mir_expression callback index,
          rewrite_mir_expression callback value,
          span )
  | Return (value, span) ->
      Return (Option.map (rewrite_mir_expression callback) value, span)
  | If if_stmt ->
      If
        {
          if_stmt with
          condition = rewrite_mir_expression callback if_stmt.condition;
          then_body = rewrite_mir_block callback if_stmt.then_body;
          elifs =
            List.map
              (fun (condition, body) ->
                ( rewrite_mir_expression callback condition,
                  rewrite_mir_block callback body ))
              if_stmt.elifs;
          else_body = Option.map (rewrite_mir_block callback) if_stmt.else_body;
        }
  | While (condition, body, span) ->
      While
        ( rewrite_mir_expression callback condition,
          rewrite_mir_block callback body,
          span )
  | For (name, collection, body, span) ->
      For
        ( name,
          rewrite_mir_expression callback collection,
          rewrite_mir_block callback body,
          span )
  | With (capabilities, body, span) ->
      With (capabilities, rewrite_mir_block callback body, span)
  | Phi phi -> Phi phi
  | Errdefer body -> Errdefer (rewrite_mir_block callback body)

and rewrite_mir_block callback statements =
  List.map (rewrite_mir_statement callback) statements

let rewrite_calls callback statements = rewrite_mir_block callback statements

let rewrite_expression callback expression =
  rewrite_mir_expression callback expression

let rewrite_statement callback statement =
  rewrite_mir_statement callback statement

let rec rewrite_value_expression callback (expression : mir_expression) :
    mir_expression =
  match expression.node with
  | Variable name -> (
      match function_value_params expression with
      | Some param_types -> (
          match callback name param_types with
          | Some new_name -> { expression with node = Variable new_name }
          | None -> expression)
      | None -> expression)
  | _ -> { expression with node = rewrite_value_node callback expression.node }

and rewrite_value_node callback = function
  | (Literal _ | Variable _ | Constructor _ | ConstructorValue _) as node ->
      node
  | List items -> List (List.map (rewrite_value_expression callback) items)
  | Tuple items -> Tuple (List.map (rewrite_value_expression callback) items)
  | Call (callee, arguments) ->
      let callee =
        match callee.node with
        | Variable _ -> callee
        | _ -> rewrite_value_expression callback callee
      in
      Call (callee, List.map (rewrite_value_argument callback) arguments)
  | CallIndirect (callee, arguments) ->
      CallIndirect
        ( rewrite_value_expression callback callee,
          List.map (rewrite_value_argument callback) arguments )
  | Closure closure -> Closure (rewrite_value_closure callback closure)
  | Field (record, field) ->
      Field (rewrite_value_expression callback record, field)
  | Binary (operator, left, right) ->
      Binary
        ( operator,
          rewrite_value_expression callback left,
          rewrite_value_expression callback right )
  | Unary (operator, operand) ->
      Unary (operator, rewrite_value_expression callback operand)
  | Conditional (condition, then_value, else_value) ->
      Conditional
        ( rewrite_value_expression callback condition,
          rewrite_value_expression callback then_value,
          rewrite_value_expression callback else_value )
  | Match (scrutinee, cases) ->
      Match
        ( rewrite_value_expression callback scrutinee,
          List.map (rewrite_value_case callback) cases )
  | Raise value -> Raise (rewrite_value_expression callback value)
  | Try (body, cases) ->
      Try
        ( rewrite_value_block callback body,
          List.map (rewrite_value_case callback) cases )
  | TryFinally (body, cases, finalizer) ->
      TryFinally
        ( rewrite_value_block callback body,
          List.map (rewrite_value_case callback) cases,
          rewrite_value_block callback finalizer )
  | FString parts ->
      FString (List.map (rewrite_value_fstring_part callback) parts)
  | Index (collection, index) ->
      Index
        ( rewrite_value_expression callback collection,
          rewrite_value_expression callback index )

and rewrite_value_argument callback (argument : mir_argument) : mir_argument =
  { argument with value = rewrite_value_expression callback argument.value }

and rewrite_value_fstring_part callback = function
  | FLiteral value -> FLiteral value
  | FExpression expression ->
      FExpression (rewrite_value_expression callback expression)

and rewrite_value_case callback (case : mir_case) : mir_case =
  {
    case with
    guard = Option.map (rewrite_value_expression callback) case.guard;
    body = rewrite_value_block callback case.body;
  }

and rewrite_value_closure callback (closure : mir_closure_decl) :
    mir_closure_decl =
  {
    closure with
    closure_params =
      List.map
        (fun (name, type_, default) ->
          (name, type_, Option.map (rewrite_value_expression callback) default))
        closure.closure_params;
    closure_body = rewrite_value_block callback closure.closure_body;
  }

and rewrite_value_statement callback = function
  | Expr expression -> Expr (rewrite_value_expression callback expression)
  | Let let_decl ->
      Let
        {
          let_decl with
          let_value = rewrite_value_expression callback let_decl.let_value;
        }
  | Assign (name, value, span) ->
      Assign (name, rewrite_value_expression callback value, span)
  | FieldAssign (name, field, value, span) ->
      FieldAssign (name, field, rewrite_value_expression callback value, span)
  | NestedFieldAssign (name, field_path, value, span) ->
      NestedFieldAssign
        (name, field_path, rewrite_value_expression callback value, span)
  | IndexAssign (name, index, value, span) ->
      IndexAssign
        ( name,
          rewrite_value_expression callback index,
          rewrite_value_expression callback value,
          span )
  | Return (value, span) ->
      Return (Option.map (rewrite_value_expression callback) value, span)
  | If if_stmt ->
      If
        {
          if_stmt with
          condition = rewrite_value_expression callback if_stmt.condition;
          then_body = rewrite_value_block callback if_stmt.then_body;
          elifs =
            List.map
              (fun (condition, body) ->
                ( rewrite_value_expression callback condition,
                  rewrite_value_block callback body ))
              if_stmt.elifs;
          else_body =
            Option.map (rewrite_value_block callback) if_stmt.else_body;
        }
  | While (condition, body, span) ->
      While
        ( rewrite_value_expression callback condition,
          rewrite_value_block callback body,
          span )
  | For (name, collection, body, span) ->
      For
        ( name,
          rewrite_value_expression callback collection,
          rewrite_value_block callback body,
          span )
  | With (capabilities, body, span) ->
      With (capabilities, rewrite_value_block callback body, span)
  | Phi phi -> Phi phi
  | Errdefer body -> Errdefer (rewrite_value_block callback body)

and rewrite_value_block callback statements =
  List.map (rewrite_value_statement callback) statements

let rewrite_function_values callback statements =
  rewrite_value_block callback statements

let rewrite_function_value_expression callback expression =
  rewrite_value_expression callback expression

let rewrite_function_value_statement callback statement =
  rewrite_value_statement callback statement

type aliased_mode =
  | Collect_aliases of (string * Check_types.ty list) list ref
  | Rewrite_aliases of (string * string) list

let rec aliased_traverse_expression mode env expression =
  (match mode with
   | Collect_aliases found -> (
       match expression.node with
       | Variable name -> (
           match function_value_params expression with
           | Some param_types when param_types <> [] ->
               let source =
                 Option.value ~default:name (List.assoc_opt name env)
               in
               let entry = (source, param_types) in
               if not (List.mem entry !found) then found := entry :: !found
           | _ -> ())
       | _ -> ())
   | Rewrite_aliases _ -> ());
  { expression with node = aliased_traverse_node mode env expression.node }

and aliased_traverse_node mode env = function
  | (Literal _ | Variable _ | Constructor _ | ConstructorValue _) as node ->
      node
  | List items ->
      List
        (List.map (aliased_traverse_expression mode env) items)
  | Tuple items ->
      Tuple
        (List.map (aliased_traverse_expression mode env) items)
  | Call (callee, arguments) ->
      Call
        ( aliased_traverse_expression mode env callee,
          List.map (aliased_traverse_argument mode env) arguments )
  | CallIndirect (callee, arguments) ->
      CallIndirect
        ( aliased_traverse_expression mode env callee,
          List.map (aliased_traverse_argument mode env) arguments )
  | Closure closure -> Closure (aliased_traverse_closure mode env closure)
  | Field (record, field) ->
      Field (aliased_traverse_expression mode env record, field)
  | Binary (operator, left, right) ->
      Binary
        ( operator,
          aliased_traverse_expression mode env left,
          aliased_traverse_expression mode env right )
  | Unary (operator, operand) ->
      Unary (operator, aliased_traverse_expression mode env operand)
  | Conditional (condition, then_value, else_value) ->
      Conditional
        ( aliased_traverse_expression mode env condition,
          aliased_traverse_expression mode env then_value,
          aliased_traverse_expression mode env else_value )
  | Match (scrutinee, cases) ->
      Match
        ( aliased_traverse_expression mode env scrutinee,
          List.map (aliased_traverse_case mode env) cases )
  | Raise value -> Raise (aliased_traverse_expression mode env value)
  | Try (body, cases) ->
      Try
        ( aliased_traverse_block mode env body,
          List.map (aliased_traverse_case mode env) cases )
  | TryFinally (body, cases, finalizer) ->
      TryFinally
        ( aliased_traverse_block mode env body,
          List.map (aliased_traverse_case mode env) cases,
          aliased_traverse_block mode env finalizer )
  | FString parts ->
      FString (List.map (aliased_traverse_fstring_part mode env) parts)
  | Index (collection, index) ->
      Index
        ( aliased_traverse_expression mode env collection,
          aliased_traverse_expression mode env index )

and aliased_traverse_argument mode env argument =
  {
    argument with
    value = aliased_traverse_expression mode env argument.value;
  }

and aliased_traverse_fstring_part mode env = function
  | FLiteral value -> FLiteral value
  | FExpression expression ->
      FExpression (aliased_traverse_expression mode env expression)

and aliased_traverse_case mode env case =
  let env =
    List.fold_left
      (fun env name -> List.remove_assoc name env)
      env (pattern_bound_names case.pattern)
  in
  {
    case with
    guard =
      Option.map (aliased_traverse_expression mode env) case.guard;
    body = aliased_traverse_block mode env case.body;
  }

and aliased_traverse_closure mode env closure =
  let body_env =
    List.fold_left
      (fun env (name, _, _) -> List.remove_assoc name env)
      env closure.closure_params
  in
  {
    closure with
    closure_params =
      List.map
        (fun (name, type_, default) ->
          ( name,
            type_,
            Option.map (aliased_traverse_expression mode env) default ))
        closure.closure_params;
    closure_body = aliased_traverse_block mode body_env closure.closure_body;
  }

and aliased_traverse_statement mode env = function
  | Expr expression ->
      (Expr (aliased_traverse_expression mode env expression), env)
  | Let let_decl ->
      let value =
        aliased_traverse_expression mode env let_decl.let_value
      in
      let value =
        match mode with
        | Rewrite_aliases clones -> (
            match let_decl.let_value.node with
            | Variable source -> (
                match List.assoc_opt source clones with
                | Some clone_name ->
                    { value with node = Variable clone_name }
                | None -> value)
            | _ -> value)
        | Collect_aliases _ -> value
      in
      let env =
        match let_decl.let_value.node with
        | Variable source ->
            let resolved =
              Option.value ~default:source (List.assoc_opt source env)
            in
            (let_decl.let_name, resolved)
            :: List.remove_assoc let_decl.let_name env
        | _ -> List.remove_assoc let_decl.let_name env
      in
      (Let { let_decl with let_value = value }, env)
  | Assign (name, value, span) ->
      ( Assign (name, aliased_traverse_expression mode env value, span),
        List.remove_assoc name env )
  | FieldAssign (name, field, value, span) ->
      ( FieldAssign
          (name, field, aliased_traverse_expression mode env value, span),
        env )
  | NestedFieldAssign (name, field_path, value, span) ->
      ( NestedFieldAssign
          ( name,
            field_path,
            aliased_traverse_expression mode env value,
            span ),
        env )
  | IndexAssign (name, index, value, span) ->
      ( IndexAssign
          ( name,
            aliased_traverse_expression mode env index,
            aliased_traverse_expression mode env value,
            span ),
        env )
  | Return (value, span) ->
      ( Return
          (Option.map (aliased_traverse_expression mode env) value, span),
        env )
  | If if_stmt ->
      ( If
          {
            if_stmt with
            condition = aliased_traverse_expression mode env if_stmt.condition;
            then_body = aliased_traverse_block mode env if_stmt.then_body;
            elifs =
              List.map
                (fun (condition, body) ->
                  ( aliased_traverse_expression mode env condition,
                    aliased_traverse_block mode env body ))
                if_stmt.elifs;
            else_body =
              Option.map
                (aliased_traverse_block mode env)
                if_stmt.else_body;
          },
        env )
  | While (condition, body, span) ->
      ( While
          ( aliased_traverse_expression mode env condition,
            aliased_traverse_block mode env body,
            span ),
        env )
  | For (name, collection, body, span) ->
      ( For
          ( name,
            aliased_traverse_expression mode env collection,
            aliased_traverse_block mode
              (List.remove_assoc name env)
              body,
            span ),
        env )
  | With (capabilities, body, span) ->
      ( With
          ( capabilities,
            aliased_traverse_block mode env body,
            span ),
        env )
  | Phi phi -> (Phi phi, env)
  | Errdefer body ->
      (Errdefer (aliased_traverse_block mode env body), env)

and aliased_traverse_block mode env statements =
  let statements, _ =
    List.fold_left
      (fun (statements, env) statement ->
        let statement, env = aliased_traverse_statement mode env statement in
        (statements @ [ statement ], env))
      ([], env) statements
  in
  statements

let aliased_function_values block =
  let found = ref [] in
  let _ =
    aliased_traverse_block (Collect_aliases found) [] block
  in
  !found

let rewrite_aliased_function_values resolver block =
  let clones =
    List.filter_map
      (fun (source, param_types) ->
        Option.map (fun clone -> (source, clone)) (resolver source param_types))
      (aliased_function_values block)
  in
  match clones with
  | [] -> block
  | _ -> aliased_traverse_block (Rewrite_aliases clones) [] block


let lower_expression expression =
  lower_mir_expression (of_hir_expression expression)

let lower_statement statement = lower_mir_statement (of_hir_statement statement)

let lower_block statements =
  lower_mir_block (List.map of_hir_statement statements)

let lower_case case = lower_mir_case (of_hir_case case)
let lower_cases cases = lower_mir_cases (List.map of_hir_case cases)
let lower_closure closure = lower_mir_closure (of_hir_closure_decl closure)

let convert_closure ?(dictionary_captures = []) ?mono_resolver closure :
    converted_closure =
  let lowered = lower_closure closure in
  let rewrite_expression_types expression =
    match mono_resolver with
    | None -> expression
    | Some resolver ->
        rewrite_function_value_expression resolver
          (rewrite_expression resolver expression)
  in
  let rewrite_block_types block =
    match mono_resolver with
    | None -> block
    | Some resolver ->
        rewrite_aliased_function_values resolver
          (rewrite_function_values resolver (rewrite_calls resolver block))
  in
  {
    params =
      List.map
        (fun (name, _, default) ->
          {
            name;
            default =
              Option.map
                (fun default ->
                  erase_expression_types
                    (ssa_rename_expression
                       (optimize_expression (rewrite_expression_types default))))
                default;
          })
        lowered.closure_params;
    body =
      erase_block_types
        (eliminate_dead_code
           (ssa_rename_block
              (optimize_block (rewrite_block_types lowered.closure_body))));
    environment = closure_environment ~dictionary_captures lowered;
  }

let converted_environment converted = converted.environment

let to_hir_converted_closure (converted : converted_closure) : Hir.closure_decl
    =
  {
    Hir.closure_params =
      List.map
        (fun param ->
          (param.name, Ast.Unit, Option.map to_hir_mir_expression param.default))
        converted.params;
    closure_return = None;
    closure_body = List.map to_hir_mir_statement converted.body;
    closure_captures = converted.environment;
  }
