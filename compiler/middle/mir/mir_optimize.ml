open Mir_types
open Mir_analysis
open Mir_fold

let rec inline_expression_size (expression : mir_expression) =
  1
  +
  match expression.node with
  | Literal _ | Variable _ | Constructor _ | ConstructorValue _ -> 0
  | List items | Tuple items | SetLiteral items | ArrayLiteral items ->
      List.fold_left
        (fun total item -> total + inline_expression_size item)
        0 items
  | MapLiteral entries ->
      List.fold_left
        (fun total (k, v) ->
          total + inline_expression_size k + inline_expression_size v)
        0 entries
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
  | Select (cases, _) ->
      List.fold_left
        (fun total (case : mir_select_case) ->
          total
          + (match case.select_expr with
            | Some expr -> inline_expression_size expr
            | None -> 0)
          + List.fold_left
              (fun inner statement ->
                inner + inline_statement_size statement)
              0 case.select_body)
        0 cases
  | With (_, body, _) | Borrow (_, _, _, body, _) | SpawnScope (body, _)
  | Errdefer body ->
      List.fold_left
        (fun total statement -> total + inline_statement_size statement)
        0 body
  | Break | Continue -> 1
  | Phi phi -> 1 + List.length phi.phi_inputs

let rec inline_subst_expression subs expression =
  match expression.node with
  | Variable name -> (
      match List.assoc_opt name subs with
      | Some argument -> Some argument
      | None -> Some expression)
  | Literal _ | Constructor _ | ConstructorValue _ -> Some expression
  | Closure _ -> None
  | List items | Tuple items | SetLiteral items | ArrayLiteral items -> (
      match inline_subst_list subs items with
      | None -> None
      | Some items ->
          Some
            {
              expression with
              node =
                (match expression.node with
                | List _ -> List items
                | SetLiteral _ -> SetLiteral items
                | ArrayLiteral _ -> ArrayLiteral items
                | _ -> Tuple items);
            })
  | MapLiteral entries -> (
      let rec subst_entries accumulated = function
        | [] -> Some (List.rev accumulated)
        | (k, v) :: rest -> (
            match
              (inline_subst_expression subs k, inline_subst_expression subs v)
            with
            | Some k, Some v -> subst_entries ((k, v) :: accumulated) rest
            | _ -> None)
      in
      match subst_entries [] entries with
      | None -> None
      | Some entries ->
          Some { expression with node = MapLiteral entries })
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
  | Borrow (name, mutable_, region, body, span) -> (
      match inline_subst_block subs body with
      | Some body -> Some (Borrow (name, mutable_, region, body, span))
      | None -> None)
  | SpawnScope (body, span) -> (
      match inline_subst_block subs body with
      | Some body -> Some (SpawnScope (body, span))
      | None -> None)
  | Select (cases, span) -> (
      let rec subst_cases = function
        | [] -> Some []
        | (case : mir_select_case) :: rest -> (
            let expr_ok = true in
            let _ = expr_ok in
            match
              ( (match case.select_expr with
                | None -> Some None
                | Some expr ->
                    Option.map
                      (fun expr -> Some expr)
                      (inline_subst_expression subs expr)),
                inline_subst_block subs case.select_body )
            with
            | Some expr, Some body ->
                Option.map
                  (fun rest ->
                    { case with select_expr = expr; select_body = body }
                    :: rest)
                  (subst_cases rest)
            | _ -> None)
      in
      match subst_cases cases with
      | Some cases -> Some (Select (cases, span))
      | None -> None)
  | Phi _ -> None
  | Errdefer body -> (
      match inline_subst_block subs body with
      | Some body -> Some (Errdefer body)
      | None -> None)
  | Break | Continue -> None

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
  | Select (cases, _) ->
      List.exists
        (fun (case : mir_select_case) ->
          inline_block_has_return case.select_body)
        cases
  | With (_, body, _) | Borrow (_, _, _, body, _) | SpawnScope (body, _)
  | Errdefer body ->
      inline_block_has_return body
  | Break | Continue -> false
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
  | MapLiteral entries ->
      MapLiteral
        (List.map
           (fun (k, v) ->
             ( optimize_expression_with_env env inline_env k,
               optimize_expression_with_env env inline_env v ))
           entries)
  | SetLiteral items ->
      SetLiteral (List.map (optimize_expression_with_env env inline_env) items)
  | ArrayLiteral items ->
      ArrayLiteral (List.map (optimize_expression_with_env env inline_env) items)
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
  | Borrow (name, mutable_, region, body, span) ->
      ( Borrow (name, mutable_, region, optimize_block_only env inline_env body, span),
        env,
        inline_env )
  | SpawnScope (body, span) ->
      ( SpawnScope (optimize_block_only env inline_env body, span),
        env,
        inline_env )
  | Select (cases, span) ->
      ( Select
          ( List.map
              (fun (case : mir_select_case) ->
                {
                  case with
                  select_expr =
                    Option.map
                      (optimize_expression_with_env env inline_env)
                      case.select_expr;
                  select_body =
                    optimize_block_only env inline_env case.select_body;
                })
              cases,
            span ),
        env,
        inline_env )
  | Phi phi -> (Phi phi, env, inline_env)
  | Errdefer body ->
      (Errdefer (optimize_block_only env inline_env body), env, inline_env)
  | Break -> (Break, env, inline_env)
  | Continue -> (Continue, env, inline_env)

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

