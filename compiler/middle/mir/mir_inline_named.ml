open Mir_types
open Mir_analysis
open Mir_optimize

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
  | List items | Tuple items | SetLiteral items | ArrayLiteral items ->
      let items =
        List.map (inline_named_expression_rec bound named current_module) items
      in
      {
        expression with
        node =
          (match expression.node with
          | List _ -> List items
          | SetLiteral _ -> SetLiteral items
          | ArrayLiteral _ -> ArrayLiteral items
          | _ -> Tuple items);
      }
  | MapLiteral entries ->
      {
        expression with
        node =
          MapLiteral
            (List.map
               (fun (k, v) ->
                 ( inline_named_expression_rec bound named current_module k,
                   inline_named_expression_rec bound named current_module v ))
               entries);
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
  | Borrow (name, mutable_, region, body, span) ->
      ( Borrow
          ( name,
            mutable_,
            region,
            inline_named_block bound named current_module body,
            span ),
        bound )
  | SpawnScope (body, span) ->
      ( SpawnScope (inline_named_block bound named current_module body, span),
        bound )
  | Select (cases, span) ->
      ( Select
          ( List.map
              (fun (case : mir_select_case) ->
                let bound =
                  match case.select_name with
                  | Some name -> name :: bound
                  | None -> bound
                in
                {
                  case with
                  select_expr =
                    Option.map
                      (inline_named_expression_rec bound named current_module)
                      case.select_expr;
                  select_body =
                    inline_named_block bound named current_module
                      case.select_body;
                })
              cases,
            span ),
        bound )
  | Phi phi -> (Phi phi, bound)
  | Errdefer body ->
      (Errdefer (inline_named_block bound named current_module body), bound)
  | Break -> (Break, bound)
  | Continue -> (Continue, bound)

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

