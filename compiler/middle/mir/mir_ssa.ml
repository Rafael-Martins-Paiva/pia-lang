open Mir_types
open Mir_analysis

let with_ssa_counter = Check_session.with_ssa_counter
let ssa_fresh_name = Check_session.ssa_fresh_name

let rec collect_closure_captures_expression (expression : mir_expression) =
  match expression.node with
  | Closure closure ->
      closure.closure_captures @ collect_closure_captures_closure closure
  | Literal _ | Variable _ | Constructor _ | ConstructorValue _ -> []
  | List items | Tuple items | SetLiteral items | ArrayLiteral items ->
      List.concat_map collect_closure_captures_expression items
  | MapLiteral entries ->
      List.concat_map
        (fun (k, v) ->
          collect_closure_captures_expression k
          @ collect_closure_captures_expression v)
        entries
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
  | With (_, body, _)
  | Borrow (_, _, _, body, _)
  | SpawnScope (body, _)
  | Errdefer body ->
      collect_closure_captures_block body
  | Break | Continue -> []
  | Select (cases, _) ->
      List.concat_map
        (fun (case : mir_select_case) ->
          (match case.select_expr with
          | Some expression -> collect_closure_captures_expression expression
          | None -> [])
          @ collect_closure_captures_block case.select_body)
        cases

and collect_closure_captures_block statements =
  List.concat_map collect_closure_captures_statement statements

type ssa_context = {
  ssa_bindings : (string * string) list;
  ssa_captured : string list;
  ssa_versioning : bool;
  ssa_no_version : string list;
  (* Innermost enclosing `while` loop's join targets: variable name
     -> join (phi) target version. `break`/`continue` must flush
     current versions into these targets before jumping, because
     the copies ssa_append_join_copies emits at the body end are
     bypassed by the jump. Empty outside a versioned `while`. *)
  ssa_loop_joins : (string * string) list;
}

let ssa_initial_context : ssa_context =
  {
    ssa_bindings = [];
    ssa_captured = [];
    ssa_versioning = true;
    ssa_no_version = [];
    ssa_loop_joins = [];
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
  | While (_, body, _)
  | With (_, body, _)
  | Borrow (_, _, _, body, _)
  | SpawnScope (body, _)
  | Errdefer body ->
      scoped_assign_targets_block bound body
  | Break | Continue -> []
  | Select (cases, _) ->
      List.concat_map
        (fun (case : mir_select_case) ->
          (match case.select_expr with
          | Some expression -> scoped_assign_targets_expression bound expression
          | None -> [])
          @ scoped_assign_targets_block
              (match case.select_name with
              | Some name -> name :: bound
              | None -> bound)
              case.select_body)
        cases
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
  | MapLiteral entries ->
      let flattened = List.concat_map (fun (k, v) -> [ k; v ]) entries in
      let prelude, phis, flattened, ctx =
        ssa_thread_expressions ctx flattened
      in
      let rec regroup = function
        | k :: v :: rest -> (k, v) :: regroup rest
        | _ -> []
      in
      (prelude, phis, MapLiteral (regroup flattened), ctx)
  | SetLiteral items ->
      let prelude, phis, items, ctx = ssa_thread_expressions ctx items in
      (prelude, phis, SetLiteral items, ctx)
  | ArrayLiteral items ->
      let prelude, phis, items, ctx = ssa_thread_expressions ctx items in
      (prelude, phis, ArrayLiteral items, ctx)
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
  let body_ctx =
    {
      cond_ctx with
      ssa_loop_joins = List.map (fun (name, join, _) -> (name, join)) infos;
    }
  in
  let body, after = ssa_rename_block_env body_ctx body in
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
  | Borrow (name, mutable_, region, body, span) ->
      let shared = { ctx with ssa_versioning = false } in
      ( [
          Borrow
            (name, mutable_, region, ssa_rename_block_only shared body, span);
        ],
        ctx )
  | SpawnScope (body, span) ->
      let shared = { ctx with ssa_versioning = false } in
      ([ SpawnScope (ssa_rename_block_only shared body, span) ], ctx)
  | Select (cases, span) ->
      let shared = { ctx with ssa_versioning = false } in
      ( [
          Select
            ( List.map
                (fun (case : mir_select_case) ->
                  let shared =
                    match case.select_name with
                    | Some name -> ssa_unbind shared name
                    | None -> shared
                  in
                  {
                    case with
                    select_expr =
                      Option.map
                        (ssa_rename_expression_shared shared)
                        case.select_expr;
                    select_body = ssa_rename_block_only shared case.select_body;
                  })
                cases,
              span );
        ],
        ctx )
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
  | Break ->
      let flushes =
        List.filter_map
          (fun (name, join) ->
            let current = ssa_current ctx name in
            if current = join then None
            else Some (Assign (join, ssa_variable_expression current, None)))
          ctx.ssa_loop_joins
      in
      (flushes @ [ Break ], ctx)
  | Continue ->
      let flushes =
        List.filter_map
          (fun (name, join) ->
            let current = ssa_current ctx name in
            if current = join then None
            else Some (Assign (join, ssa_variable_expression current, None)))
          ctx.ssa_loop_joins
      in
      (flushes @ [ Continue ], ctx)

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
