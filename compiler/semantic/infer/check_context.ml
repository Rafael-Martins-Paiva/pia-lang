(* The single inference context threaded through the checker core
   (`Check.check_expression_raw` and its mutually recursive helpers).
   The module, enclosing function, alias tables and registry are fixed
   for a whole checking pass; only the variable environment changes
   with scope and stays a separate parameter. This record is the seam
   that lets the recursive core later split into service-based modules
   (functors over this context) instead of one giant mutually recursive
   group threaded by four loose arguments. *)
type borrow_mode = Shared | Mut

type t = {
  module_name : string;
  function_info : Check_registry.function_info;
  aliases : Check_types.aliases;
  registry : Check_registry.registry;
  unsafe_depth : int;
  in_loop : bool;
  borrows : (string * borrow_mode * string option) list;
  (* Flow-sensitive linear ownership tracking for the function
     currently being checked (shared with nested closure bodies):
     a stack of scope frames, each a list of (name, count) binding
     entries (0 = unused, 1 = moved, -1 = moved on some paths).
     check_block pushes/pops frames; branch joins combine counts. *)
  linear_frames : (string * int) list list ref;
  pending_serializable : Check_types.ty list ref;
  (* Stack of spawn scopes: future variable names created in each
     scope that have not been awaited yet. *)
  spawn_scopes : string list list ref;
  (* Provenance of let-bound mutable references: binding name ->
     origin variable name for bindings created from `&mut origin`
     (or `&'a mut origin`). Used to reject a second live `&mut`
     to the same variable while the first binding is in scope.
     Entries are not popped at scope exit; the check consults the
     current variable environment, so expired bindings (no longer
     in scope) do not conflict. *)
  ref_origins : (string * string) list ref;
}

(* Variable environment threaded separately by scope: name, (type,
   mutable, source-function qualified name for alias tracking). *)
type vars = (string * (Check_types.ty * bool * string option)) list

let create module_name function_info aliases registry =
  {
    module_name;
    function_info;
    aliases;
    registry;
    unsafe_depth = 0;
    in_loop = false;
    borrows = [];
    linear_frames = ref [];
    pending_serializable = ref [];
    spawn_scopes = ref [];
    ref_origins = ref [];
  }

let with_function_info context function_info =
  { context with function_info }

let is_linear_type registry type_ =
  match Check_types.prune type_ with
  | Check_types.TNamed (name, _) -> (
      match Hashtbl.find_opt registry.Check_registry.types name with
      | Some info ->
          List.exists
            (fun (attribute : Ast.attribute) -> attribute.Ast.name = "linear")
            info.Check_patterns.type_attributes
      | None -> false)
  | _ -> false

let linear_fail message =
  Check_error.fail ~code:"E_LINEAR" ~message ()

(* Innermost borrow mode for a variable, if any. *)
let innermost_borrow_mode ctx name =
  let rec search = function
    | [] -> None
    | (candidate, mode, _) :: rest ->
        if candidate = name then Some mode else search rest
  in
  search ctx.borrows

let is_mut_borrowed ctx name =
  innermost_borrow_mode ctx name = Some Mut

let linear_snapshot ctx = !(ctx.linear_frames)

let linear_restore ctx snapshot = ctx.linear_frames := snapshot

let linear_push_frame ctx =
  ctx.linear_frames := [] :: !(ctx.linear_frames)

let linear_pop_frame ctx =
  match !(ctx.linear_frames) with
  | [] -> ()
  | frame :: rest ->
      ctx.linear_frames := rest;
      List.iter
        (fun (name, count) ->
          if count = 0 then
            linear_fail
              ("linear value `" ^ name
             ^ "` is never used; linear values must be used exactly once")
          else if count < 0 then
            linear_fail
              ("linear value `" ^ name
             ^ "` is moved on some paths only; it may be dropped unused \
                or used after being moved"))
        frame

(* Join per-path frame stacks (same shape, derived from one snapshot):
   a binding is moved after the join only if every path moved it,
   unused only if no path did; anything else is partial (-1). *)
let linear_join ctx snapshots =
  match snapshots with
  | [] -> ()
  | [ only ] -> ctx.linear_frames := only
  | _ ->
      let frame_count =
        List.length (List.hd snapshots)
      in
      let joined_frames =
        List.init frame_count (fun frame_index ->
            let base_frame = List.nth (List.hd snapshots) frame_index in
            List.map
              (fun (name, _) ->
                let counts =
                  List.map
                    (fun snapshot ->
                      match List.assoc_opt name (List.nth snapshot frame_index) with
                      | Some count -> count
                      | None -> 0)
                    snapshots
                in
                let joined =
                  if List.for_all (fun count -> count = 1) counts then 1
                  else if List.for_all (fun count -> count = 0) counts then 0
                  else -1
                in
                (name, joined))
              base_frame)
      in
      ctx.linear_frames := joined_frames

let linear_find frames name =
  let rec search = function
    | [] -> None
    | frame :: rest -> (
        match List.assoc_opt name frame with
        | Some _ as found -> found
        | None -> search rest)
  in
  search frames

let linear_binding_count ctx name =
  linear_find !(ctx.linear_frames) name

let linear_set_count frames name count =
  let rec search = function
    | [] -> frames
    | frame :: rest ->
        if List.mem_assoc name frame then
          (let rec update = function
            | [] -> []
            | (candidate, current) :: entries ->
                if candidate = name then (candidate, count) :: entries
                else (candidate, current) :: update entries
           in
           update frame)
          :: rest
        else frame :: search rest
  in
  search frames

let linear_bind ctx name type_ =
  if is_linear_type ctx.registry type_ then
    match !(ctx.linear_frames) with
    | [] -> ctx.linear_frames := [ [ (name, 0) ] ]
    | frame :: rest -> ctx.linear_frames := ((name, 0) :: frame) :: rest

let linear_use ctx name type_ =
  if List.exists (fun (candidate, _, _) -> candidate = name) ctx.borrows then ()
  else if is_linear_type ctx.registry type_ then begin
    if ctx.in_loop then
      linear_fail
        ("linear value `" ^ name
       ^ "` cannot be used inside a loop (it would be used repeatedly)");
    match linear_find !(ctx.linear_frames) name with
    | None -> ()
    | Some 1 ->
        linear_fail
          ("linear value `" ^ name
         ^ "` is used more than once; linear values must be used exactly \
            once (use `clone` or a `borrow` block to borrow explicitly)")
    | Some count when count < 0 ->
        linear_fail
          ("linear value `" ^ name
         ^ "` may already have been moved on another path")
    | Some _ ->
        ctx.linear_frames :=
          linear_set_count !(ctx.linear_frames) name 1
  end

let linear_release ctx name type_ =
  if is_linear_type ctx.registry type_ then
    match linear_find !(ctx.linear_frames) name with
    | Some 1 -> ctx.linear_frames := linear_set_count !(ctx.linear_frames) name 0
    | _ -> ()

let linear_assign ctx name type_ =
  if is_linear_type ctx.registry type_ then
    match linear_find !(ctx.linear_frames) name with
    | Some _ ->
        ctx.linear_frames :=
          linear_set_count !(ctx.linear_frames) name 0
    | None -> linear_bind ctx name type_

let is_future_type type_ =
  match Check_types.prune type_ with
  | Check_types.TNamed ("future", _) -> true
  | _ -> false

let register_scope_future ctx name =
  match !(ctx.spawn_scopes) with
  | [] -> ()
  | scope :: rest -> ctx.spawn_scopes := (name :: scope) :: rest

let mark_future_awaited ctx name =
  ctx.spawn_scopes :=
    List.map
      (fun scope -> List.filter (fun candidate -> candidate <> name) scope)
      !(ctx.spawn_scopes)

(* Record (or clear, on reassignment to a non-ref value) the origin
   variable of a binding assigned a fresh `&mut origin` reference. *)
let register_ref_origin ctx binding expression =
  ctx.ref_origins := List.remove_assoc binding !(ctx.ref_origins);
  match expression with
  | Ast.Call
      ( Ast.Variable "__ref_mut",
        [ { Ast.value = Ast.Variable origin; Ast.name = _ }; _ ] ) ->
      ctx.ref_origins := (binding, origin) :: !(ctx.ref_origins)
  | _ -> ()

let opt_exists predicate = function
  | None -> false
  | Some value -> predicate value

let rec expr_references_var name expression =
  match expression with
  | Ast.Variable var_name -> var_name = name
  | Ast.Closure closure ->
      List.exists
        (fun (_, _, default) ->
          opt_exists (expr_references_var name) default)
        closure.closure_params
      || List.exists (stmt_references_var name) closure.closure_body
  | Ast.Call (callee, arguments) | Ast.CallIndirect (callee, arguments) ->
      expr_references_var name callee
      || List.exists
           (fun (argument : Ast.argument) ->
             expr_references_var name argument.Ast.value)
           arguments
  | Ast.List items | Ast.Tuple items | Ast.SetLiteral items
  | Ast.ArrayLiteral items ->
      List.exists (expr_references_var name) items
  | Ast.MapLiteral entries ->
      List.exists
        (fun (key, value) ->
          expr_references_var name key || expr_references_var name value)
        entries
  | Ast.Field (record, _) -> expr_references_var name record
  | Ast.Binary (_, left, right) ->
      expr_references_var name left || expr_references_var name right
  | Ast.Unary (_, operand) -> expr_references_var name operand
  | Ast.Conditional (condition, then_value, else_value) ->
      expr_references_var name condition
      || expr_references_var name then_value
      || expr_references_var name else_value
  | Ast.Match (scrutinee, cases) ->
      expr_references_var name scrutinee
      || List.exists
           (fun (case : Ast.case) ->
             opt_exists (expr_references_var name) case.Ast.guard
             || List.exists (stmt_references_var name) case.Ast.body)
           cases
  | Ast.Raise value -> expr_references_var name value
  | Ast.Try (body, cases) ->
      List.exists (stmt_references_var name) body
      || List.exists
           (fun (case : Ast.case) ->
             opt_exists (expr_references_var name) case.Ast.guard
             || List.exists (stmt_references_var name) case.Ast.body)
           cases
  | Ast.TryFinally (body, cases, finalizer) ->
      List.exists (stmt_references_var name) body
      || List.exists
           (fun (case : Ast.case) ->
             opt_exists (expr_references_var name) case.Ast.guard
             || List.exists (stmt_references_var name) case.Ast.body)
           cases
      || List.exists (stmt_references_var name) finalizer
  | Ast.FString parts ->
      List.exists
        (function
          | Ast.FLiteral _ -> false
          | Ast.FExpression expression -> expr_references_var name expression)
        parts
  | Ast.Index (collection, index) ->
      expr_references_var name collection || expr_references_var name index
  | Ast.Propagate expr -> expr_references_var name expr
  | Ast.Literal _ | Ast.Constructor _ | Ast.ConstructorValue _ -> false

and stmt_references_var name statement =
  match statement with
  | Ast.Expr expression -> expr_references_var name expression
  | Ast.Let let_decl -> expr_references_var name let_decl.Ast.let_value
  | Ast.Assign (_, value, _) -> expr_references_var name value
  | Ast.FieldAssign (_, _, value, _) -> expr_references_var name value
  | Ast.NestedFieldAssign (_, _, value, _) ->
      expr_references_var name value
  | Ast.IndexAssign (_, index, value, _) ->
      expr_references_var name index || expr_references_var name value
  | Ast.Return (value, _) ->
      opt_exists (expr_references_var name) value
  | Ast.If if_stmt ->
      expr_references_var name if_stmt.Ast.condition
      || List.exists (stmt_references_var name) if_stmt.Ast.then_body
      || List.exists
           (fun (condition, body) ->
             expr_references_var name condition
             || List.exists (stmt_references_var name) body)
           if_stmt.Ast.elifs
      || opt_exists
           (List.exists (stmt_references_var name))
           if_stmt.Ast.else_body
  | Ast.While (condition, body, _) ->
      expr_references_var name condition
      || List.exists (stmt_references_var name) body
  | Ast.For (_, collection, body, _) ->
      expr_references_var name collection
      || List.exists (stmt_references_var name) body
  | Ast.With (_, body, _) -> List.exists (stmt_references_var name) body
  | Ast.Borrow (_, _, _, body, _) ->
      List.exists (stmt_references_var name) body
  | Ast.SpawnScope (body, _) -> List.exists (stmt_references_var name) body
  | Ast.Select (cases, _) ->
      List.exists
        (fun (case : Ast.select_case) ->
          opt_exists (expr_references_var name) case.Ast.select_expr
          || List.exists (stmt_references_var name) case.Ast.select_body)
        cases
  | Ast.Errdefer body -> List.exists (stmt_references_var name) body
  | Ast.Break | Ast.Continue -> false

let rec expr_contains_escaping_closure typed_borrowed_vars expression =
  match expression with
  | Ast.Closure closure ->
      List.exists
        (fun borrowed ->
          List.exists
            (fun (_, _, default) ->
              opt_exists (expr_references_var borrowed) default)
            closure.closure_params
          || List.exists (stmt_references_var borrowed) closure.closure_body)
        typed_borrowed_vars
  | Ast.Call (callee, arguments) | Ast.CallIndirect (callee, arguments) ->
      expr_contains_escaping_closure typed_borrowed_vars callee
      || List.exists
           (fun (argument : Ast.argument) ->
             expr_contains_escaping_closure typed_borrowed_vars
               argument.Ast.value)
           arguments
  | Ast.List items | Ast.Tuple items | Ast.SetLiteral items
  | Ast.ArrayLiteral items ->
      List.exists (expr_contains_escaping_closure typed_borrowed_vars) items
  | Ast.MapLiteral entries ->
      List.exists
        (fun (key, value) ->
          expr_contains_escaping_closure typed_borrowed_vars key
          || expr_contains_escaping_closure typed_borrowed_vars value)
        entries
  | Ast.Field (record, _) ->
      expr_contains_escaping_closure typed_borrowed_vars record
  | Ast.Binary (_, left, right) ->
      expr_contains_escaping_closure typed_borrowed_vars left
      || expr_contains_escaping_closure typed_borrowed_vars right
  | Ast.Unary (_, operand) ->
      expr_contains_escaping_closure typed_borrowed_vars operand
  | Ast.Conditional (condition, then_value, else_value) ->
      expr_contains_escaping_closure typed_borrowed_vars condition
      || expr_contains_escaping_closure typed_borrowed_vars then_value
      || expr_contains_escaping_closure typed_borrowed_vars else_value
  | Ast.Match (scrutinee, cases) ->
      expr_contains_escaping_closure typed_borrowed_vars scrutinee
      || List.exists
           (fun (case : Ast.case) ->
             opt_exists
               (expr_contains_escaping_closure typed_borrowed_vars)
               case.Ast.guard
             || List.exists
                  (stmt_contains_escaping_closure typed_borrowed_vars)
                  case.Ast.body)
           cases
  | Ast.Raise value ->
      expr_contains_escaping_closure typed_borrowed_vars value
  | Ast.Try (body, cases) ->
      List.exists (stmt_contains_escaping_closure typed_borrowed_vars) body
      || List.exists
           (fun (case : Ast.case) ->
             opt_exists
               (expr_contains_escaping_closure typed_borrowed_vars)
               case.Ast.guard
             || List.exists
                  (stmt_contains_escaping_closure typed_borrowed_vars)
                  case.Ast.body)
           cases
  | Ast.TryFinally (body, cases, finalizer) ->
      List.exists (stmt_contains_escaping_closure typed_borrowed_vars) body
      || List.exists
           (fun (case : Ast.case) ->
             opt_exists
               (expr_contains_escaping_closure typed_borrowed_vars)
               case.Ast.guard
             || List.exists
                  (stmt_contains_escaping_closure typed_borrowed_vars)
                  case.Ast.body)
           cases
      || List.exists
           (stmt_contains_escaping_closure typed_borrowed_vars)
           finalizer
  | Ast.FString parts ->
      List.exists
        (function
          | Ast.FLiteral _ -> false
          | Ast.FExpression expression ->
              expr_contains_escaping_closure typed_borrowed_vars expression)
        parts
  | Ast.Index (collection, index) ->
      expr_contains_escaping_closure typed_borrowed_vars collection
      || expr_contains_escaping_closure typed_borrowed_vars index
  | Ast.Propagate expr ->
      expr_contains_escaping_closure typed_borrowed_vars expr
  | Ast.Literal _ | Ast.Variable _ | Ast.Constructor _
  | Ast.ConstructorValue _ ->
      false

and stmt_contains_escaping_closure typed_borrowed_vars statement =
  match statement with
  | Ast.Expr expression ->
      expr_contains_escaping_closure typed_borrowed_vars expression
  | Ast.Let let_decl ->
      expr_contains_escaping_closure typed_borrowed_vars
        let_decl.Ast.let_value
  | Ast.Assign (_, value, _) ->
      expr_contains_escaping_closure typed_borrowed_vars value
  | Ast.FieldAssign (_, _, value, _) ->
      expr_contains_escaping_closure typed_borrowed_vars value
  | Ast.NestedFieldAssign (_, _, value, _) ->
      expr_contains_escaping_closure typed_borrowed_vars value
  | Ast.IndexAssign (_, index, value, _) ->
      expr_contains_escaping_closure typed_borrowed_vars index
      || expr_contains_escaping_closure typed_borrowed_vars value
  | Ast.Return (value, _) ->
      opt_exists
        (expr_contains_escaping_closure typed_borrowed_vars)
        value
  | Ast.If if_stmt ->
      expr_contains_escaping_closure typed_borrowed_vars if_stmt.Ast.condition
      || List.exists
           (stmt_contains_escaping_closure typed_borrowed_vars)
           if_stmt.Ast.then_body
      || List.exists
           (fun (condition, body) ->
             expr_contains_escaping_closure typed_borrowed_vars condition
             || List.exists
                  (stmt_contains_escaping_closure typed_borrowed_vars)
                  body)
           if_stmt.Ast.elifs
      || opt_exists
           (List.exists (stmt_contains_escaping_closure typed_borrowed_vars))
           if_stmt.Ast.else_body
  | Ast.While (condition, body, _) ->
      expr_contains_escaping_closure typed_borrowed_vars condition
      || List.exists (stmt_contains_escaping_closure typed_borrowed_vars) body
  | Ast.For (_, collection, body, _) ->
      expr_contains_escaping_closure typed_borrowed_vars collection
      || List.exists (stmt_contains_escaping_closure typed_borrowed_vars) body
  | Ast.With (_, body, _) ->
      List.exists (stmt_contains_escaping_closure typed_borrowed_vars) body
  | Ast.Borrow (_, _, _, body, _) ->
      List.exists (stmt_contains_escaping_closure typed_borrowed_vars) body
  | Ast.SpawnScope (body, _) ->
      List.exists (stmt_contains_escaping_closure typed_borrowed_vars) body
  | Ast.Select (cases, _) ->
      List.exists
        (fun (case : Ast.select_case) ->
          opt_exists
            (expr_contains_escaping_closure typed_borrowed_vars)
            case.Ast.select_expr
          || List.exists
               (stmt_contains_escaping_closure typed_borrowed_vars)
               case.Ast.select_body)
        cases
  | Ast.Errdefer body ->
      List.exists (stmt_contains_escaping_closure typed_borrowed_vars) body
  | Ast.Break | Ast.Continue -> false

let rec type_contains_undeclared_ref lifetimes type_ =
  match Check_types.prune type_ with
  | Check_types.TNamed (name, args) ->
      let undeclared =
        if String.starts_with ~prefix:"&" name then
          let raw = String.sub name 1 (String.length name - 1) in
          let lifetime =
            match String.split_on_char ' ' raw with
            | first :: _ -> first
            | [] -> ""
          in
          lifetime <> "" && not (List.mem lifetime lifetimes)
        else false
      in
      undeclared
      || List.exists (type_contains_undeclared_ref lifetimes) args
  | Check_types.TList element | Check_types.TOption element ->
      type_contains_undeclared_ref lifetimes element
  | Check_types.TTuple items ->
      List.exists (type_contains_undeclared_ref lifetimes) items
  | Check_types.TResult (ok, error) ->
      type_contains_undeclared_ref lifetimes ok
      || type_contains_undeclared_ref lifetimes error
  | Check_types.TFun (params, return_type) ->
      List.exists (type_contains_undeclared_ref lifetimes) params
      || type_contains_undeclared_ref lifetimes return_type
  | Check_types.TFunNamed (params, return_type) ->
      List.exists
        (fun (_, type_, _) -> type_contains_undeclared_ref lifetimes type_)
        params
      || type_contains_undeclared_ref lifetimes return_type
  | Check_types.TFunGeneric generic ->
      List.exists
        (fun (_, type_, _) -> type_contains_undeclared_ref lifetimes type_)
        generic.Check_types.generic_named_params
      || List.exists
           (fun (_, _, tys) ->
             List.exists (type_contains_undeclared_ref lifetimes) tys)
           generic.Check_types.generic_constraint_args
      || type_contains_undeclared_ref lifetimes generic.Check_types.generic_return
  | Check_types.TVar var ->
      String.starts_with ~prefix:"'" var.name
      && not (List.mem var.name lifetimes)
  | _ -> false

(* Lifetime bounds: [a] outlives [b] iff a = b or a chain of
   declared bounds a -> ... -> b exists (cycles are equivalence). *)
let lifetime_outlives bounds a b =
  let rec dfs visited current =
    if current = b then true
    else if List.mem current visited then false
    else
      List.exists
        (fun (source, target) ->
          source = current && dfs (current :: visited) target)
        bounds
  in
  dfs [] a

let ref_type_lifetime type_ =
  match Check_types.prune type_ with
  | Check_types.TNamed (name, [ element ])
    when String.starts_with ~prefix:"&" name ->
      let raw = String.sub name 1 (String.length name - 1) in
      let parts = String.split_on_char ' ' raw in
      (match parts with
      | lifetime :: rest ->
          Some (lifetime, List.mem "mut" rest, name, element)
      | [] -> None)
  | _ -> None

(* A reference may shorten to any lifetime it outlives: rewrite an
   actual &'a T to the expected &'b T when 'a outlives 'b under
   [bounds] (mutability identical); otherwise unchanged. *)
let coerce_ref_lifetime bounds actual expected =
  match
    (ref_type_lifetime actual, ref_type_lifetime expected)
  with
  | Some (actual_lt, actual_mut, _, element), Some (expected_lt, expected_mut, expected_name, _) ->
      if
        actual_mut = expected_mut
        && (lifetime_outlives bounds actual_lt expected_lt
            || String.starts_with ~prefix:"'__elided" actual_lt
            || String.starts_with ~prefix:"'__elided" expected_lt)
      then Check_types.TNamed (expected_name, [ element ])
      else actual
  | _ -> actual

let is_lifetime_var_name name = String.starts_with ~prefix:"'" name

(* Rewrite lifetime arguments along declared bounds anywhere in a
   type: reference heads, bare lifetime variables and arguments of
   named/structural types. Anything not provably shortening is
   left unchanged for ordinary unification (call arguments
   instantiate callee lifetimes by unification). *)
let rec coerce_lifetime_types bounds actual expected =
  let actual = Check_types.prune actual in
  let expected = Check_types.prune expected in
  match (ref_type_lifetime actual, ref_type_lifetime expected) with
  | Some (actual_lt, actual_mut, _, element),
    Some (expected_lt, expected_mut, expected_name, expected_element) ->
      if
        actual_mut = expected_mut
        && (lifetime_outlives bounds actual_lt expected_lt
            || String.starts_with ~prefix:"'__elided" actual_lt
            || String.starts_with ~prefix:"'__elided" expected_lt)
      then
        Check_types.TNamed
          ( expected_name,
            [ coerce_lifetime_types bounds element expected_element ] )
      else actual
  | _ -> (
      match (actual, expected) with
      | Check_types.TVar actual_var, Check_types.TVar expected_var
        when is_lifetime_var_name actual_var.name
             && is_lifetime_var_name expected_var.name
             && (lifetime_outlives bounds actual_var.name expected_var.name
                 || String.starts_with ~prefix:"'__elided" actual_var.name
                 || String.starts_with ~prefix:"'__elided" expected_var.name) ->
          expected
      | Check_types.TNamed (actual_name, actual_args),
        Check_types.TNamed (expected_name, expected_args)
        when actual_name = expected_name
             && List.length actual_args = List.length expected_args ->
          Check_types.TNamed
            ( actual_name,
              List.map2
                (coerce_lifetime_types bounds)
                actual_args expected_args )
      | Check_types.TList actual_item, Check_types.TList expected_item ->
          Check_types.TList
            (coerce_lifetime_types bounds actual_item expected_item)
      | Check_types.TOption actual_item, Check_types.TOption expected_item ->
          Check_types.TOption
            (coerce_lifetime_types bounds actual_item expected_item)
      | Check_types.TTuple actual_items, Check_types.TTuple expected_items
        when List.length actual_items = List.length expected_items ->
          Check_types.TTuple
            (List.map2
               (coerce_lifetime_types bounds)
               actual_items expected_items)
      | Check_types.TResult (actual_ok, actual_err),
        Check_types.TResult (expected_ok, expected_err) ->
          Check_types.TResult
            ( coerce_lifetime_types bounds actual_ok expected_ok,
              coerce_lifetime_types bounds actual_err expected_err )
      | _ -> actual)

(* At fixed expected types (return, assignment, annotated let) a
   declared lifetime that differs from the expected declared
   lifetime without an outlives bound is an error, mirroring the
   reference rule. Fresh inference variables and instantiable
   callee lifetimes are not declared names on both sides and are
   left to unification. *)
let rec check_lifetime_types bounds actual expected =
  let actual = Check_types.prune actual in
  let expected = Check_types.prune expected in
  let fail_bound actual_lt expected_lt =
    Check_error.fail ~code:"E_BORROW"
      ~message:
        ("lifetime `" ^ actual_lt ^ "` does not outlive `" ^ expected_lt
       ^ "`; declare a lifetime bound `" ^ actual_lt ^ ": "
       ^ expected_lt ^ "`")
      ()
  in
  (* Reference heads are left to unification/coercion above (their
     mismatch diagnostic is E_TYPE_MISMATCH); strictness here is
     for declared lifetime variables in named/structural types,
     whose phantom variables would otherwise unify freely. *)
  match (actual, expected) with
      | Check_types.TVar actual_var, Check_types.TVar expected_var
        when is_lifetime_var_name actual_var.name
             && is_lifetime_var_name expected_var.name
             && not (lifetime_outlives bounds actual_var.name expected_var.name) ->
          fail_bound actual_var.name expected_var.name
      | Check_types.TNamed (actual_name, actual_args),
        Check_types.TNamed (expected_name, expected_args)
        when actual_name = expected_name
             && List.length actual_args = List.length expected_args ->
          List.iter2
            (check_lifetime_types bounds)
            actual_args expected_args
      | Check_types.TList actual_item, Check_types.TList expected_item ->
          check_lifetime_types bounds actual_item expected_item
      | Check_types.TOption actual_item, Check_types.TOption expected_item ->
          check_lifetime_types bounds actual_item expected_item
      | Check_types.TTuple actual_items, Check_types.TTuple expected_items
        when List.length actual_items = List.length expected_items ->
          List.iter2
            (check_lifetime_types bounds)
            actual_items expected_items
      | Check_types.TResult (actual_ok, actual_err),
        Check_types.TResult (expected_ok, expected_err) ->
          check_lifetime_types bounds actual_ok expected_ok;
          check_lifetime_types bounds actual_err expected_err
      | _ -> ()

let typed_borrowed_vars (ctx : t) =
  List.filter_map
    (fun (name, _, region) ->
      match region with
      | Some region_name when String.starts_with ~prefix:"'" region_name ->
          Some name
      | _ -> None)
    ctx.borrows

let check_no_typed_borrow_escape (ctx : t) expression ?span () =
  let borrowed = typed_borrowed_vars ctx in
  if
    borrowed <> []
    && expr_contains_escaping_closure borrowed expression
  then
    Check_error.fail ~code:"E_BORROW"
      ~message:
        "closure capturing a borrowed value escapes its borrow region"
      ?span ()

