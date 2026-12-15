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

