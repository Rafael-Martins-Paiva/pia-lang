(* The single inference context threaded through the checker core
   (`Check.check_expression_raw` and its mutually recursive helpers).
   The module, enclosing function, alias tables and registry are fixed
   for a whole checking pass; only the variable environment changes
   with scope and stays a separate parameter. This record is the seam
   that lets the recursive core later split into service-based modules
   (functors over this context) instead of one giant mutually recursive
   group threaded by four loose arguments. *)
type t = {
  module_name : string;
  function_info : Check_registry.function_info;
  aliases : Check_types.aliases;
  registry : Check_registry.registry;
  unsafe_depth : int;
  in_loop : bool;
  borrowed_names : string list;
  (* Linear ownership tracking, by variable name, for the function
     currently being checked (shared with nested closure bodies):
     uses counts moves of each binding; bound names must be consumed
     exactly once by the end of the function. *)
  linear_uses : (string, int) Hashtbl.t;
  linear_bound : (string, unit) Hashtbl.t;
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
    borrowed_names = [];
    linear_uses = Hashtbl.create 8;
    linear_bound = Hashtbl.create 8;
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

let linear_bind ctx name type_ =
  if is_linear_type ctx.registry type_ then begin
    let unused =
      Hashtbl.mem ctx.linear_bound name
      && Hashtbl.find_opt ctx.linear_uses name = Some 0
    in
    if unused then
      linear_fail
        ("linear value `" ^ name
       ^ "` is shadowed before being used; linear values must be used \
          exactly once");
    Hashtbl.replace ctx.linear_uses name 0;
    Hashtbl.replace ctx.linear_bound name ()
  end

let linear_use ctx name type_ =
  if List.mem name ctx.borrowed_names then ()
  else if is_linear_type ctx.registry type_ then begin
    if ctx.in_loop then
      linear_fail
        ("linear value `" ^ name
       ^ "` cannot be used inside a loop (it would be used repeatedly)");
    let count = Option.value ~default:0 (Hashtbl.find_opt ctx.linear_uses name) in
    if count >= 1 then
      linear_fail
        ("linear value `" ^ name
       ^ "` is used more than once; linear values must be used exactly \
          once (use `clone` to borrow-copy explicitly)");
    Hashtbl.replace ctx.linear_uses name (count + 1)
  end

let linear_release ctx name type_ =
  if is_linear_type ctx.registry type_ then begin
    let count = Option.value ~default:0 (Hashtbl.find_opt ctx.linear_uses name) in
    if count > 0 then Hashtbl.replace ctx.linear_uses name (count - 1)
  end

let linear_assign ctx name type_ =
  if is_linear_type ctx.registry type_ then begin
    Hashtbl.replace ctx.linear_uses name 0;
    Hashtbl.replace ctx.linear_bound name ()
  end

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

let check_linear_drops ctx =
  Hashtbl.iter
    (fun name () ->
      if Hashtbl.find_opt ctx.linear_uses name = Some 0 then
        linear_fail
          ("linear value `" ^ name
         ^ "` is never used; linear values must be used exactly once"))
    ctx.linear_bound
