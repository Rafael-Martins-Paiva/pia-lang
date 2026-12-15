type tyvar = { id : int; name : string; mutable link : ty option }

and ty =
  | TUnit
  | TBool
  | TInt
  | TFloat
  | TStr
  | TBytes
  | TList of ty
  | TTuple of ty list
  | TOption of ty
  | TResult of ty * ty
  | TNamed of string * ty list
  | TFun of ty list * ty
  | TFunNamed of (string * ty * Ast.expression option) list * ty
  | TVar of tyvar
  | TError

let fail = Check_error.fail

let fresh_var =
  let counter = ref 0 in
  fun () ->
    incr counter;
    TVar { id = !counter; name = "_"; link = None }

let fresh_named_var name =
  match fresh_var () with TVar var -> TVar { var with name } | other -> other

let rec prune = function
  | TVar var as type_ -> (
      match var.link with
      | None -> type_
      | Some type_ ->
          let resolved = prune type_ in
          var.link <- Some resolved;
          resolved)
  | type_ -> type_

let rec occurs var = function
  | TVar other -> other == var
  | TList item -> occurs var item
  | TTuple items -> List.exists (occurs var) items
  | TOption item -> occurs var item
  | TResult (ok, error) -> occurs var ok || occurs var error
  | TNamed (_, args) -> List.exists (occurs var) args
  | TFun (params, return) ->
      List.exists (occurs var) params || occurs var return
  | TFunNamed (params, return) ->
      List.exists (fun (_, type_, _) -> occurs var type_) params
      || occurs var return
  | _ -> false

let rec unify left right =
  let left = prune left in
  let right = prune right in
  match (left, right) with
  | TError, _ | _, TError -> ()
  | TVar var, other ->
      if other <> TVar var then (
        if occurs var other then type_mismatch left right;
        var.link <- Some other)
  | _, TVar _ -> unify right left
  | TUnit, TUnit
  | TBool, TBool
  | TInt, TInt
  | TFloat, TFloat
  | TStr, TStr
  | TBytes, TBytes ->
      ()
  | TList a, TList b -> unify a b
  | TTuple a, TTuple b ->
      if List.length a <> List.length b then type_mismatch left right
      else List.iter2 unify a b
  | TOption a, TOption b -> unify a b
  | TResult (a1, e1), TResult (a2, e2) ->
      unify a1 a2;
      unify e1 e2
  | TNamed (name1, args1), TNamed (name2, args2) ->
      if name1 <> name2 || List.length args1 <> List.length args2 then
        type_mismatch left right
      else List.iter2 unify args1 args2
  | TFun (params1, return1), TFun (params2, return2) ->
      if List.length params1 <> List.length params2 then
        type_mismatch left right
      else (
        List.iter2 unify params1 params2;
        unify return1 return2)
  | TFunNamed (params1, return1), TFunNamed (params2, return2) ->
      if List.length params1 <> List.length params2 then
        type_mismatch left right
      else (
        List.iter2
          (fun (_, type1, _) (_, type2, _) -> unify type1 type2)
          params1 params2;
        unify return1 return2)
  | TFun (params1, return1), TFunNamed (params2, return2) ->
      let params2_types = List.map (fun (_, type_, _) -> type_) params2 in
      if List.length params1 <> List.length params2_types then
        type_mismatch left right
      else (
        List.iter2 unify params1 params2_types;
        unify return1 return2)
  | TFunNamed (params1, return1), TFun (params2, return2) ->
      let params1_types = List.map (fun (_, type_, _) -> type_) params1 in
      if List.length params1_types <> List.length params2 then
        type_mismatch left right
      else (
        List.iter2 unify params1_types params2;
        unify return1 return2)
  | _ -> type_mismatch left right

and type_mismatch left right =
  fail ~code:"E_TYPE_MISMATCH"
    ~message:
      ("type mismatch: expected " ^ type_name left ^ ", got " ^ type_name right)
    ~hints:
      [
        "check constructors, field types, operator operands, return values, \
         and argument types";
      ]
    ()

and type_name type_ =
  match prune type_ with
  | TUnit -> "unit"
  | TBool -> "bool"
  | TInt -> "int"
  | TFloat -> "float"
  | TStr -> "str"
  | TBytes -> "bytes"
  | TList item -> "list[" ^ type_name item ^ "]"
  | TTuple items -> "(" ^ String.concat ", " (List.map type_name items) ^ ")"
  | TOption item -> "option[" ^ type_name item ^ "]"
  | TResult (ok, error) ->
      "result[" ^ type_name ok ^ ", " ^ type_name error ^ "]"
  | TNamed (name, []) -> name
  | TNamed (name, args) ->
      name ^ "[" ^ String.concat ", " (List.map type_name args) ^ "]"
  | TFun (params, return) ->
      "("
      ^ String.concat ", " (List.map type_name params)
      ^ ") -> " ^ type_name return
  | TFunNamed (params, return) ->
      let rendered_params =
        List.map
          (fun (name, type_, default) ->
            name ^ ": " ^ type_name type_
            ^ if default <> None then " =?" else "")
          params
      in
      "(" ^ String.concat ", " rendered_params ^ ") -> " ^ type_name return
  | TVar var -> if var.name = "_" then "unknown" else var.name
  | TError -> "error"

let rec substitute_type replacements type_ =
  match type_ with
  | TUnit | TBool | TInt | TFloat | TStr | TBytes | TError -> type_
  | TVar var -> (
      match List.assoc_opt var.name replacements with
      | Some replacement -> replacement
      | None -> type_)
  | TList item -> TList (substitute_type replacements item)
  | TTuple items -> TTuple (List.map (substitute_type replacements) items)
  | TOption item -> TOption (substitute_type replacements item)
  | TResult (ok, error) ->
      TResult
        (substitute_type replacements ok, substitute_type replacements error)
  | TNamed (name, args) ->
      TNamed (name, List.map (substitute_type replacements) args)
  | TFun (params, return) ->
      TFun
        ( List.map (substitute_type replacements) params,
          substitute_type replacements return )
  | TFunNamed (params, return) ->
      TFunNamed
        ( List.map
            (fun (name, type_, default) ->
              (name, substitute_type replacements type_, default))
            params,
          substitute_type replacements return )

let replacements params args =
  if List.length params = List.length args then
    List.map2 (fun name value -> (name, value)) params args
  else []

let instantiate type_params type_args type_ =
  substitute_type (replacements type_params type_args) type_

let fresh_type_args type_params = List.map (fun _ -> fresh_var ()) type_params

module Expression_identity = Hashtbl.Make (struct
  type t = Ast.expression

  let equal left right = left == right
  let hash = Hashtbl.hash
end)

(* Expression types are stored in a stack of per-compilation frames so an
   interleaved or nested compilation cannot clear or shadow the records of
   an outer one whose Hir lowering may happen later. Lookup searches frames
   newest-first; recording goes to the current (newest) frame. *)
let expression_type_frames : ty Expression_identity.t list ref = ref []
let with_expression_type_lock f = f ()
(* No threading library is linked: frames isolate interleaved/nested
   compilations on one thread; concurrent-domain compilation would need
   per-domain frames. *)

let current_expression_frame () =
  match !expression_type_frames with
  | frame :: _ -> frame
  | [] ->
      let frame = Expression_identity.create 256 in
      expression_type_frames := [ frame ];
      frame

let begin_expression_types () =
  with_expression_type_lock (fun () ->
      expression_type_frames :=
        Expression_identity.create 256 :: !expression_type_frames)

let record_expression_type expression type_ =
  with_expression_type_lock (fun () ->
      Expression_identity.replace (current_expression_frame ()) expression type_)

let expression_type expression =
  with_expression_type_lock (fun () ->
      let rec search = function
        | [] -> None
        | frame :: rest -> (
            try Some (Expression_identity.find frame expression)
            with Not_found -> search rest)
      in
      search !expression_type_frames)

let clear_expression_types () =
  (* Legacy entry point: clears only the current frame. *)
  with_expression_type_lock (fun () ->
      Expression_identity.clear (current_expression_frame ()))
