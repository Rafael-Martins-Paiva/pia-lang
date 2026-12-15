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

let fresh_var () =
  incr Check_session.fresh_tyvar_counter;
  TVar
    { id = !Check_session.fresh_tyvar_counter; name = "_"; link = None }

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

(* Name-resolution environment: imported/member alias tables. Formerly
   the Env facade module; it is part of the type checker's state. *)
type aliases = {
  names : (string, string) Hashtbl.t;
  type_names : (string, string) Hashtbl.t;
}

let aliases () = { names = Hashtbl.create 16; type_names = Hashtbl.create 16 }

(* Literal validation + conversion. Formerly semantic/types/check_literal;
   merged here because it produces core types from literal syntax. *)
let int_of_literal raw =
  let cleaned = String.concat "" (String.split_on_char '_' raw) in
  match Int64.of_string_opt cleaned with
  | Some value -> value
  | None ->
      Check_error.fail ~code:"E_LEX_BAD_NUMBER"
        ~message:("integer literal out of range or malformed: `" ^ raw ^ "`")
        ()

let render_integer_literal raw = Int64.to_string (int_of_literal raw) ^ "LL"

let float_of_literal raw =
  let cleaned = String.concat "" (String.split_on_char '_' raw) in
  match float_of_string_opt cleaned with
  | Some value ->
      if not (Float.is_finite value) then
        Check_error.fail ~code:"E_LEX_BAD_NUMBER"
          ~message:("float literal out of range or malformed: `" ^ raw ^ "`")
          ();
      value
  | None ->
      Check_error.fail ~code:"E_LEX_BAD_NUMBER"
        ~message:("malformed float literal `" ^ raw ^ "`")
        ()

let literal_type = function
  | Ast.BoolLiteral value -> (TBool, Ast.Literal (Ast.BoolLiteral value))
  | Ast.IntLiteral raw ->
      ignore (int_of_literal raw);
      (TInt, Ast.Literal (Ast.IntLiteral raw))
  | Ast.FloatLiteral raw ->
      ignore (float_of_literal raw);
      (TFloat, Ast.Literal (Ast.FloatLiteral raw))
  | Ast.StringLiteral value -> (TStr, Ast.Literal (Ast.StringLiteral value))
  | Ast.BytesLiteral value -> (TBytes, Ast.Literal (Ast.BytesLiteral value))
  | Ast.UnitLiteral -> (TUnit, Ast.Literal Ast.UnitLiteral)

(* Type rendering (formerly Check_driver_pure). *)
let rec render_type type_expr =
  match type_expr with
  | Ast.Unit -> "unit"
  | Ast.Bool -> "bool"
  | Ast.Int -> "int"
  | Ast.Float -> "float"
  | Ast.Str -> "str"
  | Ast.Bytes -> "bytes"
  | Ast.Named name -> name
  | Ast.TypeProjection (base, associated_type) -> base ^ "::" ^ associated_type
  | Ast.Apply (name, args) ->
      name ^ "[" ^ String.concat ", " (List.map render_type args) ^ "]"
  | Ast.ListOf item -> "list[" ^ render_type item ^ "]"
  | Ast.OptionOf item -> "option[" ^ render_type item ^ "]"
  | Ast.ResultOf (ok, error) ->
      "result[" ^ render_type ok ^ ", " ^ render_type error ^ "]"
  | Ast.TupleOf items ->
      "(" ^ String.concat ", " (List.map render_type items) ^ ")"
  | Ast.FunctionOf (params, return) ->
      "("
      ^ String.concat ", " (List.map render_type params)
      ^ ") -> " ^ render_type return
let rec checked_type_name type_ =
  match prune type_ with
  | TUnit -> "unit"
  | TBool -> "bool"
  | TInt -> "int"
  | TFloat -> "float"
  | TStr -> "str"
  | TBytes -> "bytes"
  | TList item -> "list[" ^ checked_type_name item ^ "]"
  | TTuple items ->
      "(" ^ String.concat ", " (List.map checked_type_name items) ^ ")"
  | TOption item -> "option[" ^ checked_type_name item ^ "]"
  | TResult (ok, error) ->
      "result[" ^ checked_type_name ok ^ ", " ^ checked_type_name error ^ "]"
  | TNamed (name, args) ->
      if args = [] then name
      else
        name ^ "[" ^ String.concat ", " (List.map checked_type_name args) ^ "]"
  | TFun (params, return) ->
      "("
      ^ String.concat ", " (List.map checked_type_name params)
      ^ ") -> " ^ checked_type_name return
  | TFunNamed (params, return) ->
      let rendered_params =
        List.map
          (fun (name, type_, default) ->
            name ^ ": " ^ checked_type_name type_
            ^ if default <> None then " =?" else "")
          params
      in
      "("
      ^ String.concat ", " rendered_params
      ^ ") -> " ^ checked_type_name return
  | TVar var -> if var.name = "_" then "unknown" else var.name
  | TError -> "error"
let rec checked_type_to_ast type_ =
  match prune type_ with
  | TUnit -> Ast.Unit
  | TBool -> Ast.Bool
  | TInt -> Ast.Int
  | TFloat -> Ast.Float
  | TStr -> Ast.Str
  | TBytes -> Ast.Bytes
  | TList item -> Ast.ListOf (checked_type_to_ast item)
  | TTuple items -> Ast.TupleOf (List.map checked_type_to_ast items)
  | TOption item -> Ast.OptionOf (checked_type_to_ast item)
  | TResult (ok, error) ->
      Ast.ResultOf (checked_type_to_ast ok, checked_type_to_ast error)
  | TNamed (name, args) ->
      if args = [] then Ast.Named name
      else Ast.Apply (name, List.map checked_type_to_ast args)
  | TFun (params, return) ->
      Ast.FunctionOf
        (List.map checked_type_to_ast params, checked_type_to_ast return)
  | TFunNamed (params, return) ->
      Ast.FunctionOf
        ( List.map (fun (_, type_, _) -> checked_type_to_ast type_) params,
          checked_type_to_ast return )
  | TVar var -> Ast.Named var.name
  | TError -> Ast.Unit
