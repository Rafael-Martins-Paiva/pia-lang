type tyvar = { id : int; name : string; mutable link : ty option }

and generic_fun = {
  generic_params : string list;
  generic_constraints : (string * string list) list;
  generic_constraint_args : (string * string * ty list) list;
  generic_named_params : (string * ty * Ast.expression option) list;
  generic_return : ty;
}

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
  | TFunGeneric of generic_fun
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
  | TFunGeneric generic ->
      List.exists
        (fun (_, type_, _) -> occurs var type_)
        generic.generic_named_params
      || List.exists
           (fun (_, _, tys) -> List.exists (occurs var) tys)
           generic.generic_constraint_args
      || occurs var generic.generic_return
  | _ -> false

(* Instantiate a generic function type: type-parameter variables (by
   name) become fresh variables; constraints carry over with
   substituted argument types. *)
let rec freshen_generic_type generic =
  let fresh_map : (string * ty) list ref = ref [] in
  let fresh_for name =
    match List.assoc_opt name !fresh_map with
    | Some ty -> ty
    | None ->
        let ty = fresh_var () in
        fresh_map := (name, ty) :: !fresh_map;
        ty
  in
  let rec freshen type_ =
    match prune type_ with
    | TVar var -> fresh_for var.name
    | TList item -> TList (freshen item)
    | TTuple items -> TTuple (List.map freshen items)
    | TOption item -> TOption (freshen item)
    | TResult (ok, error) -> TResult (freshen ok, freshen error)
    | TNamed (name, args) -> TNamed (name, List.map freshen args)
    | TFun (params, return_) -> TFun (List.map freshen params, freshen return_)
    | TFunNamed (params, return_) ->
        TFunNamed
          ( List.map
              (fun (name, type_, default) -> (name, freshen type_, default))
              params,
            freshen return_ )
    | TFunGeneric nested ->
        let nested = freshen_generic_type nested in
        TFunNamed (nested.generic_named_params, nested.generic_return)
    | other -> other
  in
  {
    generic with
    generic_constraint_args =
      List.map
        (fun (param, name, tys) -> (param, name, List.map freshen tys))
        generic.generic_constraint_args;
    generic_named_params =
      List.map
        (fun (name, type_, default) -> (name, freshen type_, default))
        generic.generic_named_params;
    generic_return = freshen generic.generic_return;
  }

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
      if
        name1 = "TenantId" && args1 = []
        && String.starts_with ~prefix:"TenantId$" name2 && args2 = []
      then
        (* Directional singleton widening: a literal tenant id
           (TenantId$<literal>) flows into a plain TenantId slot,
           never the reverse. *)
        ()
      else if name1 <> name2 || List.length args1 <> List.length args2 then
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
  | TFunGeneric generic1, TFunGeneric generic2 ->
      let generic2 = freshen_generic_type generic2 in
      let render_constraints constraints args =
        List.sort String.compare
          (List.concat_map
             (fun (param, names) ->
               List.map
                 (fun cname ->
                   let tys =
                     match
                       List.find_opt
                         (fun (p, n, _) -> p = param && n = cname)
                         args
                     with
                     | Some (_, _, tys) -> tys
                     | None -> []
                   in
                   param ^ ":" ^ cname ^ "[" 
                   ^ String.concat "," (List.map type_name tys) ^ "]")
                 names)
             constraints)
      in
      if
        generic1.generic_params <> generic2.generic_params
        || render_constraints generic1.generic_constraints
             generic1.generic_constraint_args
           <> render_constraints generic2.generic_constraints
                generic2.generic_constraint_args
        || List.length generic1.generic_named_params
           <> List.length generic2.generic_named_params
      then type_mismatch left right
      else (
        List.iter2
          (fun (_, type1, _) (_, type2, _) -> unify type1 type2)
          generic1.generic_named_params generic2.generic_named_params;
        unify generic1.generic_return generic2.generic_return)
  | TFunGeneric generic, (TFun _ | TFunNamed _) ->
      let generic = freshen_generic_type generic in
      unify
        (TFunNamed (generic.generic_named_params, generic.generic_return))
        right
  | (TFun _ | TFunNamed _), TFunGeneric generic ->
      let generic = freshen_generic_type generic in
      unify left
        (TFunNamed (generic.generic_named_params, generic.generic_return))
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
  | TFunGeneric generic ->
      type_name
        (TFunNamed (generic.generic_named_params, generic.generic_return))
  | TVar var -> if var.name = "_" then "unknown" else var.name
  | TError -> "error"

(* Information-flow labels as type constructors: [Secret[T]],
   [Untrusted[T]], [TenantScoped[T]], and [Trusted[T]] are represented
   as named applications so unification keeps them distinct from the
   bare type, while the runtime representation is the underlying
   value (labels are erased). Sink types ([SafeHtml] and friends) are
   zero-argument named types, also erased to their representation. *)
type label = LPlain | LSecret | LUntrusted | LTenant | LTrusted

let label_of_name = function
  | "Secret" -> Some LSecret
  | "Untrusted" -> Some LUntrusted
  | "TenantScoped" -> Some LTenant
  | "Scoped" -> Some LTenant
  | "Trusted" -> Some LTrusted
  | _ -> None

let is_ifc_label_name name = Option.is_some (label_of_name name)

let is_sink_type_name = function
  | "SafeHtml" | "TrustedSqlString" | "ShellCommand" | "UrlTrusted"
  | "FilePathSafe" | "TenantId" ->
      true
  | _ -> false

let label_of_type type_ =
  match prune type_ with
  | TNamed (name, [ inner ]) -> (
      match label_of_name name with
      | Some label -> (label, inner)
      | None -> (LPlain, type_))
  | _ -> (LPlain, type_)

let rec strip_labels type_ =
  match prune type_ with
  | TNamed (name, [ inner ]) when is_ifc_label_name name -> strip_labels inner
  | TNamed ("Scoped", [ _tenant; inner ]) -> strip_labels inner
  | type_ -> type_

let wrap_label label type_ =
  match label with
  | LPlain -> type_
  | LSecret -> TNamed ("Secret", [ type_ ])
  | LUntrusted -> TNamed ("Untrusted", [ type_ ])
  | LTenant -> TNamed ("TenantScoped", [ type_ ])
  | LTrusted -> TNamed ("Trusted", [ type_ ])

let join_labels left right =
  match (left, right) with
  | LSecret, _ | _, LSecret -> LSecret
  | LTenant, _ | _, LTenant -> LTenant
  | LUntrusted, _ | _, LUntrusted -> LUntrusted
  | LPlain, _ | _, LPlain -> LPlain
  | LTrusted, LTrusted -> LTrusted

let apply_join_label label type_ =
  let existing, inner = label_of_type type_ in
  wrap_label (join_labels label existing) inner

(* Multi-label sets: a type may carry several labels at once,
   represented as nested TNamed wrappers in canonical priority
   order (Secret outermost, then TenantScoped, Untrusted,
   Trusted innermost). Joins are set unions — combining Secret
   with TenantScoped values yields Secret[TenantScoped[T]]
   instead of dropping one label. *)
let label_priority = function
  | LSecret -> 4
  | LTenant -> 3
  | LUntrusted -> 2
  | LPlain -> 1
  | LTrusted -> 0

let normalize_label_set labels =
  let sorted =
    List.sort
      (fun left right -> compare (label_priority right) (label_priority left))
      (List.filter (fun label -> label <> LPlain) labels)
  in
  let rec dedup = function
    | a :: (b :: _ as rest) when a = b -> dedup rest
    | (a :: _ as all) -> a :: dedup (List.tl all)
    | [] -> []
  in
  dedup sorted

let labels_of_type type_ =
  let rec collect acc type_ =
    match prune type_ with
    | TNamed (name, [ inner ]) when is_ifc_label_name name -> (
        match label_of_name name with
        | Some label -> collect (label :: acc) inner
        | None -> (acc, prune type_))
    | TNamed ("Scoped", [ _tenant; inner ]) -> collect (LTenant :: acc) inner
    | type_ -> (acc, type_)
  in
  let labels, base = collect [] type_ in
  (normalize_label_set labels, base)

let wrap_labels labels type_ =
  List.fold_left
    (fun inner label -> wrap_label label inner)
    type_ (List.rev (normalize_label_set labels))

let join_label_sets left right =
  normalize_label_set (left @ right)

let apply_join_labels labels type_ =
  let existing, inner = labels_of_type type_ in
  wrap_labels (join_label_sets labels existing) inner

let rec contains_label label type_ =
  match prune type_ with
  | TNamed (name, args) ->
      label_of_name name = Some label
      || List.exists (contains_label label) args
  | TList item | TOption item -> contains_label label item
  | TTuple items -> List.exists (contains_label label) items
  | TResult (ok, error) -> contains_label label ok || contains_label label error
  | TFun (params, return_) ->
      List.exists (contains_label label) params || contains_label label return_
  | TFunNamed (params, return_) ->
      List.exists (fun (_, type_, _) -> contains_label label type_) params
      || contains_label label return_
  | TFunGeneric generic ->
      List.exists (fun (_, type_, _) -> contains_label label type_)
        generic.generic_named_params
      || contains_label label generic.generic_return
  | _ -> false

let contains_ifc_label type_ =
  contains_label LSecret type_
  || contains_label LUntrusted type_
  || contains_label LTenant type_

let contains_confidential type_ =
  contains_label LSecret type_ || contains_label LTenant type_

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
  | TFunGeneric generic ->
      TFunGeneric
        {
          generic with
          generic_constraint_args =
            List.map
              (fun (param, name, tys) ->
                ( param,
                  name,
                  List.map (substitute_type replacements) tys ))
              generic.generic_constraint_args;
          generic_named_params =
            List.map
              (fun (name, type_, default) ->
                (name, substitute_type replacements type_, default))
              generic.generic_named_params;
          generic_return = substitute_type replacements generic.generic_return;
        }

let replacements params args =
  if List.length params = List.length args then
    List.map2 (fun name value -> (name, value)) params args
  else []

let instantiate type_params type_args type_ =
  substitute_type (replacements type_params type_args) type_

let fresh_type_args type_params = List.map (fun _ -> fresh_var ()) type_params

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
  | Ast.CharLiteral codepoint ->
      (TNamed ("char", []), Ast.Literal (Ast.CharLiteral codepoint))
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
  | Ast.TypeProjection (base, associated_type, []) ->
      base ^ "::" ^ associated_type
  | Ast.TypeProjection (base, associated_type, arguments) ->
      base ^ "::" ^ associated_type ^ "["
      ^ String.concat ", " (List.map render_type arguments)
      ^ "]" 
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
(* All (base, associated) projections occurring in a type expression,
   including generic projections with arguments. *)
let rec type_expr_projections type_expr =
  match type_expr with
  | Ast.TypeProjection (base, associated_type, arguments) ->
      (base, associated_type)
      :: List.concat_map type_expr_projections arguments
  | Ast.Apply (_, arguments) | Ast.TupleOf arguments ->
      List.concat_map type_expr_projections arguments
  | Ast.FunctionOf (params, return_type) ->
      List.concat_map type_expr_projections params
      @ type_expr_projections return_type
  | Ast.ListOf item | Ast.OptionOf item -> type_expr_projections item
  | Ast.ResultOf (ok, error) ->
      type_expr_projections ok @ type_expr_projections error
  | _ -> []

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
  | TFunGeneric generic ->
      checked_type_name
        (TFunNamed (generic.generic_named_params, generic.generic_return))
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
  | TNamed (name, args) -> (
      match String.split_on_char ':' name with
      | [ base; ""; associated ]
        when base <> ""
             && base.[0] >= 'A'
             && base.[0] <= 'Z'
             && associated <> ""
             && associated.[0] >= 'A'
             && associated.[0] <= 'Z'
             && not (String.contains associated '[') ->
          Ast.TypeProjection
            (base, associated, List.map checked_type_to_ast args)
      | _ ->
          if args = [] then Ast.Named name
          else Ast.Apply (name, List.map checked_type_to_ast args))
  | TFun (params, return) ->
      Ast.FunctionOf
        (List.map checked_type_to_ast params, checked_type_to_ast return)
  | TFunNamed (params, return) ->
      Ast.FunctionOf
        ( List.map (fun (_, type_, _) -> checked_type_to_ast type_) params,
          checked_type_to_ast return )
  | TFunGeneric generic ->
      Ast.FunctionOf
        ( List.map
            (fun (_, type_, _) -> checked_type_to_ast type_)
            generic.generic_named_params,
          checked_type_to_ast generic.generic_return )
  | TVar var -> Ast.Named var.name
  | TError -> Ast.Unit
