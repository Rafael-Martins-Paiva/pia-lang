type tyvar = Check_types.tyvar = {
  id : int;
  name : string;
  mutable link : ty option;
}

and generic_fun = Check_types.generic_fun = {
  generic_params : string list;
  generic_constraints : (string * string list) list;
  generic_constraint_args : (string * string * ty list) list;
  generic_named_params : (string * ty * Ast.expression option) list;
  generic_return : ty;
}

and ty = Check_types.ty =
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

type trust_clause = Check_attributes.trust_clause =
  | TSigned of string
  | THash of string
  | TRequireSigned of string option
  | TRejectIfUnsigned
  | TRoot of string
  | TAllow of string

let trust_clause_name = Check_attributes.trust_clause_name
let known_caps = Check_attributes.known_caps
let known_effects = Check_attributes.known_effects
let known_policies = Check_attributes.known_policies
let known_confirmations = Check_attributes.known_confirmations

type error = Check_error.error = {
  code : string;
  message : string;
  span : Span.t option;
  notes : string list;
  hints : string list;
}

exception Check_error = Check_error.Check_error

let current_span = Check_error.current_span
let fail = Check_error.fail
let fresh_var = Check_types.fresh_var
let fresh_named_var = Check_types.fresh_named_var
let prune = Check_types.prune
let occurs = Check_types.occurs
let unify = Check_types.unify
let type_mismatch = Check_types.type_mismatch
let type_name = Check_types.type_name

type field_info = Check_patterns.field_info = {
  field_name : string;
  field_type : ty;
  field_default : Ast.expression option;
}

type enum_case_info = Check_patterns.enum_case_info = {
  enum_case_name : string;
  enum_payload : ty list;
  enum_payload_names : string list;
}

type type_kind = Check_patterns.type_kind =
  | RecordType of field_info list
  | EnumType of enum_case_info list

type type_info = Check_patterns.type_info = {
  type_qualified_name : string;
  type_module : string;
  type_short_name : string;
  type_attributes : Ast.attribute list;
  type_params : string list;
  type_param_constraints : (string * string list) list;
  type_param_constraint_args : (string * string * ty list) list;
  kind : type_kind;
}

type constructor_kind = Check_patterns.constructor_kind =
  | EnumConstructor
  | RecordConstructor
  | ExceptionConstructor

type constructor_info = Check_patterns.constructor_info = {
  ctor_qualified_name : string;
  ctor_short_name : string;
  ctor_module : string;
  ctor_kind : constructor_kind;
  ctor_type : string;
}

type param_info = {
  param_name : string;
  param_type : ty;
  param_default : Ast.expression option;
}

type function_info = {
  func_qualified_name : string;
  func_short_name : string;
  func_module : string;
  func_type_params : string list;
  func_type_constraints : (string * string list) list;
  func_type_constraint_args : (string * string * ty list) list;
  func_scheme_vars : tyvar list;
  func_params : param_info list;
  func_return : ty;
  func_attributes : Ast.attribute list;
  func_caps : string list option;
  func_effects : string list option;
  func_privileges : Check_attributes.privilege list option;
  func_trust : trust_clause list;
  func_secret_return : bool;
  func_exposed : bool;
  func_extern : string option;
  func_lifetime_params : string list;
  func_lifetime_bounds : (string * string) list;
}

type value_info = {
  value_qualified_name : string;
  value_short_name : string;
  value_module : string;
  value_type : ty;
  value_attributes : Ast.attribute list;
  value_secret : bool;
  value_privileges : Check_attributes.privilege list option;
}

type trait_method_info = {
  trait_method_name : string;
  trait_method_type_params : string list;
  trait_method_lifetime_params : string list;
  trait_method_lifetime_bounds : (string * string) list;
  trait_method_type_constraints : (string * string list) list;
  trait_method_type_constraint_args : (string * string * ty list) list;
  trait_method_params : (string * ty) list;
  trait_method_return : ty;
  trait_method_default : Ast.statement list option;
}

type trait_info = {
  trait_qualified_name : string;
  trait_short_name : string;
  trait_type_params : string list;
  trait_supertraits : (string * ty list) list;
  trait_associated_types : string list;
  trait_associated_type_params : (string * string list) list;
  trait_associated_defaults : (string * ty) list;
  trait_methods : trait_method_info list;
}

type trait_dictionary_requirement = {
  dictionary_param_name : string;
  dictionary_type_param : string;
  dictionary_trait_name : string;
  dictionary_type_args : ty list;
  dictionary_method_name : string;
}

type trait_impl_info = {
  impl_trait_name : string;
  impl_type_key : string;
  impl_type_params : string list;
  impl_constraints : (string * string * ty list) list;
  impl_lifetime_bounds : (string * string) list;
  impl_target_type : ty;
  impl_trait_type_args : ty list;
  impl_associated_types : (string * string list * ty) list;
  impl_method_name : string;
  impl_func_name : string;
  impl_runtime_tag : string;
  impl_runtime_name : string;
}

type registry = {
  types : (string, type_info) Hashtbl.t;
  type_aliases : (string, string * string list * Ast.type_expr) Hashtbl.t;
  constructors : (string, constructor_info) Hashtbl.t;
  functions : (string, function_info) Hashtbl.t;
  traits : (string, trait_info) Hashtbl.t;
  trait_impls : (string, trait_impl_info list) Hashtbl.t;
  values : (string, value_info) Hashtbl.t;
  (* Facade re-export map: facade-qualified name -> origin-qualified
     name, for imported names a module lists in its #[expose]. *)
  reexports : (string, string) Hashtbl.t;
  exception_payloads : (string, ty list) Hashtbl.t;
  exception_payload_names : (string, string list) Hashtbl.t;
  exception_type_params : (string, string list) Hashtbl.t;
  modules : (string, module_info) Hashtbl.t;
}

and module_info = {
  module_name : string;
  module_path : string;
  exposed_names : string list;
  exposed_all : bool;
  defined_names : string list;
  module_caps : string list option;
  module_effects : string list option;
  module_privileges : Check_attributes.privilege list option;
  module_trust : trust_clause list;
  module_policy : string list;
  module_confirmations : string list;
}

let registry () =
  {
    types = Hashtbl.create 64;
    type_aliases = Hashtbl.create 32;
    constructors = Hashtbl.create 64;
    functions = Hashtbl.create 64;
    traits = Hashtbl.create 32;
    trait_impls = Hashtbl.create 32;
    values = Hashtbl.create 64;
    reexports = Hashtbl.create 32;
    exception_payloads = Hashtbl.create 32;
    exception_payload_names = Hashtbl.create 32;
    exception_type_params = Hashtbl.create 32;
    modules = Hashtbl.create 32;
  }

type aliases = Check_types.aliases = {
  names : (string, string) Hashtbl.t;
  type_names : (string, string) Hashtbl.t;
}

let aliases = Check_types.aliases

(* Follow facade re-export chains to the origin-qualified name.
   The visited list bounds the walk if a hand-built registry ever
   contains a cycle (loader-collected graphs are acyclic). *)
let canonical registry name =
  let rec follow seen name =
    if List.mem name seen then name
    else
      match Hashtbl.find_opt registry.reexports name with
      | None -> name
      | Some next -> follow (name :: seen) next
  in
  follow [] name

let module_key name = String.concat "::" (String.split_on_char '.' name)
let qualified module_name name = module_key module_name ^ "::" ^ name
let attribute = Check_attributes.attribute
let attribute_payload = Check_attributes.attribute_payload
let has_attribute = Check_attributes.has_attribute
let check_duplicate_attributes = Check_attributes.check_duplicate_attributes
let check_unknown_attributes = Check_attributes.check_unknown_attributes
let check_values = Check_attributes.check_values
let caps_of = Check_attributes.caps_of
let effects_of = Check_attributes.effects_of
let privileges_of = Check_attributes.privileges_of
let quoted_after = Check_attributes.quoted_after
let quoted_required = Check_attributes.quoted_required
let parse_trust_clause = Check_attributes.parse_trust_clause
let trust_of = Check_attributes.trust_of
let secret_of = Check_attributes.secret_of
let validate_confirm = Check_attributes.validate_confirm
let validate_policy = Check_attributes.validate_policy
let validate_derive = Check_attributes.validate_derive

(* Lifetime bounds ('a: 'b in bracket lists or where clauses)
   arrive through the ordinary constraint lists, keyed by the
   lifetime name. Partition them out before type-constraint
   machinery sees the decl: validate both ends are declared
   lifetimes and return (bounds, filtered constraints,
   filtered constraint args). [allowed] lists every lifetime
   name in scope (own params plus enclosing ones for closures). *)
let is_lifetime_name name = String.starts_with ~prefix:"'" name

(* Lifetime names mentioned in a type expression, in
   first-appearance order: bare atoms ('a), reference heads
   (&'a / &'a mut), and nested arguments. *)
let lifetime_names_of_type_expr ?(include_atoms = false) type_expr =
  let found = ref [] in
  let add name =
    if is_lifetime_name name && not (List.mem name !found) then
      found := !found @ [ name ]
  in
  let rec visit = function
    | Ast.Named name -> if include_atoms then add name
    | Ast.Apply (name, args) ->
        (if String.starts_with ~prefix:"&'" name then
           (* head is "&'a" or "&'a mut"; strip the leading & *)
           let head = String.sub name 1 (String.length name - 1) in
           add
             (match String.split_on_char ' ' head with
             | lifetime :: _ -> lifetime
             | [] -> ""));
        List.iter visit args
    | Ast.TypeProjection (_, _, args) -> List.iter visit args
    | Ast.ListOf inner | Ast.OptionOf inner -> visit inner
    | Ast.ResultOf (ok, error) ->
        visit ok;
        visit error
    | Ast.TupleOf items -> List.iter visit items
    | Ast.FunctionOf (params, return_type) ->
        List.iter visit params;
        visit return_type
    | Ast.Unit | Ast.Bool | Ast.Int | Ast.Float | Ast.Str | Ast.Bytes -> ()
  in
  visit type_expr;
  !found

(* Signature lifetime inference: lifetime names used in the
   given type expressions or as bound ends, minus [declared],
   in first-appearance order. *)
let inferred_lifetime_params ?(include_atoms = true) declared type_exprs
    constraints constraint_args =
  (* Bounds ends are never inferred: a bound may only relate
     lifetimes declared in the binder or inferred from the
     signature's annotations. ([constraints]/[constraint_args]
     are accepted for signature symmetry.) *)
  let _ = (constraints, constraint_args) in
  let candidates =
    List.concat_map (lifetime_names_of_type_expr ~include_atoms) type_exprs
  in
  let rec collect seen = function
    | [] -> List.rev seen
    | name :: rest ->
        if List.mem name declared || List.mem name seen then collect seen rest
        else collect (name :: seen) rest
  in
  collect [] candidates

(* Lifetime names used in a statement body, in first-appearance
   order: borrow regions (borrow x as 'a:) and reference
   creations (&'a x / &'a mut x, desugared to __ref calls with a
   string-lifetime argument), plus lifetimes in let annotations.
   Nested closures are a scope boundary: their bodies are
   scanned by closure inference, never by the enclosing body. *)
let lifetime_names_of_statements statements =
  let found = ref [] in
  let add name =
    if is_lifetime_name name && not (List.mem name !found) then
      found := !found @ [ name ]
  in
  let rec visit_expr = function
    | Ast.Literal _ | Ast.Variable _ | Ast.Constructor _
    | Ast.ConstructorValue _ ->
        ()
    | Ast.Closure _ -> ()
    | Ast.List items
    | Ast.SetLiteral items
    | Ast.ArrayLiteral items
    | Ast.Tuple items ->
        List.iter visit_expr items
    | Ast.MapLiteral pairs ->
        List.iter
          (fun (key, value) ->
            visit_expr key;
            visit_expr value)
          pairs
    | Ast.Call (callee, arguments) ->
        (match callee with
        | Ast.Variable ("__ref" | "__ref_mut") -> (
            match arguments with
            | [
             _;
             { Ast.value = Ast.Literal (Ast.StringLiteral text); Ast.name = _ };
            ] ->
                add text
            | _ -> ())
        | _ -> ());
        visit_expr callee;
        List.iter
          (fun (argument : Ast.argument) -> visit_expr argument.value)
          arguments
    | Ast.CallIndirect (callee, arguments) ->
        visit_expr callee;
        List.iter
          (fun (argument : Ast.argument) -> visit_expr argument.value)
          arguments
    | Ast.Field (expr, _) -> visit_expr expr
    | Ast.Binary (_, left, right) ->
        visit_expr left;
        visit_expr right
    | Ast.Unary (_, expr) -> visit_expr expr
    | Ast.Conditional (cond, then_expr, else_expr) ->
        visit_expr cond;
        visit_expr then_expr;
        visit_expr else_expr
    | Ast.Match (expr, cases) ->
        visit_expr expr;
        List.iter visit_case cases
    | Ast.Raise expr -> visit_expr expr
    | Ast.Try (body, cases) ->
        visit_stmts body;
        List.iter visit_case cases
    | Ast.TryFinally (body, cases, finally_body) ->
        visit_stmts body;
        List.iter visit_case cases;
        visit_stmts finally_body
    | Ast.FString parts ->
        List.iter
          (function
            | Ast.FLiteral _ -> () | Ast.FExpression expr -> visit_expr expr)
          parts
    | Ast.Index (collection, index) ->
        visit_expr collection;
        visit_expr index
    | Ast.Propagate expr -> visit_expr expr
  and visit_case (case : Ast.case) =
    (match case.Ast.guard with Some guard -> visit_expr guard | None -> ());
    visit_stmts case.Ast.body
  and visit_stmt = function
    | Ast.Expr expr -> visit_expr expr
    | Ast.Let decl ->
        (match decl.Ast.let_type with
        | Some type_expr ->
            List.iter add
              (lifetime_names_of_type_expr ~include_atoms:true type_expr)
        | None -> ());
        visit_expr decl.Ast.let_value
    | Ast.Assign (_, expr, _)
    | Ast.FieldAssign (_, _, expr, _)
    | Ast.NestedFieldAssign (_, _, expr, _) ->
        visit_expr expr
    | Ast.IndexAssign (_, index, expr, _) ->
        visit_expr index;
        visit_expr expr
    | Ast.Return (Some expr, _) -> visit_expr expr
    | Ast.Return (None, _) -> ()
    | Ast.If stmt -> (
        visit_expr stmt.Ast.condition;
        visit_stmts stmt.Ast.then_body;
        List.iter
          (fun (cond, body) ->
            visit_expr cond;
            visit_stmts body)
          stmt.Ast.elifs;
        match stmt.Ast.else_body with
        | Some body -> visit_stmts body
        | None -> ())
    | Ast.While (cond, body, _) ->
        visit_expr cond;
        visit_stmts body
    | Ast.For (_, collection, body, _) ->
        visit_expr collection;
        visit_stmts body
    | Ast.With (_, body, _) -> visit_stmts body
    | Ast.Borrow (_, _, region, body, _) ->
        (match region with Some name -> add name | None -> ());
        visit_stmts body
    | Ast.SpawnScope (body, _) -> visit_stmts body
    | Ast.Select (cases, _) ->
        List.iter
          (fun (case : Ast.select_case) ->
            (match case.Ast.select_expr with
            | Some expr -> visit_expr expr
            | None -> ());
            visit_stmts case.Ast.select_body)
          cases
    | Ast.Errdefer body -> visit_stmts body
    | Ast.Break | Ast.Continue -> ()
  and visit_stmts statements = List.iter visit_stmt statements in
  visit_stmts statements;
  !found

(* Type-declaration inference: lifetimes mentioned anywhere in
   field/payload/target types (bare atoms and ref heads) become
   parameters of the declaration when absent from its binder. *)
let inferred_decl_lifetime_params declared type_exprs =
  inferred_lifetime_params ~include_atoms:true declared type_exprs [] []

let extract_lifetime_bounds allowed constraints constraint_args =
  let is_lifetime name = String.starts_with ~prefix:"'" name in
  let bounds = ref [] in
  let check_bound source target =
    if not (List.mem source allowed) then
      Check_error.fail ~code:"E_BORROW"
        ~message:("lifetime bound on unknown lifetime `" ^ source ^ "`")
        ();
    if not (is_lifetime target) then
      Check_error.fail ~code:"E_BORROW"
        ~message:("lifetime bound target `" ^ target ^ "` must be a lifetime")
        ();
    if not (List.mem target allowed) then
      Check_error.fail ~code:"E_BORROW"
        ~message:("lifetime bound on unknown lifetime `" ^ target ^ "`")
        ();
    if not (List.mem (source, target) !bounds) then
      bounds := (source, target) :: !bounds
  in
  List.iter
    (fun (param, targets) ->
      if is_lifetime param then List.iter (check_bound param) targets)
    constraints;
  List.iter
    (fun (param, target, args) ->
      if is_lifetime param then (
        if args <> [] then
          Check_error.fail ~code:"E_BORROW"
            ~message:"lifetime bounds cannot have type arguments" ();
        check_bound param target))
    constraint_args;
  ( List.rev !bounds,
    List.filter (fun (param, _) -> not (is_lifetime param)) constraints,
    List.filter (fun (param, _, _) -> not (is_lifetime param)) constraint_args
  )
