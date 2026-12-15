type tyvar = Check_types.tyvar = {
  id : int;
  name : string;
  mutable link : ty option;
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
let prune = Unify.prune
let occurs = Unify.occurs
let unify = Unify.unify
let type_mismatch = Unify.type_mismatch
let type_name = Unify.type_name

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
  func_trust : trust_clause list;
  func_secret_return : bool;
  func_exposed : bool;
}

type value_info = {
  value_qualified_name : string;
  value_short_name : string;
  value_module : string;
  value_type : ty;
  value_attributes : Ast.attribute list;
  value_secret : bool;
}

type trait_method_info = {
  trait_method_name : string;
  trait_method_params : (string * ty) list;
  trait_method_return : ty;
}

type trait_info = {
  trait_qualified_name : string;
  trait_short_name : string;
  trait_type_params : string list;
  trait_associated_types : string list;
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
  impl_trait_type_args : ty list;
  impl_associated_types : (string * ty) list;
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
    exception_payloads = Hashtbl.create 32;
    exception_payload_names = Hashtbl.create 32;
    exception_type_params = Hashtbl.create 32;
    modules = Hashtbl.create 32;
  }

type aliases = Env.aliases = {
  names : (string, string) Hashtbl.t;
  type_names : (string, string) Hashtbl.t;
}

let aliases = Env.aliases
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
let quoted_after = Check_attributes.quoted_after
let quoted_required = Check_attributes.quoted_required
let parse_trust_clause = Check_attributes.parse_trust_clause
let trust_of = Check_attributes.trust_of
let secret_of = Check_attributes.secret_of
let validate_confirm = Check_attributes.validate_confirm
let validate_policy = Check_attributes.validate_policy
let validate_derive = Check_attributes.validate_derive

let find_in table name =
  if Hashtbl.mem table name then Some (Hashtbl.find table name) else None

let known_named_type registry name =
  Hashtbl.mem registry.types name || Hashtbl.mem registry.type_aliases name

let named_type_arity registry name =
  match find_in registry.types name with
  | Some type_info -> List.length type_info.type_params
  | None -> (
      match find_in registry.type_aliases name with
      | Some (_, type_params, _) -> List.length type_params
      | None -> 0)

let rec find_type_in_ancestors current_module registry name =
  let key = current_module ^ "::" ^ name in
  if known_named_type registry key then Some key
  else
    match String.rindex_opt current_module ':' with
    | Some colon when colon > 0 && current_module.[colon - 1] = ':' ->
        find_type_in_ancestors
          (String.sub current_module 0 (colon - 1))
          registry name
    | _ -> None

let find_module_key current_module registry name =
  if Hashtbl.mem registry.modules name then Some name
  else
    let rec scan current =
      let candidate = current ^ "::" ^ name in
      if Hashtbl.mem registry.modules candidate then Some candidate
      else
        match String.rindex_opt current ':' with
        | Some colon when colon > 0 && current.[colon - 1] = ':' ->
            scan (String.sub current 0 (colon - 1))
        | _ -> None
    in
    scan current_module

let resolve_type_name current_module aliases registry name =
  if known_named_type registry name then name
  else
    let name_key = module_key name in
    let relative_name = qualified current_module name_key in
    if known_named_type registry relative_name then relative_name
    else
      match find_type_in_ancestors current_module registry name_key with
      | Some key -> key
      | None -> (
          match String.rindex_opt name '.' with
          | Some dot -> (
              let module_name = String.sub name 0 dot in
              let type_name =
                String.sub name (dot + 1) (String.length name - dot - 1)
              in
              let absolute_name = qualified module_name type_name in
              if known_named_type registry absolute_name then absolute_name
              else
                match
                  find_module_key current_module registry
                    (module_key module_name)
                with
                | Some module_key ->
                    let key = module_key ^ "::" ^ type_name in
                    if known_named_type registry key then key else name
                | None -> name)
          | None ->
              if Hashtbl.mem aliases.type_names name then
                Hashtbl.find aliases.type_names name
              else name)

let substitute_type = Subst.substitute_type

let func_type_scheme_vars func =
  let rec take count items =
    if count = 0 then []
    else
      match items with
      | [] -> []
      | item :: rest -> item :: take (count - 1) rest
  in
  take (List.length func.func_type_params) func.func_scheme_vars

let func_projection_scheme_vars func =
  let rec drop count items =
    if count = 0 then items
    else match items with [] -> [] | _ :: rest -> drop (count - 1) rest
  in
  drop (List.length func.func_type_params) func.func_scheme_vars

let func_type_param_names func =
  func.func_type_params
  @ List.map (fun var -> var.name) (func_projection_scheme_vars func)

let func_type_param_env func =
  let real_params =
    List.map
      (fun (name, var) -> (name, TVar var))
      (List.combine func.func_type_params (func_type_scheme_vars func))
  in
  let projections =
    List.map
      (fun var -> (var.name, TVar var))
      (func_projection_scheme_vars func)
  in
  real_params @ projections

let type_contains_vars type_ =
  let rec scan type_ =
    match type_ with
    | TVar _ -> true
    | TUnit | TBool | TInt | TFloat | TStr | TBytes | TError -> false
    | TList item | TOption item -> scan item
    | TTuple items | TNamed (_, items) -> List.exists scan items
    | TResult (ok, error) -> scan ok || scan error
    | TFun (params, return) -> List.exists scan params || scan return
    | TFunNamed (params, return) ->
        List.exists (fun (_, type_, _) -> scan type_) params || scan return
  in
  scan type_

let rec type_of current_module aliases registry type_expr =
  type_of_with_params current_module aliases registry [] type_expr

and type_of_with_params current_module aliases registry type_params type_expr =
  type_of_expanding current_module aliases registry [] type_params type_expr

and type_of_expanding current_module aliases registry expanding type_params
    type_expr =
  match type_expr with
  | Ast.Unit -> TUnit
  | Ast.Bool -> TBool
  | Ast.Int -> TInt
  | Ast.Float -> TFloat
  | Ast.Str -> TStr
  | Ast.Bytes -> TBytes
  | Ast.TypeProjection (base, associated_type) -> (
      let projection_key = base ^ "::" ^ associated_type in
      match List.assoc_opt projection_key type_params with
      | Some type_ -> type_
      | None ->
          fail ~code:"E_TYPE_UNKNOWN"
            ~message:("unknown type projection `" ^ projection_key ^ "`")
            ())
  | Ast.Named name -> (
      match List.assoc_opt name type_params with
      | Some type_ -> type_
      | None -> (
          let resolved =
            resolve_type_name current_module aliases registry name
          in
          match find_in registry.type_aliases resolved with
          | Some (alias_module, _, target) ->
              if List.mem resolved expanding then
                fail ~code:"E_TYPE_ALIAS_CYCLE"
                  ~message:("recursive type alias `" ^ name ^ "`")
                  ();
              type_of_expanding alias_module aliases registry
                (resolved :: expanding) [] target
          | None -> TNamed (resolved, [])))
  | Ast.Apply (name, args) -> (
      let args =
        List.map
          (type_of_expanding current_module aliases registry expanding
             type_params)
          args
      in
      let check_arity expected =
        let actual = List.length args in
        if actual <> expected then
          fail ~code:"E_TYPE_ARITY"
            ~message:
              ("type `" ^ name ^ "` expects " ^ string_of_int expected
             ^ " type argument(s), got " ^ string_of_int actual)
            ()
      in
      match name with
      | "list" ->
          check_arity 1;
          TList (List.hd args)
      | "option" ->
          check_arity 1;
          TOption (List.hd args)
      | "result" ->
          check_arity 2;
          TResult (List.nth args 0, List.nth args 1)
      | _ -> (
          let resolved =
            resolve_type_name current_module aliases registry name
          in
          match find_in registry.type_aliases resolved with
          | Some (alias_module, alias_params, target) ->
              check_arity (List.length alias_params);
              if List.mem resolved expanding then
                fail ~code:"E_TYPE_ALIAS_CYCLE"
                  ~message:("recursive type alias `" ^ name ^ "`")
                  ();
              let alias_env =
                if List.length alias_params = List.length args then
                  List.map2 (fun name value -> (name, value)) alias_params args
                else []
              in
              type_of_expanding alias_module aliases registry
                (resolved :: expanding) alias_env target
          | None -> TNamed (resolved, args)))
  | Ast.ListOf item ->
      TList
        (type_of_expanding current_module aliases registry expanding type_params
           item)
  | Ast.OptionOf item ->
      TOption
        (type_of_expanding current_module aliases registry expanding type_params
           item)
  | Ast.ResultOf (ok, error) ->
      TResult
        ( type_of_expanding current_module aliases registry expanding
            type_params ok,
          type_of_expanding current_module aliases registry expanding
            type_params error )
  | Ast.TupleOf items ->
      TTuple
        (List.map
           (type_of_expanding current_module aliases registry expanding
              type_params)
           items)
  | Ast.FunctionOf (params, return) ->
      TFun
        ( List.map
            (type_of_expanding current_module aliases registry expanding
               type_params)
            params,
          type_of_expanding current_module aliases registry expanding
            type_params return )

let rec check_type_known current_module aliases registry type_expr =
  check_type_known_with_params current_module aliases registry [] type_expr

and check_type_known_with_params current_module aliases registry type_params
    type_expr =
  let rec check = function
    | Ast.TypeProjection (base, associated_type) ->
        let projection_key = base ^ "::" ^ associated_type in
        if List.mem projection_key type_params then ()
        else
          fail ~code:"E_TYPE_UNKNOWN"
            ~message:("unknown type projection `" ^ projection_key ^ "`")
            ()
    | Ast.Named name ->
        if List.mem name type_params then ()
        else
          let resolved =
            resolve_type_name current_module aliases registry name
          in
          if not (known_named_type registry resolved) then
            fail ~code:"E_TYPE_UNKNOWN"
              ~message:("unknown type `" ^ name ^ "`")
              ();
          let expected_arity = named_type_arity registry resolved in
          if expected_arity <> 0 then
            fail ~code:"E_TYPE_ARITY"
              ~message:
                ("type `" ^ name ^ "` expects "
                ^ string_of_int expected_arity
                ^ " type argument(s), got 0")
              ()
    | Ast.Apply (name, args) ->
        List.iter check args;
        let actual_arity = List.length args in
        let check_arity expected =
          if actual_arity <> expected then
            fail ~code:"E_TYPE_ARITY"
              ~message:
                ("type `" ^ name ^ "` expects " ^ string_of_int expected
               ^ " type argument(s), got " ^ string_of_int actual_arity)
              ()
        in
        if name = "list" then check_arity 1
        else if name = "option" then check_arity 1
        else if name = "result" then check_arity 2
        else
          let resolved =
            resolve_type_name current_module aliases registry name
          in
          if not (known_named_type registry resolved) then
            fail ~code:"E_TYPE_UNKNOWN"
              ~message:("unknown type `" ^ name ^ "`")
              ();
          let expected_arity = named_type_arity registry resolved in
          check_arity expected_arity
    | Ast.ListOf item | Ast.OptionOf item -> check item
    | Ast.ResultOf (ok, error) ->
        check ok;
        check error
    | Ast.TupleOf items -> List.iter check items
    | Ast.FunctionOf (params, return) ->
        List.iter check params;
        check return
    | _ -> ()
  in
  check type_expr

let int_of_literal = Check_literal.int_of_literal
let render_integer_literal = Check_literal.render_integer_literal
let float_of_literal = Check_literal.float_of_literal

let resolve_name _current_module aliases name =
  let name = String.concat "::" (String.split_on_char '.' name) in
  if String.contains name ':' then name
  else if Hashtbl.mem aliases.names name then Hashtbl.find aliases.names name
  else name

let rec find_in_ancestors table current_module name =
  match find_in table (current_module ^ "::" ^ name) with
  | Some _ as found -> found
  | None -> (
      match String.rindex_opt current_module ':' with
      | Some colon when colon > 0 && current_module.[colon - 1] = ':' ->
          find_in_ancestors table (String.sub current_module 0 (colon - 1)) name
      | _ -> None)

let find_function current_module aliases registry name =
  let name = resolve_name current_module aliases name in
  match find_in registry.functions name with
  | Some _ as found -> found
  | None -> (
      let local = qualified current_module name in
      match find_in registry.functions local with
      | Some _ as found -> found
      | None -> find_in_ancestors registry.functions current_module name)

let find_constructor current_module aliases registry name =
  let name = String.concat "::" (String.split_on_char '.' name) in
  match find_in registry.constructors name with
  | Some _ as found -> found
  | None -> (
      match find_in aliases.names name with
      | Some target -> find_in registry.constructors target
      | None -> (
          match
            find_in registry.constructors (qualified current_module name)
          with
          | Some _ as found -> found
          | None -> find_in_ancestors registry.constructors current_module name)
      )

let find_value current_module aliases registry name =
  let name = resolve_name current_module aliases name in
  match find_in registry.values name with
  | Some _ as found -> found
  | None -> (
      match find_in registry.values (qualified current_module name) with
      | Some _ as found -> found
      | None -> find_in_ancestors registry.values current_module name)

let unseal_modules = ref []

let check_ctor_exposure registry current_module (ctor : constructor_info) =
  if ctor.ctor_module <> current_module then (
    let module_info =
      match find_in registry.modules ctor.ctor_module with
      | Some module_info -> module_info
      | None ->
          fail ~code:"E_IMPORT_UNKNOWN_MODULE"
            ~message:"unknown constructor module" ()
    in
    let type_short_name =
      match find_in registry.types ctor.ctor_type with
      | Some type_info -> type_info.type_short_name
      | None -> ctor.ctor_short_name
    in
    let unseal_allowed =
      List.mem "*" !unseal_modules || List.mem ctor.ctor_module !unseal_modules
    in
    let type_opaque =
      match find_in registry.types ctor.ctor_type with
      | Some type_info ->
          List.exists
            (fun (attribute : Ast.attribute) -> attribute.name = "opaque")
            type_info.type_attributes
      | None -> false
    in
    if type_opaque && not unseal_allowed then
      fail ~code:"E_CONSTRUCTOR_UNEXPOSED"
        ~message:
          ("opaque type `" ^ type_short_name
         ^ "` cannot be constructed outside `" ^ ctor.ctor_module ^ "`")
        ();
    if
      (not module_info.exposed_all)
      && (not unseal_allowed)
      && not
           (List.mem ctor.ctor_short_name module_info.exposed_names
           || List.mem type_short_name module_info.exposed_names
           || List.mem ctor.ctor_type module_info.exposed_names)
    then
      fail ~code:"E_CONSTRUCTOR_UNEXPOSED"
        ~message:
          ("constructor `" ^ ctor.ctor_short_name
         ^ "` is not exposed by module `" ^ ctor.ctor_module ^ "`")
        ~hints:
          [
            "expose the constructor, expose only the type for opaque \
             construction, or call an exposed wrapper";
          ]
        ())

let check_call_exposure current_module name func =
  let unseal_allowed =
    List.mem "*" !unseal_modules || List.mem func.func_module !unseal_modules
  in
  if
    func.func_module <> current_module
    && (not func.func_exposed) && not unseal_allowed
  then
    fail ~code:"E_IMPORT_UNEXPOSED"
      ~message:
        ("`" ^ func.func_short_name ^ "` is not exposed by module `"
       ^ func.func_module ^ "`")
      ~notes:
        [
          "inside a module all items are visible; outside only #[expose] names";
        ]
      ~hints:
        [
          "add `" ^ func.func_short_name ^ "` to #[expose] in `"
          ^ func.func_module ^ "`, or call an exposed wrapper";
        ]
      ();
  ignore name

let check_no_dynamic_eval name =
  if name = "eval" || name = "exec" then
    fail ~code:"E_DYNAMIC_EVAL" ~message:"dynamic eval/exec is prohibited" ()

let rec secret_expression current_module aliases registry vars expression =
  match expression with
  | Ast.Variable name -> (
      match find_value current_module aliases registry name with
      | Some value -> value.value_secret
      | None -> false)
  | Ast.Call (Ast.Variable "declassify", _) -> false
  | Ast.Call (Ast.Variable name, arguments) ->
      (match find_function current_module aliases registry name with
      | Some func when func.func_secret_return -> true
      | _ -> false)
      || List.exists
           (fun (argument : Ast.argument) ->
             secret_expression current_module aliases registry vars
               argument.value)
           arguments
  | Ast.CallIndirect (callee, arguments) ->
      secret_expression current_module aliases registry vars callee
      || List.exists
           (fun (argument : Ast.argument) ->
             secret_expression current_module aliases registry vars
               argument.value)
           arguments
  | Ast.Binary (_, left, right) ->
      secret_expression current_module aliases registry vars left
      || secret_expression current_module aliases registry vars right
  | Ast.Unary (_, operand) ->
      secret_expression current_module aliases registry vars operand
  | Ast.FString parts ->
      List.exists
        (fun part ->
          match part with
          | Ast.FExpression expression ->
              secret_expression current_module aliases registry vars expression
          | Ast.FLiteral _ -> false)
        parts
  | _ -> false

let type_params_for registry type_name =
  match find_in registry.types type_name with
  | Some type_info -> type_info.type_params
  | None -> []

let replacements = Subst.replacements
let instantiate = Subst.instantiate
let fresh_type_args = Subst.fresh_type_args

let constructor_type_args registry (ctor : constructor_info) scrutinee_type =
  let type_params = type_params_for registry ctor.ctor_type in
  let arity = List.length type_params in
  match prune scrutinee_type with
  | TNamed (type_name, args)
    when type_name = ctor.ctor_type && List.length args = arity ->
      args
  | _ ->
      let args = fresh_type_args type_params in
      unify scrutinee_type (TNamed (ctor.ctor_type, args));
      args

module Patterns = Check_patterns.Make (struct
  type nonrec registry = registry
  type nonrec aliases = aliases

  let find_constructor = find_constructor
  let check_ctor_exposure = check_ctor_exposure
  let constructor_type_args = constructor_type_args
  let find_type registry name = Hashtbl.find registry.types name
  let find_type_opt registry name = find_in registry.types name

  let find_exception_payload registry name =
    find_in registry.exception_payloads name

  let find_exception_payload_names registry name =
    find_in registry.exception_payload_names name

  let find_exception_type_params registry name =
    find_in registry.exception_type_params name
end)

let scheme_var_has_constraint current_function (var : tyvar) constraint_name =
  match List.assoc_opt var.name current_function.func_type_constraints with
  | Some constraints -> List.mem constraint_name constraints
  | None -> false

let constructor_short = Check_pattern_util.constructor_short

let rec trait_type_key type_ =
  match prune type_ with
  | TUnit -> "unit"
  | TBool -> "bool"
  | TInt -> "int"
  | TFloat -> "float"
  | TStr -> "str"
  | TBytes -> "bytes"
  | TList item -> "list[" ^ trait_type_key item ^ "]"
  | TTuple items ->
      "(" ^ String.concat ", " (List.map trait_type_key items) ^ ")"
  | TOption item -> "option[" ^ trait_type_key item ^ "]"
  | TResult (ok, error) ->
      "result[" ^ trait_type_key ok ^ ", " ^ trait_type_key error ^ "]"
  | TNamed (name, args) ->
      if args = [] then name
      else name ^ "[" ^ String.concat ", " (List.map trait_type_key args) ^ "]"
  | TFun (params, return) ->
      "("
      ^ String.concat ", " (List.map trait_type_key params)
      ^ ") -> " ^ trait_type_key return
  | TFunNamed (params, return) ->
      let rendered_params =
        List.map
          (fun (name, type_, _) -> name ^ ": " ^ trait_type_key type_)
          params
      in
      "(" ^ String.concat ", " rendered_params ^ ") -> " ^ trait_type_key return
  | TVar var -> var.name
  | TError -> "error"

let known_type_constraints = [ "Ordered"; "Eq"; "Num"; "Show"; "Clone" ]
let dictionary_argument value = { Ast.name = Some "__pia_dictionary"; value }

let rendered_type_args type_args =
  if type_args = [] then ""
  else "[" ^ String.concat ", " (List.map trait_type_key type_args) ^ "]"

let safe_component value =
  String.map
    (fun char ->
      match char with
      | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '_' -> char
      | _ -> '_')
    value

let trait_dispatch_name ?(type_args = []) trait_name method_name =
  let type_args_suffix =
    let rendered = rendered_type_args type_args in
    if rendered = "" then "" else "_" ^ safe_component rendered
  in
  "__trait_dispatch_"
  ^ safe_component (constructor_short trait_name)
  ^ type_args_suffix ^ "_" ^ safe_component method_name

let rec trait_dictionary_type_has_vars type_ =
  match prune type_ with
  | TVar _ -> true
  | TList item | TOption item -> trait_dictionary_type_has_vars item
  | TTuple items | TNamed (_, items) ->
      List.exists trait_dictionary_type_has_vars items
  | TResult (ok, error) ->
      trait_dictionary_type_has_vars ok || trait_dictionary_type_has_vars error
  | TFun (params, return) ->
      List.exists trait_dictionary_type_has_vars params
      || trait_dictionary_type_has_vars return
  | TFunNamed (params, return) ->
      List.exists
        (fun (_, type_, _) -> trait_dictionary_type_has_vars type_)
        params
      || trait_dictionary_type_has_vars return
  | TUnit | TBool | TInt | TFloat | TStr | TBytes | TError -> false

let trait_dictionary_param_name dispatch_name = "__pia_dict_" ^ dispatch_name

let shared_dictionary_param type_param kind =
  trait_dictionary_param_name (type_param ^ "_" ^ constructor_short kind)

let checked_kind_dictionary_param type_param kind =
  shared_dictionary_param type_param kind

let checked_kind_dictionary_requirements (func : function_info) =
  List.concat_map
    (fun (type_param, constraints) ->
      let checked_kinds =
        List.filter
          (fun kind -> List.mem kind known_type_constraints)
          constraints
      in
      List.map
        (fun kind ->
          {
            dictionary_param_name =
              checked_kind_dictionary_param type_param kind;
            dictionary_type_param = type_param;
            dictionary_trait_name = kind;
            dictionary_type_args = [];
            dictionary_method_name = "";
          })
        checked_kinds)
    func.func_type_constraints

let user_trait_dictionary_requirements registry (func : function_info) =
  List.concat_map
    (fun (type_param, constraints) ->
      List.concat_map
        (fun constraint_name ->
          if not (Hashtbl.mem registry.traits constraint_name) then []
          else
            let checked_args =
              match
                List.find_opt
                  (fun (param, name, _) ->
                    param = type_param && name = constraint_name)
                  func.func_type_constraint_args
              with
              | Some (_, _, type_args) -> type_args
              | None -> []
            in
            if not (List.exists trait_dictionary_type_has_vars checked_args)
            then []
            else
              [
                {
                  dictionary_param_name =
                    shared_dictionary_param type_param constraint_name;
                  dictionary_type_param = type_param;
                  dictionary_trait_name = constraint_name;
                  dictionary_type_args = checked_args;
                  dictionary_method_name = "";
                };
              ])
        constraints)
    func.func_type_constraints

let trait_dictionary_requirements registry func =
  user_trait_dictionary_requirements registry func
  @ checked_kind_dictionary_requirements func

let user_trait_dictionary_arguments registry func type_args =
  List.map
    (fun requirement ->
      let concrete_args =
        List.map
          (fun type_ -> substitute_type type_args type_)
          requirement.dictionary_type_args
      in
      let value =
        if List.exists trait_dictionary_type_has_vars concrete_args then
          Ast.Variable requirement.dictionary_param_name
        else
          let rendered_args = rendered_type_args concrete_args in
          let receiver_type =
            match
              List.assoc_opt requirement.dictionary_type_param type_args
            with
            | Some type_ -> type_
            | None -> TError
          in
          let receiver_key = trait_type_key receiver_type in
          let concrete_dispatch_name =
            match
              Hashtbl.find_opt registry.traits requirement.dictionary_trait_name
            with
            | Some trait -> (
                match trait.trait_methods with
                | trait_method :: _ ->
                    trait_dispatch_name ~type_args:concrete_args
                      requirement.dictionary_trait_name
                      trait_method.trait_method_name
                | [] -> rendered_args ^ receiver_key)
            | None -> rendered_args ^ receiver_key
          in
          Ast.Literal (Ast.StringLiteral concrete_dispatch_name)
      in
      dictionary_argument value)
    (user_trait_dictionary_requirements registry func)

let rec trait_dictionary_type_has_scheme_vars current_function type_ =
  match prune type_ with
  | TVar var ->
      List.exists
        (fun (scheme_var : tyvar) -> scheme_var.id = var.id)
        current_function.func_scheme_vars
  | TList item | TOption item ->
      trait_dictionary_type_has_scheme_vars current_function item
  | TTuple items | TNamed (_, items) ->
      List.exists (trait_dictionary_type_has_scheme_vars current_function) items
  | TResult (ok, error) ->
      trait_dictionary_type_has_scheme_vars current_function ok
      || trait_dictionary_type_has_scheme_vars current_function error
  | TFun (params, return) ->
      List.exists
        (trait_dictionary_type_has_scheme_vars current_function)
        params
      || trait_dictionary_type_has_scheme_vars current_function return
  | TFunNamed (params, return) ->
      List.exists
        (fun (_, type_, _) ->
          trait_dictionary_type_has_scheme_vars current_function type_)
        params
      || trait_dictionary_type_has_scheme_vars current_function return
  | TUnit | TBool | TInt | TFloat | TStr | TBytes | TError -> false

let checked_kind_dictionary_arguments current_function func type_args =
  List.concat_map
    (fun (type_param, constraints) ->
      let checked_kinds =
        List.filter
          (fun kind -> List.mem kind known_type_constraints)
          constraints
      in
      List.map
        (fun kind ->
          let concrete_type =
            match List.assoc_opt type_param type_args with
            | Some type_ -> type_
            | None -> TError
          in
          let value =
            if
              trait_dictionary_type_has_scheme_vars current_function
                concrete_type
            then Ast.Variable (checked_kind_dictionary_param type_param kind)
            else Ast.Literal (Ast.StringLiteral (trait_type_key concrete_type))
          in
          dictionary_argument value)
        checked_kinds)
    func.func_type_constraints

let trait_dictionary_arguments current_function registry func type_args =
  user_trait_dictionary_arguments registry func type_args
  @ checked_kind_dictionary_arguments current_function func type_args

let scheme_var_has_type_constraint current_function (var : tyvar)
    constraint_name type_args =
  List.exists
    (fun (type_param, name, checked_args) ->
      type_param = var.name && name = constraint_name
      && rendered_type_args checked_args = rendered_type_args type_args)
    current_function.func_type_constraint_args

let rec trait_inference_vars type_ accumulated =
  match type_ with
  | TVar var ->
      if List.exists (fun existing -> existing == var) accumulated then
        accumulated
      else var :: accumulated
  | TList item | TOption item -> trait_inference_vars item accumulated
  | TTuple items | TNamed (_, items) ->
      List.fold_left
        (fun accumulated item -> trait_inference_vars item accumulated)
        accumulated items
  | TResult (ok, error) ->
      trait_inference_vars ok (trait_inference_vars error accumulated)
  | TFun (params, return) ->
      trait_inference_vars return
        (List.fold_left
           (fun accumulated item -> trait_inference_vars item accumulated)
           accumulated params)
  | TFunNamed (params, return) ->
      trait_inference_vars return
        (List.fold_left
           (fun accumulated (_, type_, _) ->
             trait_inference_vars type_ accumulated)
           accumulated params)
  | TUnit | TBool | TInt | TFloat | TStr | TBytes | TError -> accumulated

let try_match_trait_impl_args type_args impl_args =
  if List.length type_args <> List.length impl_args then false
  else
    let vars =
      List.fold_left
        (fun accumulated type_ -> trait_inference_vars type_ accumulated)
        [] type_args
    in
    let saved_links = List.map (fun var -> (var, var.link)) vars in
    let restore () =
      List.iter (fun (var, link) -> var.link <- link) saved_links
    in
    try
      List.iter2 unify type_args impl_args;
      true
    with Check_error _ ->
      restore ();
      false

let infer_trait_type_args type_args impls =
  let rec find_matching remaining =
    match remaining with
    | [] -> false
    | impl :: rest ->
        if try_match_trait_impl_args type_args impl.impl_trait_type_args then
          true
        else find_matching rest
  in
  find_matching impls

let rec scheme_var_has_or_infers_type_constraint current_function var
    constraint_name type_args =
  if
    scheme_var_has_type_constraint current_function var constraint_name
      type_args
  then true
  else
    let rec find_matching remaining =
      match remaining with
      | [] -> false
      | (type_param, name, checked_args) :: rest ->
          if
            type_param = var.name && name = constraint_name
            && try_match_trait_impl_args type_args checked_args
          then true
          else find_matching rest
    in
    find_matching current_function.func_type_constraint_args

and check_type_satisfies registry current_function type_param_name
    constraint_name type_ =
  check_type_satisfies_with_args registry current_function type_param_name
    constraint_name [] type_

and check_type_satisfies_with_args registry current_function type_param_name
    constraint_name type_args type_ =
  let type_ = prune type_ in
  let rendered_constraint = constraint_name ^ rendered_type_args type_args in
  let ok =
    match type_ with
    | TVar var ->
        scheme_var_has_or_infers_type_constraint current_function var
          constraint_name type_args
    | TError -> true
    | type_ -> (
        match constraint_name with
        | "Ordered" -> (
            match type_ with
            | TInt | TFloat | TStr | TBytes -> true
            | _ -> false)
        | "Num" -> ( match type_ with TInt | TFloat -> true | _ -> false)
        | "Show" -> (
            match type_ with
            | TFun _ | TFunNamed _ -> false
            | TNamed ("exn", _) -> false
            | _ -> true)
        | "Clone" -> (
            match type_ with
            | TFun _ | TFunNamed _ -> false
            | TNamed ("exn", _) -> false
            | _ -> true)
        | "Eq" -> (
            match type_ with
            | TFun _ | TFunNamed _ -> false
            | TNamed ("exn", _) -> false
            | _ -> true)
        | trait_name when Hashtbl.mem registry.traits trait_name ->
            let trait = Hashtbl.find registry.traits trait_name in
            let impls =
              match Hashtbl.find_opt registry.trait_impls trait_name with
              | Some impls -> impls
              | None -> []
            in
            let type_key = trait_type_key type_ in
            let rendered_args = rendered_type_args type_args in
            let matching_impls =
              List.filter (fun impl -> impl.impl_type_key = type_key) impls
            in
            let matching_rendered =
              List.filter
                (fun impl ->
                  rendered_type_args impl.impl_trait_type_args = rendered_args)
                matching_impls
            in
            let impls =
              match matching_rendered with
              | _ :: _ as matching -> matching
              | [] when List.exists type_contains_vars type_args ->
                  if infer_trait_type_args type_args matching_impls then
                    let rendered_args = rendered_type_args type_args in
                    List.filter
                      (fun impl ->
                        rendered_type_args impl.impl_trait_type_args
                        = rendered_args)
                      matching_impls
                  else []
              | [] -> []
            in
            List.for_all
              (fun trait_method ->
                List.exists
                  (fun impl ->
                    impl.impl_method_name = trait_method.trait_method_name)
                  impls)
              trait.trait_methods
        | _ -> false)
  in
  if not ok then
    fail ~code:"E_TYPE_CONSTRAINT"
      ~message:
        ("type argument `" ^ type_name type_ ^ "` does not satisfy `"
       ^ rendered_constraint ^ "` for type parameter `" ^ type_param_name ^ "`"
        )
      ()

let check_type_constraints registry current_function callee type_args =
  List.iter
    (fun (type_param_name, constraints) ->
      let type_arg =
        match List.assoc_opt type_param_name type_args with
        | Some type_ -> type_
        | None -> TError
      in
      List.iter
        (fun constraint_name ->
          let checked_args =
            match
              List.find_opt
                (fun (param, name, _) ->
                  param = type_param_name && name = constraint_name)
                callee.func_type_constraint_args
            with
            | Some (_, _, args) -> args
            | None -> []
          in
          let checked_args =
            List.map (fun type_ -> substitute_type type_args type_) checked_args
          in
          check_type_satisfies_with_args registry current_function
            type_param_name constraint_name checked_args type_arg)
        constraints)
    callee.func_type_constraints

let synthetic_builtin_type name expected =
  let default =
    match name with
    | "print" | "secure_log" -> Some (TFun ([ TStr ], TUnit))
    | "len" -> Some (TFun ([ fresh_var () ], TInt))
    | "to_str" -> Some (TFun ([ fresh_var () ], TStr))
    | "to_int" -> Some (TFun ([ TStr ], TInt))
    | "to_float" -> Some (TFun ([ TStr ], TFloat))
    | "panic" -> Some (TFun ([ TStr ], fresh_var ()))
    | "assert" -> Some (TFun ([ TBool; TStr ], TUnit))
    | "clone" ->
        let value = fresh_var () in
        Some (TFun ([ value ], value))
    | "declassify" ->
        let value = fresh_var () in
        Some (TFun ([ TStr; value ], value))
    | _ -> None
  in
  match default with
  | None -> None
  | Some default -> (
      match prune expected with
      | TFun _ | TFunNamed _ -> Some expected
      | _ -> Some default)

let synthetic_constructor_type registry aliases current_module name expected =
  match find_constructor current_module aliases registry name with
  | None -> None
  | Some ctor ->
      let payload =
        match ctor.ctor_kind with
        | ExceptionConstructor -> (
            match
              find_in registry.exception_payloads ctor.ctor_qualified_name
            with
            | Some payload -> payload
            | None -> [])
        | RecordConstructor -> (
            match find_in registry.types ctor.ctor_type with
            | Some { kind = RecordType fields; _ } ->
                List.map (fun field -> field.field_type) fields
            | _ -> [])
        | EnumConstructor -> (
            match find_in registry.types ctor.ctor_type with
            | Some { kind = EnumType cases; _ } -> (
                match
                  List.find_opt
                    (fun case -> case.enum_case_name = ctor.ctor_short_name)
                    cases
                with
                | Some case -> case.enum_payload
                | None -> [])
            | _ -> [])
      in
      let type_params =
        match find_in registry.types ctor.ctor_type with
        | Some info -> info.type_params
        | None -> []
      in
      let fresh_args = fresh_type_args type_params in
      let replacements = replacements type_params fresh_args in
      let payload = List.map (substitute_type replacements) payload in
      let result =
        match prune expected with
        | TFun (_, return_type) -> return_type
        | TFunNamed (_, return_type) -> return_type
        | _ -> TNamed (ctor.ctor_type, fresh_args)
      in
      Some (TFun (payload, result))

let synthetic_variable_type registry aliases current_module name expected =
  match synthetic_builtin_type name expected with
  | Some _ as builtin -> builtin
  | None -> (
      match find_function current_module aliases registry name with
      | Some info when info.func_type_params <> [] -> None
      | Some info ->
          Some
            (TFunNamed
               ( List.map
                   (fun param ->
                     (param.param_name, param.param_type, param.param_default))
                   info.func_params,
                 info.func_return ))
      | None -> (
          match find_value current_module aliases registry name with
          | Some info -> Some info.value_type
          | None -> None))

let synthetic_node_type registry aliases current_module expected expression =
  match expression with
  | Ast.Constructor name | Ast.ConstructorValue name -> (
      match
        synthetic_constructor_type registry aliases current_module name expected
      with
      | Some _ as found -> found
      | None -> Some expected)
  | Ast.Variable name -> (
      match
        synthetic_variable_type registry aliases current_module name expected
      with
      | Some _ as found -> found
      | None -> Some expected)
  | _ -> Some expected

let rec fill_synthetic_types registry aliases current_module (expected : ty)
    (expression : Ast.expression) : unit =
  let skip_generic_callee =
    match expression with
    | Ast.Variable name -> (
        let info =
          match find_in registry.functions name with
          | Some _ as found -> found
          | None -> find_function current_module aliases registry name
        in
        match info with
        | Some info -> info.func_type_params <> []
        | None -> false)
    | _ -> false
  in
  let type_ =
    match Check_types.expression_type expression with
    | Some recorded -> recorded
    | None ->
        let filled =
          Option.value ~default:expected
            (synthetic_node_type registry aliases current_module expected
               expression)
        in
        (* Generic callees keep no synthetic function type: monomorphization
           keys are derived from the callee name and argument types. *)
        if not skip_generic_callee then
          Check_types.record_expression_type expression filled;
        filled
  in
  let fill_child child_expected child =
    fill_synthetic_types registry aliases current_module child_expected child
  in
  match expression with
  | Ast.Literal _ | Ast.Variable _ | Ast.Constructor _ | Ast.ConstructorValue _
    ->
      ()
  | Ast.List items ->
      let element_expected =
        match prune type_ with TList element -> element | _ -> fresh_var ()
      in
      List.iter (fill_child element_expected) items
  | Ast.Tuple items ->
      let expected_items =
        match prune type_ with TTuple elements -> elements | _ -> []
      in
      List.iteri
        (fun index item ->
          let item_expected =
            Option.value ~default:(fresh_var ())
              (List.nth_opt expected_items index)
          in
          fill_child item_expected item)
        items
  | Ast.Call (callee, arguments) | Ast.CallIndirect (callee, arguments) ->
      let recorded_arg_types =
        List.map
          (fun (argument : Ast.argument) ->
            Option.value ~default:(fresh_var ())
              (Check_types.expression_type argument.value))
          arguments
      in
      fill_child (TFun (recorded_arg_types, type_)) callee;
      let callee_type =
        Option.value
          ~default:(TFun (recorded_arg_types, type_))
          (Check_types.expression_type callee)
      in
      let param_types =
        match prune callee_type with
        | TFun (params, _) -> params
        | TFunNamed (params, _) ->
            List.map (fun (_, param_type, _) -> param_type) params
        | _ -> []
      in
      List.iteri
        (fun index (argument : Ast.argument) ->
          let argument_expected =
            Option.value ~default:(fresh_var ())
              (List.nth_opt param_types index)
          in
          fill_child argument_expected argument.value)
        arguments
  | Ast.Closure closure ->
      let param_types =
        match prune type_ with
        | TFun (params, _) -> params
        | TFunNamed (params, _) ->
            List.map (fun (_, param_type, _) -> param_type) params
        | _ -> []
      in
      let return_type =
        match prune type_ with
        | TFun (_, return_type) -> return_type
        | TFunNamed (_, return_type) -> return_type
        | _ -> fresh_var ()
      in
      List.iteri
        (fun index (_, _, default) ->
          match default with
          | None -> ()
          | Some default ->
              let default_expected =
                Option.value ~default:(fresh_var ())
                  (List.nth_opt param_types index)
              in
              fill_child default_expected default)
        closure.closure_params;
      fill_synthetic_statements registry aliases current_module return_type
        closure.closure_body
  | Ast.Field (record, _) -> fill_child (fresh_var ()) record
  | Ast.Binary (operator, left, right) ->
      let operand_expected =
        match operator with Ast.And | Ast.Or -> TBool | _ -> fresh_var ()
      in
      fill_child operand_expected left;
      fill_child operand_expected right
  | Ast.Unary (operator, operand) ->
      let operand_expected =
        match operator with Ast.Not -> TBool | _ -> fresh_var ()
      in
      fill_child operand_expected operand
  | Ast.Conditional (condition, then_value, else_value) ->
      fill_child TBool condition;
      fill_child type_ then_value;
      fill_child type_ else_value
  | Ast.Match (scrutinee, cases) ->
      fill_child (fresh_var ()) scrutinee;
      List.iter
        (fill_synthetic_case registry aliases current_module type_)
        cases
  | Ast.Raise value -> fill_child (fresh_var ()) value
  | Ast.Try (body, cases) ->
      fill_synthetic_statements registry aliases current_module type_ body;
      List.iter
        (fill_synthetic_case registry aliases current_module type_)
        cases
  | Ast.TryFinally (body, cases, finalizer) ->
      fill_synthetic_statements registry aliases current_module type_ body;
      List.iter
        (fill_synthetic_case registry aliases current_module type_)
        cases;
      fill_synthetic_statements registry aliases current_module (fresh_var ())
        finalizer
  | Ast.FString parts ->
      List.iter
        (function
          | Ast.FLiteral _ -> ()
          | Ast.FExpression part -> fill_child (fresh_var ()) part)
        parts
  | Ast.Index (collection, index) ->
      fill_child (fresh_var ()) collection;
      fill_child TInt index

and fill_synthetic_case registry aliases current_module return_type
    (case : Ast.case) =
  (match case.guard with
  | None -> ()
  | Some guard ->
      fill_synthetic_types registry aliases current_module TBool guard);
  fill_synthetic_statements registry aliases current_module return_type
    case.body

and fill_synthetic_statement registry aliases current_module return_type
    (statement : Ast.statement) =
  let fill_value value =
    fill_synthetic_types registry aliases current_module (fresh_var ()) value
  in
  match statement with
  | Ast.Expr expression -> fill_value expression
  | Ast.Let let_decl -> fill_value let_decl.let_value
  | Ast.Assign (_, value, _)
  | Ast.FieldAssign (_, _, value, _)
  | Ast.NestedFieldAssign (_, _, value, _) ->
      fill_value value
  | Ast.IndexAssign (_, index, value, _) ->
      fill_synthetic_types registry aliases current_module TInt index;
      fill_value value
  | Ast.Return (value, _) -> (
      match value with
      | None -> ()
      | Some value ->
          fill_synthetic_types registry aliases current_module return_type value
      )
  | Ast.If if_stmt -> (
      fill_synthetic_types registry aliases current_module TBool
        if_stmt.condition;
      fill_synthetic_statements registry aliases current_module return_type
        if_stmt.then_body;
      List.iter
        (fun (condition, body) ->
          fill_synthetic_types registry aliases current_module TBool condition;
          fill_synthetic_statements registry aliases current_module return_type
            body)
        if_stmt.elifs;
      match if_stmt.else_body with
      | None -> ()
      | Some body ->
          fill_synthetic_statements registry aliases current_module return_type
            body)
  | Ast.While (condition, body, _) ->
      fill_synthetic_types registry aliases current_module TBool condition;
      fill_synthetic_statements registry aliases current_module return_type body
  | Ast.For (_, collection, body, _) ->
      fill_value collection;
      fill_synthetic_statements registry aliases current_module return_type body
  | Ast.With (_, body, _) ->
      fill_synthetic_statements registry aliases current_module return_type body
  | Ast.Errdefer body ->
      fill_synthetic_statements registry aliases current_module return_type body

and fill_synthetic_statements registry aliases current_module return_type
    statements =
  List.iter
    (fill_synthetic_statement registry aliases current_module return_type)
    statements

let rec check_expression current_module current_function aliases registry vars
    expression =
  let type_, checked_expression =
    check_expression_raw current_module current_function aliases registry vars
      expression
  in
  Check_types.record_expression_type checked_expression type_;
  fill_synthetic_types registry aliases current_module type_ checked_expression;
  (type_, checked_expression)

and check_expression_raw current_module current_function aliases registry vars
    expression =
  match expression with
  | Ast.Literal literal -> Check_literal.check literal
  | Ast.Variable name ->
      check_no_dynamic_eval name;
      check_variable current_module current_function aliases registry vars name
  | Ast.Constructor name ->
      check_expression current_module current_function aliases registry vars
        (Ast.Variable name)
  | Ast.ConstructorValue name when name = "None" ->
      check_variable current_module current_function aliases registry vars name
  | Ast.ConstructorValue name ->
      check_constructor_value current_module aliases registry name
  | Ast.List items ->
      let element_type = fresh_var () in
      let checked_items =
        List.map
          (fun item ->
            let item_type, checked_item =
              check_expression current_module current_function aliases registry
                vars item
            in
            unify element_type item_type;
            checked_item)
          items
      in
      (TList (prune element_type), Ast.List checked_items)
  | Ast.Tuple items ->
      let checked =
        List.map
          (check_expression current_module current_function aliases registry
             vars)
          items
      in
      (TTuple (List.map fst checked), Ast.Tuple (List.map snd checked))
  | Ast.Call (callee, arguments) ->
      check_call current_module current_function aliases registry vars callee
        arguments
  | Ast.CallIndirect (callee, arguments) ->
      check_call current_module current_function aliases registry vars callee
        arguments
  | Ast.Closure closure ->
      check_closure current_module current_function aliases registry vars
        closure
  | Ast.Field (record, field_name) -> (
      match
        module_field_target current_module registry vars record field_name
      with
      | Some name ->
          check_expression current_module current_function aliases registry vars
            (Ast.Variable name)
      | None -> (
          match
            module_constructor_target current_module registry vars record
              field_name
          with
          | Some name ->
              check_call current_module current_function aliases registry vars
                (Ast.Variable name) []
          | None ->
              let record_type, checked_record =
                check_expression current_module current_function aliases
                  registry vars record
              in
              check_field registry record_type checked_record field_name))
  | Ast.Binary (operator, left, right) ->
      check_binary current_module current_function aliases registry vars
        operator left right
  | Ast.Unary (operator, operand) ->
      check_unary current_module current_function aliases registry vars operator
        operand
  | Ast.Conditional (condition, then_value, else_value) ->
      let condition_type, checked_condition =
        check_expression current_module current_function aliases registry vars
          condition
      in
      unify TBool condition_type;
      let then_type, checked_then =
        check_expression current_module current_function aliases registry vars
          then_value
      in
      let else_type, checked_else =
        check_expression current_module current_function aliases registry vars
          else_value
      in
      unify then_type else_type;
      ( prune then_type,
        Ast.Conditional (checked_condition, checked_then, checked_else) )
  | Ast.Match (scrutinee, cases) ->
      check_match current_module current_function aliases registry vars
        scrutinee cases
  | Ast.Raise raise_expression ->
      let exception_type, checked_exception =
        check_expression current_module current_function aliases registry vars
          raise_expression
      in
      (match prune exception_type with
      | TNamed ("exn", _) | TVar _ | TError -> ()
      | other ->
          fail ~code:"E_TYPE_MISMATCH"
            ~message:("`raise` requires exception value, got " ^ type_name other)
            ());
      (fresh_var (), Ast.Raise checked_exception)
  | Ast.Try (body, cases) ->
      let result_type = fresh_var () in
      let exception_type = TNamed ("exn", []) in
      let body_type, checked_body =
        check_block current_module current_function aliases registry vars body
      in
      let body_produces_value =
        match List.rev body with Ast.Expr _ :: _ -> true | _ -> false
      in
      if body_produces_value then unify result_type body_type;
      let checked_cases =
        List.map
          (fun (case : Ast.case) ->
            let pattern_vars, checked_pattern =
              Patterns.check_pattern current_module aliases registry
                exception_type case.pattern
            in
            let case_vars = pattern_vars @ vars in
            let checked_guard =
              match case.guard with
              | None -> None
              | Some guard ->
                  let guard_type, checked_guard =
                    check_expression current_module current_function aliases
                      registry case_vars guard
                  in
                  unify TBool guard_type;
                  Some checked_guard
            in
            let body_type, checked_case_body =
              check_block current_module current_function aliases registry
                case_vars case.body
            in
            unify result_type body_type;
            {
              case with
              pattern = checked_pattern;
              guard = checked_guard;
              body = checked_case_body;
            })
          cases
      in
      (prune result_type, Ast.Try (checked_body, checked_cases))
  | Ast.TryFinally (body, cases, finalizer) ->
      let result_type, checked_try =
        check_expression current_module current_function aliases registry vars
          (Ast.Try (body, cases))
      in
      let checked_body, checked_cases =
        match checked_try with
        | Ast.Try (checked_body, checked_cases) -> (checked_body, checked_cases)
        | _ -> assert false
      in
      let _, checked_finalizer =
        check_block current_module current_function aliases registry vars
          finalizer
      in
      ( prune result_type,
        Ast.TryFinally (checked_body, checked_cases, checked_finalizer) )
  | Ast.FString parts ->
      let checked_parts =
        List.map
          (fun part ->
            match part with
            | Ast.FLiteral text -> Ast.FLiteral text
            | Ast.FExpression expression ->
                let _, checked_expression =
                  check_expression current_module current_function aliases
                    registry vars expression
                in
                Ast.FExpression checked_expression)
          parts
      in
      (TStr, Ast.FString checked_parts)
  | Ast.Index (collection, index) ->
      check_index current_module current_function aliases registry vars
        collection index

and check_variable current_module _current_function aliases registry vars name =
  match List.assoc_opt name vars with
  | Some (type_, _, _) -> (type_, Ast.Variable name)
  | None -> (
      match find_constructor current_module aliases registry name with
      | Some ctor ->
          check_constructor current_module _current_function aliases registry
            vars ctor []
      | None -> (
          match find_value current_module aliases registry name with
          | Some value ->
              (value.value_type, Ast.Variable value.value_qualified_name)
          | None -> (
              match find_function current_module aliases registry name with
              | Some original_func ->
                  check_call_exposure current_module name original_func;
                  let func = instantiate_function original_func in
                  ( TFun
                      ( List.map (fun param -> param.param_type) func.func_params,
                        func.func_return ),
                    Ast.Variable original_func.func_qualified_name )
              | None ->
                  if name = "None" then
                    let element = fresh_var () in
                    (TOption element, Ast.Constructor "None")
                  else if name = "Some" || name = "Ok" || name = "Err" then
                    fail ~code:"E_TYPE_CONSTRUCTOR_ARITY"
                      ~message:("constructor `" ^ name ^ "` requires arguments")
                      ()
                  else if builtin_function name then check_builtin_value name
                  else
                    fail ~code:"E_TYPE_UNKNOWN"
                      ~message:("unknown name `" ^ name ^ "`")
                      ~hints:[ "check spelling, scope, imports, and #[expose]" ]
                      ())))

and check_builtin_value name =
  let checked_closure params return_type call =
    let count = List.length params in
    let names =
      List.init count (fun index -> "__builtin_arg_" ^ string_of_int index)
    in
    let args =
      List.map
        (fun name -> { Ast.name = None; value = Ast.Variable name })
        names
    in
    let rendered =
      Ast.Closure
        {
          closure_params = List.map (fun name -> (name, Ast.Unit, None)) names;
          closure_return = None;
          closure_body = [ Ast.Expr (call args) ];
          closure_captures = [];
        }
    in
    (TFun (params, return_type), rendered)
  in
  let call name args = Ast.Call (Ast.Variable name, args) in
  match name with
  | "print" ->
      checked_closure [ fresh_var () ] TUnit (fun args -> call name args)
  | "secure_log" -> checked_closure [ TStr ] TUnit (fun args -> call name args)
  | "len" ->
      checked_closure [ TList (fresh_var ()) ] TInt (fun args -> call name args)
  | "to_str" ->
      checked_closure [ fresh_var () ] TStr (fun args -> call name args)
  | "to_int" -> checked_closure [ TStr ] TInt (fun args -> call name args)
  | "to_float" -> checked_closure [ TStr ] TFloat (fun args -> call name args)
  | "panic" ->
      checked_closure [ TStr ] (fresh_var ()) (fun args -> call name args)
  | "assert" -> checked_closure [ TBool ] TUnit (fun args -> call name args)
  | "declassify" ->
      let value_type = fresh_var () in
      checked_closure [ value_type ] value_type (fun args -> call name args)
  | _ ->
      fail ~code:"E_TYPE_UNKNOWN" ~message:("unknown builtin `" ^ name ^ "`") ()

and builtin_function = function
  | "print" | "secure_log" | "len" | "to_str" | "to_int" | "to_float" | "panic"
  | "assert" | "declassify" ->
      true
  | _ -> false

and check_call current_module current_function aliases registry vars callee
    arguments =
  match module_call_target current_module registry vars callee arguments with
  | Some (name, remaining_arguments) ->
      check_call current_module current_function aliases registry vars
        (Ast.Variable name) remaining_arguments
  | None ->
      check_call_regular current_module current_function aliases registry vars
        callee arguments

and module_call_target current_module registry vars callee arguments =
  match (callee, arguments) with
  | Ast.Variable member, { name = None; value = receiver } :: remaining -> (
      let rec receiver_path expression accumulated =
        match expression with
        | Ast.Variable name -> Some (name :: accumulated)
        | Ast.Field (record, field) ->
            receiver_path record (field :: accumulated)
        | _ -> None
      in
      match receiver_path receiver [] with
      | None -> None
      | Some [] -> None
      | Some (root :: _ as components) -> (
          if List.mem_assoc root vars then None
          else
            let component_name = String.concat "::" components in
            if Hashtbl.mem registry.modules component_name then
              Some (component_name ^ "::" ^ member, remaining)
            else
              match find_module_key current_module registry component_name with
              | Some module_name -> Some (module_name ^ "::" ^ member, remaining)
              | None -> None))
  | _ -> None

and check_call_regular current_module current_function aliases registry vars
    callee arguments =
  match callee with
  | Ast.Constructor name -> (
      check_no_dynamic_eval name;
      if name = "Some" then
        check_some current_module current_function aliases registry vars
          arguments
      else if name = "Ok" then
        check_ok current_module current_function aliases registry vars arguments
      else if name = "Err" then
        check_err current_module current_function aliases registry vars
          arguments
      else if name = "None" then (
        check_arity name 0 arguments;
        check_expression current_module current_function aliases registry vars
          (Ast.Variable name))
      else
        match find_constructor current_module aliases registry name with
        | Some ctor ->
            check_constructor current_module current_function aliases registry
              vars ctor arguments
        | None ->
            check_function_call current_module current_function aliases registry
              vars callee name arguments)
  | Ast.Variable name -> (
      check_no_dynamic_eval name;
      match List.assoc_opt name vars with
      | Some (callee_type, _, source_function) -> (
          let original_arity =
            match source_function with
            | Some original_name -> (
                match
                  find_function current_module aliases registry original_name
                with
                | Some original_func -> List.length original_func.func_params
                | None -> -1)
            | None -> -1
          in
          let full_plain_call =
            (not
               (List.exists
                  (fun (argument : Ast.argument) ->
                    Option.is_some argument.name)
                  arguments))
            && source_function <> None && original_arity >= 0
            && List.length arguments = original_arity
          in
          match source_function with
          | Some original_name when full_plain_call -> (
              match
                find_function current_module aliases registry original_name
              with
              | Some original_func ->
                  check_indirect_call_alias current_module current_function
                    aliases registry vars callee arguments original_func
              | None ->
                  check_indirect_call current_module current_function aliases
                    registry vars callee arguments callee_type)
          | _ ->
              check_indirect_call current_module current_function aliases
                registry vars callee arguments callee_type)
      | None -> (
          if name = "Some" then
            check_some current_module current_function aliases registry vars
              arguments
          else if name = "Ok" then
            check_ok current_module current_function aliases registry vars
              arguments
          else if name = "Err" then
            check_err current_module current_function aliases registry vars
              arguments
          else if name = "None" then (
            check_arity name 0 arguments;
            check_expression current_module current_function aliases registry
              vars (Ast.Variable name))
          else if name = "print" then
            check_builtin_call current_module current_function aliases registry
              vars callee name arguments
          else if name = "secure_log" then
            check_builtin_call current_module current_function aliases registry
              vars callee name arguments
          else if name = "len" then
            check_builtin_call current_module current_function aliases registry
              vars callee name arguments
          else if name = "clone" then
            check_builtin_call current_module current_function aliases registry
              vars callee name arguments
          else if name = "to_str" then
            check_builtin_call current_module current_function aliases registry
              vars callee name arguments
          else if name = "to_int" then
            check_builtin_call current_module current_function aliases registry
              vars callee name arguments
          else if name = "to_float" then
            check_builtin_call current_module current_function aliases registry
              vars callee name arguments
          else if name = "panic" then
            check_builtin_call current_module current_function aliases registry
              vars callee name arguments
          else if name = "assert" then
            check_builtin_call current_module current_function aliases registry
              vars callee name arguments
          else if name = "declassify" then
            check_builtin_call current_module current_function aliases registry
              vars callee name arguments
          else
            match find_constructor current_module aliases registry name with
            | Some ctor ->
                check_constructor current_module current_function aliases
                  registry vars ctor arguments
            | None ->
                check_function_call current_module current_function aliases
                  registry vars callee name arguments))
  | _ ->
      let callee_type, checked_callee =
        check_expression current_module current_function aliases registry vars
          callee
      in
      check_indirect_call current_module current_function aliases registry vars
        checked_callee arguments callee_type

and check_closure_defaults current_module current_function aliases registry vars
    checked_params raw_params =
  let rec scan checked raw seen_default =
    match (checked, raw) with
    | [], [] -> ()
    | [], _ | _, [] -> ()
    | (_, (type_, _)) :: checked_rest, (_, _, default) :: raw_rest -> (
        match default with
        | None ->
            if seen_default then
              fail ~code:"E_TYPE_PARAM"
                ~message:"non-default parameter follows default parameter" ();
            scan checked_rest raw_rest false
        | Some expression ->
            let actual_type, _ =
              check_expression current_module current_function aliases registry
                vars expression
            in
            unify type_ actual_type;
            scan checked_rest raw_rest true)
  in
  scan checked_params raw_params false

and check_recursive_closure current_module current_function aliases registry
    vars name (closure : Ast.closure_decl) =
  let rec reject_duplicates seen remaining =
    match remaining with
    | [] -> ()
    | (param_name, _, _) :: rest ->
        if List.mem param_name seen then
          fail ~code:"E_TYPE_PARAM"
            ~message:("duplicate closure parameter `" ^ param_name ^ "`")
            ();
        reject_duplicates (param_name :: seen) rest
  in
  reject_duplicates [] closure.closure_params;
  let type_param_env = func_type_param_env current_function in
  let checked_params =
    List.map
      (fun (name, type_expr, _default) ->
        check_type_known_with_params current_module aliases registry
          (func_type_param_names current_function)
          type_expr;
        ( name,
          ( type_of_with_params current_module aliases registry type_param_env
              type_expr,
            false ) ))
      closure.closure_params
  in
  check_closure_defaults current_module current_function aliases registry vars
    checked_params closure.closure_params;
  let return_type =
    match closure.closure_return with
    | None -> fresh_var ()
    | Some type_expr ->
        check_type_known_with_params current_module aliases registry
          (func_type_param_names current_function)
          type_expr;
        type_of_with_params current_module aliases registry type_param_env
          type_expr
  in
  let named_param_types =
    List.map2
      (fun (name, (type_, _)) (_, _, default) -> (name, type_, default))
      checked_params closure.closure_params
  in
  let recursive_type = TFunNamed (named_param_types, return_type) in
  let checked_vars =
    List.map
      (fun (name, (type_, _)) -> (name, (type_, false, None)))
      checked_params
  in
  let recursive_vars =
    checked_vars @ [ (name, (recursive_type, false, None)) ] @ vars
  in
  let closure_function =
    {
      current_function with
      func_qualified_name = "<closure>";
      func_short_name = "<closure>";
      func_params = [];
      func_return = return_type;
    }
  in
  let body_type, checked_body =
    check_block current_module closure_function aliases registry recursive_vars
      closure.closure_body
  in
  let body_produces_value =
    match List.rev closure.closure_body with
    | Ast.Expr _ :: _ -> true
    | _ -> false
  in
  if body_produces_value then unify return_type body_type;
  let checked_captures = name :: List.map fst vars in
  let checked_closure =
    {
      closure with
      closure_body = checked_body;
      closure_captures = checked_captures;
      closure_return = closure.closure_return;
    }
  in
  (prune recursive_type, Ast.Closure checked_closure)

and check_closure current_module current_function aliases registry vars closure
    =
  let rec reject_duplicates seen params =
    match params with
    | [] -> ()
    | (name, _, _) :: rest ->
        if List.mem name seen then
          fail ~code:"E_TYPE_PARAM"
            ~message:("duplicate closure parameter `" ^ name ^ "`")
            ();
        reject_duplicates (name :: seen) rest
  in
  reject_duplicates [] closure.closure_params;
  let type_param_env = func_type_param_env current_function in
  let checked_params =
    List.map
      (fun (name, type_expr, _default) ->
        check_type_known_with_params current_module aliases registry
          (func_type_param_names current_function)
          type_expr;
        ( name,
          ( type_of_with_params current_module aliases registry type_param_env
              type_expr,
            false ) ))
      closure.closure_params
  in
  check_closure_defaults current_module current_function aliases registry vars
    checked_params closure.closure_params;
  let return_type =
    match closure.closure_return with
    | None -> fresh_var ()
    | Some type_expr ->
        check_type_known_with_params current_module aliases registry
          (func_type_param_names current_function)
          type_expr;
        type_of_with_params current_module aliases registry type_param_env
          type_expr
  in
  let closure_function =
    {
      current_function with
      func_qualified_name = "<closure>";
      func_short_name = "<closure>";
      func_params = [];
      func_return = return_type;
    }
  in
  let checked_vars =
    List.map
      (fun (name, (type_, _)) -> (name, (type_, false, None)))
      checked_params
  in
  let inner_vars = checked_vars @ vars in
  let body_type, checked_body =
    check_block current_module closure_function aliases registry inner_vars
      closure.closure_body
  in
  let body_produces_value =
    match List.rev closure.closure_body with
    | Ast.Expr _ :: _ -> true
    | _ -> false
  in
  if body_produces_value then unify return_type body_type;
  let checked_return = prune return_type in
  let named_param_types =
    List.map2
      (fun (name, (type_, _)) (_, _, default) -> (name, type_, default))
      checked_params closure.closure_params
  in
  let checked_captures = List.map fst vars in
  let checked_closure =
    {
      closure with
      closure_body = checked_body;
      closure_captures = checked_captures;
      closure_return = closure.closure_return;
    }
  in
  (TFunNamed (named_param_types, checked_return), Ast.Closure checked_closure)

and check_indirect_call_alias current_module current_function aliases registry
    vars callee_expression arguments original_func =
  check_call_exposure current_module original_func.func_short_name original_func;
  let func, replacements =
    instantiate_function_with_replacements original_func
  in
  let type_args =
    match
      List.map2
        (fun _ _ -> ())
        original_func.func_type_params
        (func_type_scheme_vars original_func)
    with
    | exception Invalid_argument _ -> []
    | _ ->
        List.map2
          (fun name var ->
            let replacement =
              match List.assoc_opt var.id replacements with
              | Some type_ -> type_
              | None -> TVar var
            in
            (name, replacement))
          original_func.func_type_params
          (func_type_scheme_vars original_func)
  in
  let checked_arguments =
    check_arguments current_module current_function aliases registry vars func
      arguments
  in
  check_type_constraints registry current_function original_func type_args;
  let dictionary_arguments =
    trait_dictionary_arguments current_function registry original_func type_args
  in
  ( func.func_return,
    Ast.CallIndirect
      (callee_expression, checked_arguments @ dictionary_arguments) )

and check_indirect_call current_module current_function aliases registry vars
    callee_expression arguments callee_type =
  let named =
    List.exists
      (fun (argument : Ast.argument) -> Option.is_some argument.name)
      arguments
  in
  match prune callee_type with
  | TFunNamed (params, return) ->
      let supplied_count = List.length arguments in
      let param_count = List.length params in
      let no_defaults =
        List.for_all (fun (_, _, default) -> default = None) params
      in
      if (not named) && no_defaults && supplied_count < param_count then
        let param_types = List.map (fun (_, type_, _) -> type_) params in
        check_indirect_call_plain current_module current_function aliases
          registry vars callee_expression arguments
          (TFun (param_types, return))
      else
        check_named_indirect_call current_module current_function aliases
          registry vars callee_expression arguments params return
  | _ ->
      check_indirect_call_plain current_module current_function aliases registry
        vars callee_expression arguments callee_type

and check_named_indirect_call current_module current_function aliases registry
    vars callee_expression arguments params return_type =
  let rec reject_duplicates seen remaining =
    match remaining with
    | [] -> ()
    | (argument : Ast.argument) :: rest -> (
        match argument.name with
        | None -> reject_duplicates seen rest
        | Some name ->
            if List.mem name seen then
              fail ~code:"E_TYPE_ARITY"
                ~message:("duplicate argument `" ^ name ^ "`")
                ();
            reject_duplicates (name :: seen) rest)
  in
  let known_fields = List.map (fun (name, _, _) -> name) params in
  reject_duplicates [] arguments;
  List.iter
    (fun (argument : Ast.argument) ->
      match argument.name with
      | None -> ()
      | Some name ->
          if not (List.mem name known_fields) then
            fail ~code:"E_TYPE_ARITY"
              ~message:("unknown argument `" ^ name ^ "`")
              ())
    arguments;
  let named_names =
    List.filter_map (fun (argument : Ast.argument) -> argument.name) arguments
  in
  let rec match_source remaining matched =
    match remaining with
    | [] -> matched
    | (index, (argument : Ast.argument)) :: rest -> (
        let matched_names = List.map (fun (name, _, _) -> name) matched in
        match argument.name with
        | Some name -> match_source rest ((name, index, argument) :: matched)
        | None -> (
            match
              List.find_opt
                (fun (field_name, _, _) ->
                  (not (List.mem field_name matched_names))
                  && not (List.mem field_name named_names))
                params
            with
            | Some (field_name, _, _) ->
                match_source rest ((field_name, index, argument) :: matched)
            | None -> fail ~code:"E_TYPE_ARITY" ~message:"too many arguments" ()
            ))
  in
  let tagged_arguments =
    List.mapi (fun index argument -> (index, argument)) arguments
  in
  let matched = match_source tagged_arguments [] in
  let matched_names = List.map (fun (name, _, _) -> name) matched in
  let rest_fields =
    List.filter (fun (name, _, _) -> not (List.mem name matched_names)) params
  in
  let field_type field_name =
    match List.find_opt (fun (name, _, _) -> name = field_name) params with
    | Some (_, type_, _) -> type_
    | None -> TError
  in
  let checked_supplied =
    List.sort (fun (_, left, _) (_, right, _) -> compare left right) matched
    |> List.map (fun (field_name, _, (argument : Ast.argument)) ->
           let actual_type, checked_value =
             check_expression current_module current_function aliases registry
               vars argument.value
           in
           unify (field_type field_name) actual_type;
           (field_name, checked_value))
  in
  let all_rest_have_defaults =
    List.for_all (fun (_, _, default) -> default <> None) rest_fields
  in
  let output_mode =
    if rest_fields = [] then `Full
    else if all_rest_have_defaults then `FullWithDefaults
    else `Partial
  in
  let saved_names =
    List.mapi
      (fun index _ -> "__partial_saved_" ^ string_of_int index)
      checked_supplied
  in
  let saved_supplied =
    List.map2
      (fun saved_name (field_name, checked_value) ->
        (saved_name, field_name, checked_value))
      saved_names checked_supplied
  in
  let saved_by_field =
    List.map
      (fun (saved_name, field_name, _) -> (field_name, saved_name))
      saved_supplied
  in
  let checked_omitted =
    if output_mode = `FullWithDefaults then
      rest_fields
      |> List.filter_map (fun (field_name, type_, default) ->
             match default with
             | None -> None
             | Some expression ->
                 let actual_type, checked_value =
                   check_expression current_module current_function aliases
                     registry [] expression
                 in
                 unify type_ actual_type;
                 Some (field_name, checked_value))
    else []
  in
  let saved_omitted =
    List.mapi
      (fun index (field_name, checked_value) ->
        let saved_name = "__partial_default_" ^ string_of_int index in
        (saved_name, field_name, checked_value))
      checked_omitted
  in
  let saved = saved_supplied @ saved_omitted in
  let saved_by_field =
    saved_by_field
    @ List.map
        (fun (saved_name, field_name, _) -> (field_name, saved_name))
        saved_omitted
  in
  let saved_lets =
    List.map
      (fun (saved_name, _, checked_value) ->
        Ast.Let
          {
            let_name = saved_name;
            let_type = None;
            let_value = checked_value;
            let_mutable = false;
            let_recursive = false;
            let_span = None;
          })
      saved
  in
  let emit_with_saved output_expression =
    let captures = List.map fst vars in
    let no_arg_closure =
      {
        Ast.closure_params = [];
        closure_return = None;
        closure_body = saved_lets @ [ Ast.Expr output_expression ];
        closure_captures = captures;
      }
    in
    Ast.CallIndirect (Ast.Closure no_arg_closure, [])
  in
  match output_mode with
  | `Full | `FullWithDefaults ->
      let call_args =
        List.map
          (fun (field_name, _, _) ->
            let value_name =
              match List.assoc_opt field_name saved_by_field with
              | Some name -> name
              | None -> field_name
            in
            { Ast.name = None; value = Ast.Variable value_name })
          params
      in
      let call = Ast.CallIndirect (callee_expression, call_args) in
      (return_type, emit_with_saved call)
  | `Partial ->
      let rest_names =
        List.mapi
          (fun index _ -> "__partial_rest_" ^ string_of_int index)
          rest_fields
      in
      let rest_alist =
        List.map
          (fun ((field_name, _, _), name) -> (field_name, name))
          (List.combine rest_fields rest_names)
      in
      let call_args =
        List.map
          (fun (field_name, _, _) ->
            let value_name =
              match List.assoc_opt field_name saved_by_field with
              | Some name -> name
              | None -> (
                  match List.assoc_opt field_name rest_alist with
                  | Some name -> name
                  | None -> field_name)
            in
            { Ast.name = None; value = Ast.Variable value_name })
          params
      in
      let call = Ast.CallIndirect (callee_expression, call_args) in
      let returned_closure =
        {
          Ast.closure_params =
            List.map (fun name -> (name, Ast.Unit, None)) rest_names;
          closure_return = None;
          closure_body = [ Ast.Expr call ];
          closure_captures =
            List.map (fun (saved_name, _, _) -> saved_name) saved
            @ List.map fst vars;
        }
      in
      let output_expression = Ast.Closure returned_closure in
      let rendered = emit_with_saved output_expression in
      (TFunNamed (rest_fields, return_type), rendered)

and check_indirect_call_plain current_module current_function aliases registry
    vars callee_expression arguments callee_type =
  let checked_arguments =
    check_plain_args current_module current_function aliases registry vars
      arguments
  in
  let normalized_callee_type =
    match prune callee_type with
    | TFunNamed (params, return) ->
        TFun (List.map (fun (_, type_, _) -> type_) params, return)
    | other -> other
  in
  match normalized_callee_type with
  | TFun (params, return) ->
      let supplied_count = List.length checked_arguments in
      let param_count = List.length params in
      if supplied_count > param_count then
        check_arity_count "function" param_count supplied_count;
      let rec take count items =
        if count = 0 then []
        else
          match items with
          | [] -> []
          | item :: rest -> item :: take (count - 1) rest
      in
      let rec drop count items =
        if count = 0 then items
        else match items with [] -> [] | _ :: rest -> drop (count - 1) rest
      in
      let checked_values = List.map snd checked_arguments in
      let checked_argument_types = List.map fst checked_arguments in
      let supplied_param_types = take supplied_count params in
      List.iter2 unify supplied_param_types checked_argument_types;
      if supplied_count = param_count then
        (return, Ast.CallIndirect (callee_expression, checked_values))
      else
        let saved_names =
          List.mapi
            (fun index _ -> "__partial_saved_" ^ string_of_int index)
            checked_values
        in
        let rest_names =
          List.mapi
            (fun index _ -> "__partial_rest_" ^ string_of_int index)
            (drop supplied_count params)
        in
        let rest_types = drop supplied_count params in
        let saved_lets =
          List.map2
            (fun name (argument : Ast.argument) ->
              Ast.Let
                {
                  let_name = name;
                  let_type = None;
                  let_value = argument.value;
                  let_mutable = false;
                  let_recursive = false;
                  let_span = None;
                })
            saved_names checked_values
        in
        let supplied_call_args =
          List.map
            (fun name -> { Ast.name = None; value = Ast.Variable name })
            saved_names
        in
        let rest_call_args =
          List.map
            (fun name -> { Ast.name = None; value = Ast.Variable name })
            rest_names
        in
        let call =
          Ast.CallIndirect
            (callee_expression, supplied_call_args @ rest_call_args)
        in
        let returned_closure =
          {
            Ast.closure_params =
              List.map (fun name -> (name, Ast.Unit, None)) rest_names;
            closure_return = None;
            closure_body = [ Ast.Expr call ];
            closure_captures = saved_names @ List.map fst vars;
          }
        in
        let outer_closure =
          {
            Ast.closure_params = [];
            closure_return = None;
            closure_body =
              saved_lets @ [ Ast.Expr (Ast.Closure returned_closure) ];
            closure_captures = List.map fst vars;
          }
        in
        ( TFun (rest_types, return),
          Ast.CallIndirect (Ast.Closure outer_closure, []) )
  | TError ->
      ( TError,
        Ast.CallIndirect (callee_expression, List.map snd checked_arguments) )
  | _ ->
      fail ~code:"E_TYPE_MISMATCH" ~message:"cannot call non-function value" ()

and check_arity name expected arguments =
  check_arity_count name expected (List.length arguments)

and check_arity_count name expected actual =
  if expected <> actual then
    fail ~code:"E_TYPE_ARITY"
      ~message:
        ("`" ^ name ^ "` expects " ^ string_of_int expected ^ " arguments, got "
       ^ string_of_int actual)
      ()

and check_some current_module current_function aliases registry vars arguments =
  check_arity "Some" 1 arguments;
  let item_type, checked_value =
    check_expression current_module current_function aliases registry vars
      (List.hd arguments).value
  in
  ( TOption item_type,
    Ast.Call (Ast.Constructor "Some", [ { name = None; value = checked_value } ])
  )

and check_ok current_module current_function aliases registry vars arguments =
  check_arity "Ok" 1 arguments;
  let ok_type, checked_value =
    check_expression current_module current_function aliases registry vars
      (List.hd arguments).value
  in
  ( TResult (ok_type, fresh_var ()),
    Ast.Call (Ast.Constructor "Ok", [ { name = None; value = checked_value } ])
  )

and check_err current_module current_function aliases registry vars arguments =
  check_arity "Err" 1 arguments;
  let error_type, checked_value =
    check_expression current_module current_function aliases registry vars
      (List.hd arguments).value
  in
  ( TResult (fresh_var (), error_type),
    Ast.Call (Ast.Constructor "Err", [ { name = None; value = checked_value } ])
  )

and check_plain_args current_module current_function aliases registry vars
    (arguments : Ast.argument list) =
  List.map
    (fun (argument : Ast.argument) ->
      if Option.is_some argument.name then
        fail ~code:"E_TYPE_CONSTRUCTOR_FIELD_UNKNOWN"
          ~message:"named arguments require a known record constructor" ();
      let type_, checked_value =
        check_expression current_module current_function aliases registry vars
          argument.value
      in
      (type_, { argument with value = checked_value }))
    arguments

and scheme_var_type_constraint_args current_function (var : tyvar)
    constraint_name =
  match
    List.find_opt
      (fun (type_param, name, _) ->
        type_param = var.name && name = constraint_name)
      current_function.func_type_constraint_args
  with
  | Some (_, _, type_args) -> type_args
  | None -> []

and fresh_trait_type_args (trait : trait_info) =
  List.map (fun _ -> fresh_var ()) trait.trait_type_params

and trait_type_args_for_type registry current_function (trait : trait_info)
    trait_method_name type_ =
  match prune type_ with
  | TVar var -> (
      match
        scheme_var_type_constraint_args current_function var
          trait.trait_qualified_name
      with
      | [] -> fresh_trait_type_args trait
      | type_args -> type_args)
  | type_ -> (
      let type_key = trait_type_key type_ in
      let impls =
        match
          Hashtbl.find_opt registry.trait_impls trait.trait_qualified_name
        with
        | Some impls -> impls
        | None -> []
      in
      let matching =
        List.find_opt
          (fun impl ->
            impl.impl_type_key = type_key
            && impl.impl_method_name = trait_method_name)
          impls
      in
      match matching with
      | Some impl -> impl.impl_trait_type_args
      | None -> fresh_trait_type_args trait)

and associated_type_replacements current_function registry (trait : trait_info)
    trait_method_name first_type type_args =
  let receiver_type = prune first_type in
  List.map
    (fun associated_type ->
      let source = "Self::" ^ associated_type in
      let replacement =
        match receiver_type with
        | TVar var -> (
            let projection = var.name ^ "::" ^ associated_type in
            match
              List.find_opt
                (fun (scheme_var : tyvar) -> scheme_var.name = projection)
                current_function.func_scheme_vars
            with
            | Some scheme_var -> TVar scheme_var
            | None -> fresh_named_var projection)
        | concrete_type -> (
            let type_key = trait_type_key concrete_type in
            let rendered_args = rendered_type_args type_args in
            let impls =
              match
                Hashtbl.find_opt registry.trait_impls trait.trait_qualified_name
              with
              | Some impls -> impls
              | None -> []
            in
            let matching =
              List.find_opt
                (fun impl ->
                  impl.impl_type_key = type_key
                  && rendered_type_args impl.impl_trait_type_args
                     = rendered_args
                  && impl.impl_method_name = trait_method_name)
                impls
            in
            match matching with
            | Some impl -> (
                match
                  List.assoc_opt associated_type impl.impl_associated_types
                with
                | Some type_ -> type_
                | None -> fresh_var ())
            | None -> fresh_var ())
      in
      (source, replacement))
    trait.trait_associated_types

and check_trait_method_call current_module current_function aliases registry
    vars name (arguments : Ast.argument list) =
  let candidates =
    Hashtbl.fold
      (fun _ trait accumulated ->
        match
          List.find_opt
            (fun trait_method -> trait_method.trait_method_name = name)
            trait.trait_methods
        with
        | Some trait_method -> (trait, trait_method) :: accumulated
        | None -> accumulated)
      registry.traits []
  in
  match candidates with
  | [] -> None
  | [ (trait, trait_method) ] -> (
      check_arity name (List.length trait_method.trait_method_params) arguments;
      if
        List.exists
          (fun (argument : Ast.argument) -> Option.is_some argument.name)
          arguments
      then
        fail ~code:"E_TYPE_ARITY"
          ~message:
            ("trait method `" ^ name ^ "` accepts positional arguments only")
          ();
      match trait_method.trait_method_params with
      | [] ->
          fail ~code:"E_TRAIT_METHOD"
            ~message:("trait method `" ^ name ^ "` requires a `Self` receiver")
            ()
      | (_, first_param_type) :: remaining_params ->
          let checked_expressions =
            List.map
              (fun (argument : Ast.argument) ->
                let actual_type, checked_value =
                  check_expression current_module current_function aliases
                    registry vars argument.value
                in
                (actual_type, checked_value))
              arguments
          in
          let first_type, checked_first = List.hd checked_expressions in
          let checked_rest = List.tl checked_expressions in
          let trait_type_args =
            trait_type_args_for_type registry current_function trait
              trait_method.trait_method_name first_type
          in
          let replacements =
            [ ("Self", first_type) ]
            @ List.combine trait.trait_type_params trait_type_args
            @ associated_type_replacements current_function registry trait
                trait_method.trait_method_name first_type trait_type_args
          in
          let first_required_type =
            substitute_type replacements first_param_type
          in
          unify first_required_type first_type;
          let remaining_param_types =
            List.map
              (fun (_, type_) -> substitute_type replacements type_)
              remaining_params
          in
          let rec check_rest remaining_params remaining_values checked_values =
            match remaining_values with
            | [] -> List.rev checked_values
            | (actual_type, checked_value) :: rest_values -> (
                match remaining_params with
                | [] ->
                    fail ~code:"E_TYPE_ARITY"
                      ~message:("too many arguments for `" ^ name ^ "`")
                      ()
                | param_type :: rest_params ->
                    unify param_type actual_type;
                    check_rest rest_params rest_values
                      ({ Ast.name = None; value = checked_value }
                      :: checked_values))
          in
          let checked_rest = check_rest remaining_param_types checked_rest [] in
          let checked_first = { Ast.name = None; value = checked_first } in
          let checked_arguments = checked_first :: checked_rest in
          let type_param_name =
            match first_type with TVar var -> var.name | _ -> name
          in
          check_type_satisfies_with_args registry current_function
            type_param_name trait.trait_qualified_name trait_type_args
            first_type;
          let result_type =
            substitute_type replacements trait_method.trait_method_return
          in
          let dispatch_name =
            trait_dispatch_name ~type_args:trait_type_args
              trait.trait_qualified_name trait_method.trait_method_name
          in
          let dictionary_arguments =
            if List.exists trait_dictionary_type_has_vars trait_type_args then
              let receiver_type_param =
                match prune first_type with
                | TVar var -> var.name
                | _ -> type_param_name
              in
              let shared_name =
                shared_dictionary_param receiver_type_param
                  trait.trait_qualified_name
              in
              [ dictionary_argument (Ast.Variable shared_name) ]
            else []
          in
          Some
            ( result_type,
              Ast.Call
                ( Ast.Variable dispatch_name,
                  checked_arguments @ dictionary_arguments ) ))
  | _ ->
      fail ~code:"E_TRAIT_METHOD_AMBIGUOUS"
        ~message:("trait method `" ^ name ^ "` is provided by multiple traits")
        ()

and check_function_call current_module current_function aliases registry vars
    callee name (arguments : Ast.argument list) =
  match find_function current_module aliases registry name with
  | None -> (
      match
        check_trait_method_call current_module current_function aliases registry
          vars name arguments
      with
      | Some result -> result
      | None ->
          check_builtin_call current_module current_function aliases registry
            vars callee name arguments)
  | Some original_func ->
      check_call_exposure current_module name original_func;
      let recursive =
        original_func.func_qualified_name = current_function.func_qualified_name
      in
      let func, replacements =
        if recursive then (original_func, [])
        else instantiate_function_with_replacements original_func
      in
      let type_args =
        match
          List.map2
            (fun _ _ -> ())
            original_func.func_type_params
            (func_type_scheme_vars original_func)
        with
        | exception Invalid_argument _ -> []
        | _ ->
            List.map2
              (fun name var ->
                let replacement =
                  match List.assoc_opt var.id replacements with
                  | Some type_ -> type_
                  | None -> TVar var
                in
                (name, replacement))
              original_func.func_type_params
              (func_type_scheme_vars original_func)
      in
      let supplied_count = List.length arguments in
      let param_count = List.length func.func_params in
      let named =
        List.exists
          (fun (argument : Ast.argument) -> Option.is_some argument.name)
          arguments
      in
      let no_defaults =
        List.for_all
          (fun param -> Option.is_none param.param_default)
          func.func_params
      in
      if supplied_count < param_count && (not named) && no_defaults then (
        let param_types =
          List.map (fun param -> param.param_type) func.func_params
        in
        let func_type = TFun (param_types, func.func_return) in
        let forward_names =
          List.mapi
            (fun index _ -> "__forward_" ^ string_of_int index)
            param_types
        in
        let forward_args =
          List.map
            (fun name -> { Ast.name = None; value = Ast.Variable name })
            forward_names
        in
        let forwarding_closure =
          {
            Ast.closure_params =
              List.map (fun name -> (name, Ast.Unit, None)) forward_names;
            closure_return = None;
            closure_body =
              [
                Ast.Expr
                  (Ast.Call
                     ( Ast.Variable original_func.func_qualified_name,
                       forward_args ));
              ];
            closure_captures = [];
          }
        in
        let rendered =
          check_indirect_call current_module current_function aliases registry
            vars (Ast.Closure forwarding_closure) arguments func_type
        in
        check_type_constraints registry current_function original_func type_args;
        rendered)
      else
        let checked_arguments =
          check_arguments current_module current_function aliases registry vars
            func arguments
        in
        check_type_constraints registry current_function original_func type_args;
        let dictionary_arguments =
          trait_dictionary_arguments current_function registry original_func
            type_args
        in
        ( func.func_return,
          Ast.Call
            ( Ast.Variable original_func.func_qualified_name,
              checked_arguments @ dictionary_arguments ) )

and instantiate_function_with_replacements func =
  let replacements =
    List.map (fun (var : tyvar) -> (var.id, fresh_var ())) func.func_scheme_vars
  in
  let rec clone type_ =
    match type_ with
    | TUnit | TBool | TInt | TFloat | TStr | TBytes | TError -> type_
    | TVar var -> (
        match List.assoc_opt var.id replacements with
        | Some replacement -> replacement
        | None -> type_)
    | TList item -> TList (clone item)
    | TTuple items -> TTuple (List.map clone items)
    | TOption item -> TOption (clone item)
    | TResult (ok, error) -> TResult (clone ok, clone error)
    | TNamed (name, args) -> TNamed (name, List.map clone args)
    | TFun (params, return) -> TFun (List.map clone params, clone return)
    | TFunNamed (params, return) ->
        TFunNamed
          ( List.map
              (fun (name, type_, default) -> (name, clone type_, default))
              params,
            clone return )
  in
  let params =
    List.map
      (fun (param : param_info) ->
        { param with param_type = clone param.param_type })
      func.func_params
  in
  let instantiated =
    { func with func_params = params; func_return = clone func.func_return }
  in
  (instantiated, replacements)

and instantiate_function func =
  let instantiated, _ = instantiate_function_with_replacements func in
  instantiated

and check_arguments current_module current_function aliases registry vars func
    (arguments : Ast.argument list) =
  let named =
    List.exists
      (fun (argument : Ast.argument) -> Option.is_some argument.name)
      arguments
  in
  let rec order params remaining named_mode (accumulated : Ast.argument list) =
    match params with
    | [] ->
        if remaining = [] then List.rev accumulated
        else
          fail ~code:"E_TYPE_ARITY"
            ~message:("too many arguments for `" ^ func.func_short_name ^ "`")
            ()
    | param :: rest_params -> (
        let rec take name scanned (remaining_arguments : Ast.argument list) =
          match remaining_arguments with
          | [] -> None
          | (argument : Ast.argument) :: rest ->
              if argument.name = Some name then Some (argument, scanned @ rest)
              else take name (scanned @ [ argument ]) rest
        in
        let find_positional (remaining_arguments : Ast.argument list) =
          match remaining_arguments with
          | argument :: rest when Option.is_none argument.name ->
              Some (argument, rest)
          | _ -> None
        in
        if named_mode then
          match take param.param_name [] remaining with
          | Some (argument, rest) ->
              let actual_type, checked_value =
                check_expression current_module current_function aliases
                  registry vars argument.value
              in
              unify param.param_type actual_type;
              order rest_params rest named_mode
                ({ name = None; value = checked_value } :: accumulated)
          | None -> (
              match find_positional remaining with
              | Some (argument, rest) ->
                  let actual_type, checked_value =
                    check_expression current_module current_function aliases
                      registry vars argument.value
                  in
                  unify param.param_type actual_type;
                  order rest_params rest named_mode
                    ({ name = None; value = checked_value } :: accumulated)
              | None ->
                  supply_default_or_fail param rest_params remaining named_mode
                    accumulated)
        else
          match find_positional remaining with
          | Some (argument, rest) ->
              let actual_type, checked_value =
                check_expression current_module current_function aliases
                  registry vars argument.value
              in
              unify param.param_type actual_type;
              order rest_params rest named_mode
                ({ name = None; value = checked_value } :: accumulated)
          | None -> (
              match remaining with
              | argument :: _ when Option.is_some argument.name ->
                  order params remaining true accumulated
              | _ ->
                  supply_default_or_fail param rest_params remaining named_mode
                    accumulated))
  and supply_default_or_fail param rest_params remaining named_mode accumulated
      =
    match param.param_default with
    | Some default ->
        let actual_type, checked_value =
          check_expression current_module current_function aliases registry []
            default
        in
        unify param.param_type actual_type;
        order rest_params remaining named_mode
          ({ name = None; value = checked_value } :: accumulated)
    | None ->
        fail ~code:"E_TYPE_ARITY"
          ~message:("missing argument `" ^ param.param_name ^ "`")
          ()
  in
  order func.func_params arguments named []

and check_constructor_value current_module aliases registry name =
  let checked_closure param_count call =
    let names =
      List.init param_count (fun index -> "__ctor_arg_" ^ string_of_int index)
    in
    let args =
      List.map
        (fun name -> { Ast.name = None; value = Ast.Variable name })
        names
    in
    let params = List.map (fun name -> (name, Ast.Unit, None)) names in
    Ast.Closure
      {
        closure_params = params;
        closure_return = None;
        closure_body = [ Ast.Expr (call args) ];
        closure_captures = [];
      }
  in
  match find_constructor current_module aliases registry name with
  | Some ctor -> (
      check_ctor_exposure registry current_module ctor;
      match ctor.ctor_kind with
      | RecordConstructor ->
          let type_info = Hashtbl.find registry.types ctor.ctor_type in
          let fields =
            match type_info.kind with RecordType fields -> fields | _ -> []
          in
          let type_args = fresh_type_args type_info.type_params in
          let substitution = replacements type_info.type_params type_args in
          let param_types =
            List.map
              (fun (field : field_info) ->
                substitute_type substitution field.field_type)
              fields
          in
          let result_type = TNamed (ctor.ctor_type, type_args) in
          ( TFun (param_types, result_type),
            checked_closure (List.length fields) (fun args ->
                Ast.Call (Ast.Constructor ctor.ctor_qualified_name, args)) )
      | EnumConstructor ->
          let type_info = Hashtbl.find registry.types ctor.ctor_type in
          let case =
            match type_info.kind with
            | EnumType cases ->
                List.find
                  (fun (case : enum_case_info) ->
                    case.enum_case_name = ctor.ctor_short_name)
                  cases
            | _ ->
                {
                  enum_case_name = ctor.ctor_short_name;
                  enum_payload = [];
                  enum_payload_names = [];
                }
          in
          let type_args = fresh_type_args type_info.type_params in
          let substitution = replacements type_info.type_params type_args in
          let param_types =
            List.map (substitute_type substitution) case.enum_payload
          in
          let result_type = TNamed (ctor.ctor_type, type_args) in
          ( TFun (param_types, result_type),
            checked_closure (List.length case.enum_payload) (fun args ->
                Ast.Call (Ast.Constructor ctor.ctor_qualified_name, args)) )
      | ExceptionConstructor ->
          let original_payload =
            match
              find_in registry.exception_payloads ctor.ctor_qualified_name
            with
            | Some payload -> payload
            | None -> []
          in
          let type_params =
            match
              find_in registry.exception_type_params ctor.ctor_qualified_name
            with
            | Some params -> params
            | None -> []
          in
          let type_args = fresh_type_args type_params in
          let substitution = replacements type_params type_args in
          let param_types =
            List.map (substitute_type substitution) original_payload
          in
          ( TFun (param_types, TNamed ("exn", [])),
            checked_closure (List.length original_payload) (fun args ->
                Ast.Call (Ast.Constructor ctor.ctor_qualified_name, args)) ))
  | None -> (
      match name with
      | "Some" ->
          let element = fresh_var () in
          ( TFun ([ element ], TOption element),
            checked_closure 1 (fun args ->
                Ast.Call (Ast.Constructor "Some", args)) )
      | "None" ->
          let element = fresh_var () in
          ( TFun ([], TOption element),
            checked_closure 0 (fun args ->
                Ast.Call (Ast.Constructor "None", args)) )
      | "Ok" ->
          let ok_type = fresh_var () in
          let error_type = fresh_var () in
          ( TFun ([ ok_type ], TResult (ok_type, error_type)),
            checked_closure 1 (fun args ->
                Ast.Call (Ast.Constructor "Ok", args)) )
      | "Err" ->
          let ok_type = fresh_var () in
          let error_type = fresh_var () in
          ( TFun ([ error_type ], TResult (ok_type, error_type)),
            checked_closure 1 (fun args ->
                Ast.Call (Ast.Constructor "Err", args)) )
      | _ ->
          fail ~code:"E_TYPE_UNKNOWN"
            ~message:("unknown constructor `" ^ name ^ "`")
            ())

and check_constructor current_module current_function aliases registry vars ctor
    arguments =
  check_ctor_exposure registry current_module ctor;
  match ctor.ctor_kind with
  | RecordConstructor ->
      check_record current_module current_function aliases registry vars ctor
        arguments
  | EnumConstructor ->
      check_enum_constructor current_module current_function aliases registry
        vars ctor arguments
  | ExceptionConstructor ->
      check_exception_constructor current_module current_function aliases
        registry vars ctor arguments

and check_exception_constructor current_module current_function aliases registry
    vars ctor arguments =
  let original_payload =
    match find_in registry.exception_payloads ctor.ctor_qualified_name with
    | Some payload -> payload
    | None -> []
  in
  let type_params =
    match find_in registry.exception_type_params ctor.ctor_qualified_name with
    | Some params -> params
    | None -> []
  in
  let type_args = fresh_type_args type_params in
  let substitution = replacements type_params type_args in
  let payload = List.map (substitute_type substitution) original_payload in
  let named =
    List.exists
      (fun (argument : Ast.argument) -> Option.is_some argument.name)
      arguments
  in
  let checked_args =
    if named then
      let payload_names =
        match
          find_in registry.exception_payload_names ctor.ctor_qualified_name
        with
        | Some names -> names
        | None -> []
      in
      let (case : enum_case_info) =
        {
          enum_case_name = ctor.ctor_short_name;
          enum_payload = original_payload;
          enum_payload_names = payload_names;
        }
      in
      check_named_payload current_module current_function aliases registry vars
        case substitution arguments
    else
      check_expected_args current_module current_function aliases registry vars
        payload arguments
  in
  ( TNamed ("exn", []),
    Ast.Call (Ast.Constructor ctor.ctor_qualified_name, checked_args) )

and check_expected_args current_module current_function aliases registry vars
    expected (arguments : Ast.argument list) =
  if
    List.exists
      (fun (argument : Ast.argument) -> Option.is_some argument.name)
      arguments
  then
    fail ~code:"E_TYPE_CONSTRUCTOR_FIELD_UNKNOWN"
      ~message:"named fields are supported for record constructors" ();
  check_arity_count "constructor" (List.length expected) (List.length arguments);
  List.map2
    (fun expected_type (argument : Ast.argument) ->
      let actual_type, checked_value =
        check_expression current_module current_function aliases registry vars
          argument.value
      in
      unify expected_type actual_type;
      ({ name = None; value = checked_value } : Ast.argument))
    expected arguments

and check_enum_constructor current_module current_function aliases registry vars
    ctor (arguments : Ast.argument list) =
  let type_info = Hashtbl.find registry.types ctor.ctor_type in
  let case =
    match type_info.kind with
    | EnumType cases ->
        List.find
          (fun (case : enum_case_info) ->
            case.enum_case_name = ctor.ctor_short_name)
          cases
    | _ ->
        fail ~code:"E_TYPE_ENUM" ~message:"constructor no longer matches enum"
          ()
  in
  let type_args = fresh_type_args type_info.type_params in
  let substitution = replacements type_info.type_params type_args in
  let named =
    List.exists
      (fun (argument : Ast.argument) -> Option.is_some argument.name)
      arguments
  in
  let checked_args =
    if named then
      check_named_payload current_module current_function aliases registry vars
        case substitution arguments
    else
      check_expected_args current_module current_function aliases registry vars
        (List.map (substitute_type substitution) case.enum_payload)
        arguments
  in
  ( TNamed (ctor.ctor_type, type_args),
    Ast.Call (Ast.Constructor ctor.ctor_qualified_name, checked_args) )

and check_named_payload current_module current_function aliases registry vars
    case substitution arguments =
  if case.enum_payload_names = [] then
    fail ~code:"E_TYPE_CONSTRUCTOR_FIELD_UNKNOWN"
      ~message:"enum constructor has no named payload" ();
  check_arity_count "constructor"
    (List.length case.enum_payload)
    (List.length arguments);
  let payload = List.map (substitute_type substitution) case.enum_payload in
  let rec take name scanned (remaining : Ast.argument list) =
    match remaining with
    | [] -> None
    | (argument : Ast.argument) :: rest ->
        if argument.name = Some name then Some (argument, scanned @ rest)
        else take name (scanned @ [ argument ]) rest
  in
  let rec scan names payload (checked : Ast.argument list) remaining =
    match (names, payload) with
    | [], [] ->
        if remaining = [] then List.rev checked
        else
          fail ~code:"E_TYPE_CONSTRUCTOR_FIELD_UNKNOWN"
            ~message:"unknown enum payload field" ()
    | name :: rest_names, expected_type :: rest_payload -> (
        match take name [] remaining with
        | None ->
            fail ~code:"E_TYPE_CONSTRUCTOR_FIELD"
              ~message:("missing payload field `" ^ name ^ "`")
              ()
        | Some (argument, rest) ->
            let actual_type, checked_value =
              check_expression current_module current_function aliases registry
                vars argument.value
            in
            unify expected_type actual_type;
            scan rest_names rest_payload
              (({ name = None; value = checked_value } : Ast.argument)
              :: checked)
              rest)
    | _ ->
        fail ~code:"E_TYPE_CONSTRUCTOR_ARITY" ~message:"malformed enum payload"
          ()
  in
  scan case.enum_payload_names payload [] arguments

and check_record current_module current_function aliases registry vars ctor
    (arguments : Ast.argument list) =
  let type_info = Hashtbl.find registry.types ctor.ctor_type in
  let fields =
    match type_info.kind with
    | RecordType fields -> fields
    | _ ->
        fail ~code:"E_TYPE_RECORD"
          ~message:"record constructor no longer matches record" ()
  in
  let type_args = fresh_type_args type_info.type_params in
  let substitution = replacements type_info.type_params type_args in
  let fields =
    List.map
      (fun (field : field_info) ->
        {
          field with
          field_type = substitute_type substitution field.field_type;
        })
      fields
  in
  let checked_args =
    check_mixed_record current_module current_function aliases registry vars
      fields arguments
  in
  ( TNamed (ctor.ctor_type, type_args),
    Ast.Call (Ast.Constructor ctor.ctor_qualified_name, checked_args) )

and check_mixed_record current_module current_function aliases registry vars
    (fields : field_info list) (arguments : Ast.argument list) =
  let rec take_named name scanned (remaining : Ast.argument list) =
    match remaining with
    | [] -> None
    | (argument : Ast.argument) :: rest ->
        if argument.name = Some name then Some (argument, scanned @ rest)
        else take_named name (scanned @ [ argument ]) rest
  in
  let rec reject_duplicates seen remaining =
    match remaining with
    | [] -> ()
    | (argument : Ast.argument) :: rest -> (
        match argument.name with
        | None -> reject_duplicates seen rest
        | Some name ->
            if List.mem name seen then
              fail ~code:"E_TYPE_CONSTRUCTOR_FIELD_DUPLICATE"
                ~message:("duplicate field `" ^ name ^ "`")
                ();
            reject_duplicates (name :: seen) rest)
  in
  let known_fields =
    List.map (fun (field : field_info) -> field.field_name) fields
  in
  List.iter
    (fun (argument : Ast.argument) ->
      match argument.name with
      | None -> ()
      | Some name ->
          if not (List.mem name known_fields) then
            fail ~code:"E_TYPE_CONSTRUCTOR_FIELD_UNKNOWN"
              ~message:("unknown field `" ^ name ^ "`")
              ())
    arguments;
  reject_duplicates [] arguments;
  let check_argument (field : field_info) (argument : Ast.argument) =
    let actual_type, checked_value =
      check_expression current_module current_function aliases registry vars
        argument.value
    in
    unify field.field_type actual_type;
    ({ name = None; value = checked_value } : Ast.argument)
  in
  let check_default (field : field_info) =
    match field.field_default with
    | Some default ->
        let actual_type, checked_value =
          check_expression current_module current_function aliases registry []
            default
        in
        unify field.field_type actual_type;
        ({ name = None; value = checked_value } : Ast.argument)
    | None ->
        fail ~code:"E_TYPE_CONSTRUCTOR_FIELD"
          ~message:("missing field `" ^ field.field_name ^ "`")
          ()
  in
  let rec scan remaining_fields remaining_arguments checked named_mode =
    match remaining_fields with
    | [] ->
        if remaining_arguments = [] then List.rev checked
        else
          let rec duplicate_or_unknown = function
            | [] ->
                fail ~code:"E_TYPE_CONSTRUCTOR_FIELD_UNKNOWN"
                  ~message:"unknown record field in constructor" ()
            | (argument : Ast.argument) :: rest -> (
                match argument.name with
                | None ->
                    fail ~code:"E_TYPE_CONSTRUCTOR_FIELD_UNKNOWN"
                      ~message:
                        "positional argument follows named argument or cannot \
                         fill remaining fields"
                      ()
                | Some name ->
                    if List.mem name known_fields then
                      fail ~code:"E_TYPE_CONSTRUCTOR_FIELD_DUPLICATE"
                        ~message:("duplicate field `" ^ name ^ "`")
                        ()
                    else if rest = [] then
                      fail ~code:"E_TYPE_CONSTRUCTOR_FIELD_UNKNOWN"
                        ~message:("unknown field `" ^ name ^ "`")
                        ()
                    else duplicate_or_unknown rest)
          in
          duplicate_or_unknown remaining_arguments
    | (field : field_info) :: rest_fields -> (
        let named_argument =
          take_named field.field_name [] remaining_arguments
        in
        let positional_argument =
          match remaining_arguments with
          | (argument : Ast.argument) :: rest
            when argument.name = None && not named_mode ->
              Some (argument, rest)
          | _ -> None
        in
        let choice =
          if not named_mode then
            match positional_argument with
            | Some _ as argument -> argument
            | None -> named_argument
          else named_argument
        in
        match choice with
        | Some (argument, rest_arguments) ->
            let checked_argument = check_argument field argument in
            let named_now =
              match argument.name with None -> named_mode | Some _ -> true
            in
            scan rest_fields rest_arguments
              (checked_argument :: checked)
              named_now
        | None -> (
            match field.field_default with
            | Some _ ->
                let checked_argument = check_default field in
                scan rest_fields remaining_arguments
                  (checked_argument :: checked)
                  named_mode
            | None -> (
                match remaining_arguments with
                | (argument : Ast.argument) :: _ when argument.name <> None ->
                    fail ~code:"E_TYPE_CONSTRUCTOR_FIELD"
                      ~message:("missing field `" ^ field.field_name ^ "`")
                      ()
                | _ ->
                    fail ~code:"E_TYPE_CONSTRUCTOR_FIELD"
                      ~message:("missing field `" ^ field.field_name ^ "`")
                      ())))
  in
  scan fields arguments [] false

and module_constructor_target current_module registry vars record field_name =
  let rec receiver_path expression accumulated =
    match expression with
    | Ast.Variable name -> Some (name :: accumulated)
    | Ast.Field (inner, field) -> receiver_path inner (field :: accumulated)
    | _ -> None
  in
  match receiver_path record [] with
  | Some (root :: _ as components) when not (List.mem_assoc root vars) -> (
      let component_name = String.concat "::" components in
      match find_module_key current_module registry component_name with
      | Some module_name ->
          let constructor_name = module_name ^ "::" ^ field_name in
          if find_in registry.constructors constructor_name <> None then
            Some constructor_name
          else None
      | None -> None)
  | _ -> None

and module_field_target current_module registry vars record field_name =
  let rec receiver_path expression accumulated =
    match expression with
    | Ast.Variable name -> Some (name :: accumulated)
    | Ast.Field (inner, field) -> receiver_path inner (field :: accumulated)
    | _ -> None
  in
  match receiver_path record [] with
  | Some (root :: _ as components) when not (List.mem_assoc root vars) -> (
      let component_name = String.concat "::" components in
      match find_module_key current_module registry component_name with
      | Some module_name ->
          let value_name = module_name ^ "::" ^ field_name in
          if find_in registry.values value_name <> None then Some value_name
          else None
      | None -> None)
  | _ -> None

and check_field registry record_type checked_record field_name =
  match prune record_type with
  | TNamed (type_name, type_args) -> (
      match find_in registry.types type_name with
      | None ->
          fail ~code:"E_TYPE_FIELD_UNKNOWN"
            ~message:("unknown record type `" ^ type_name ^ "`")
            ()
      | Some type_info -> (
          match type_info.kind with
          | RecordType fields -> (
              match
                List.find_opt
                  (fun (field : field_info) -> field.field_name = field_name)
                  fields
              with
              | None ->
                  fail ~code:"E_TYPE_FIELD_UNKNOWN"
                    ~message:
                      ("unknown field `" ^ field_name ^ "` on `"
                     ^ type_info.type_short_name ^ "`")
                    ()
              | Some field ->
                  let substitution =
                    replacements type_info.type_params type_args
                  in
                  ( substitute_type substitution field.field_type,
                    Ast.Field (checked_record, field_name) ))
          | EnumType _ ->
              fail ~code:"E_TYPE_FIELD_UNKNOWN"
                ~message:
                  ("`" ^ type_info.type_short_name
                 ^ "` is an enum, not a record")
                ()))
  | TError -> (TError, Ast.Field (checked_record, field_name))
  | other ->
      fail ~code:"E_TYPE_FIELD_UNKNOWN"
        ~message:("field access on non-record type `" ^ type_name other ^ "`")
        ()

and checked_kind_scheme_var current_function type_ kind =
  match prune type_ with
  | TVar var ->
      if
        List.exists
          (fun (scheme_var : tyvar) -> scheme_var.id = var.id)
          current_function.func_scheme_vars
        && scheme_var_has_constraint current_function var kind
      then Some var
      else None
  | _ -> None

and checked_kind_dispatch current_function type_ kind method_name checked_args
    result_type =
  match checked_kind_scheme_var current_function type_ kind with
  | None -> None
  | Some var ->
      let dictionary_arg =
        dictionary_argument
          (Ast.Variable (checked_kind_dictionary_param var.name kind))
      in
      let checked_arguments =
        List.map (fun value -> { Ast.name = None; value }) checked_args
      in
      let dispatch_name = "__trait_dispatch_" ^ kind ^ "_" ^ method_name in
      Some
        ( result_type,
          Ast.Call
            (Ast.Variable dispatch_name, checked_arguments @ [ dictionary_arg ])
        )

and check_binary current_module current_function aliases registry vars operator
    left right =
  let check operand =
    check_expression current_module current_function aliases registry vars
      operand
  in
  let left_type, checked_left = check left in
  let right_type, checked_right = check right in
  let output checked_operator checked_left checked_right type_ =
    (type_, Ast.Binary (checked_operator, checked_left, checked_right))
  in
  let scheme_type_var type_ =
    match type_ with
    | TVar var ->
        List.exists
          (fun (scheme_var : tyvar) -> scheme_var.id = var.id)
          current_function.func_scheme_vars
    | _ -> false
  in
  let reject_scheme_var operation type_ =
    let type_ = prune type_ in
    if scheme_type_var type_ then
      match (type_, operation) with
      | TVar var, "ordering"
        when scheme_var_has_constraint current_function var "Ordered" ->
          ()
      | TVar var, "equality"
        when scheme_var_has_constraint current_function var "Eq" ->
          ()
      | TVar var, ("`+`" | "arithmetic")
        when scheme_var_has_constraint current_function var "Num" ->
          ()
      | _ ->
          fail ~code:"E_TYPE_MISMATCH"
            ~message:
              (operation
             ^ " requires a concrete supported operand type, not an \
                unconstrained type parameter")
            ()
  in
  match operator with
  | Ast.And | Ast.Or ->
      unify TBool left_type;
      unify TBool right_type;
      output operator checked_left checked_right TBool
  | Ast.Equal | Ast.NotEqual -> (
      reject_scheme_var "equality" left_type;
      unify left_type right_type;
      let method_name =
        match operator with Ast.Equal -> "equal" | _ -> "not_equal"
      in
      match
        checked_kind_dispatch current_function left_type "Eq" method_name
          [ checked_left; checked_right ]
          TBool
      with
      | Some result -> result
      | None -> output operator checked_left checked_right TBool)
  | Ast.Less | Ast.LessEqual | Ast.Greater | Ast.GreaterEqual -> (
      reject_scheme_var "ordering" left_type;
      unify left_type right_type;
      (match prune left_type with
      | TInt | TFloat | TStr | TBytes | TVar _ -> ()
      | _ ->
          fail ~code:"E_TYPE_MISMATCH"
            ~message:"ordering requires ordered operands" ());
      let method_name =
        match operator with
        | Ast.Less -> "less"
        | Ast.LessEqual -> "less_equal"
        | Ast.Greater -> "greater"
        | _ -> "greater_equal"
      in
      match
        checked_kind_dispatch current_function left_type "Ordered" method_name
          [ checked_left; checked_right ]
          TBool
      with
      | Some result -> result
      | None -> output operator checked_left checked_right TBool)
  | Ast.Add -> (
      reject_scheme_var "`+`" left_type;
      unify left_type right_type;
      match
        checked_kind_dispatch current_function left_type "Num" "add"
          [ checked_left; checked_right ]
          (prune left_type)
      with
      | Some result -> result
      | None -> (
          match prune left_type with
          | TInt | TFloat | TStr | TBytes | TList _ | TVar _ ->
              output operator checked_left checked_right (prune left_type)
          | _ ->
              fail ~code:"E_TYPE_MISMATCH"
                ~message:"`+` requires int, float, str, bytes, or list" ()))
  | Ast.Subtract | Ast.Multiply | Ast.Divide -> (
      reject_scheme_var "arithmetic" left_type;
      unify left_type right_type;
      (match prune left_type with
      | TInt | TFloat | TVar _ -> ()
      | _ ->
          fail ~code:"E_TYPE_MISMATCH"
            ~message:"arithmetic requires int or float" ());
      let method_name =
        match operator with
        | Ast.Subtract -> "subtract"
        | Ast.Multiply -> "multiply"
        | _ -> "divide"
      in
      match
        checked_kind_dispatch current_function left_type "Num" method_name
          [ checked_left; checked_right ]
          (prune left_type)
      with
      | Some result -> result
      | None -> output operator checked_left checked_right (prune left_type))
  | Ast.Modulo ->
      reject_scheme_var "modulo" left_type;
      unify TInt left_type;
      unify TInt right_type;
      output operator checked_left checked_right TInt
  | Ast.In -> (
      if scheme_type_var right_type then
        reject_scheme_var "membership" right_type;
      match prune right_type with
      | TList element ->
          unify left_type element;
          output operator checked_left checked_right TBool
      | TStr ->
          unify left_type TStr;
          output operator checked_left checked_right TBool
      | TVar _ ->
          unify right_type (TList left_type);
          output operator checked_left checked_right TBool
      | _ ->
          fail ~code:"E_TYPE_MISMATCH" ~message:"`in` requires list or str" ())

and check_unary current_module current_function aliases registry vars operator
    operand =
  let operand_type, checked_operand =
    check_expression current_module current_function aliases registry vars
      operand
  in
  match operator with
  | Ast.Not ->
      unify TBool operand_type;
      (TBool, Ast.Unary (operator, checked_operand))
  | Ast.Negate -> (
      let scheme_type_var =
        match operand_type with
        | TVar var ->
            List.exists
              (fun (scheme_var : tyvar) -> scheme_var.id = var.id)
              current_function.func_scheme_vars
        | _ -> false
      in
      (if scheme_type_var then
         match prune operand_type with
         | TVar var when scheme_var_has_constraint current_function var "Num" ->
             ()
         | _ ->
             fail ~code:"E_TYPE_MISMATCH"
               ~message:
                 "negation requires concrete numeric operand, not an \
                  unconstrained type parameter"
               ());
      (match prune operand_type with
      | TInt | TFloat | TVar _ -> ()
      | _ ->
          fail ~code:"E_TYPE_MISMATCH"
            ~message:"negation requires numeric operand" ());
      match
        checked_kind_dispatch current_function operand_type "Num" "negate"
          [ checked_operand ] (prune operand_type)
      with
      | Some result -> result
      | None -> (prune operand_type, Ast.Unary (operator, checked_operand)))

and check_index current_module current_function aliases registry vars collection
    index =
  let collection_type, checked_collection =
    check_expression current_module current_function aliases registry vars
      collection
  in
  let index_type, checked_index =
    check_expression current_module current_function aliases registry vars index
  in
  unify TInt index_type;
  match prune collection_type with
  | TList element -> (element, Ast.Index (checked_collection, checked_index))
  | TStr -> (TStr, Ast.Index (checked_collection, checked_index))
  | TBytes -> (TInt, Ast.Index (checked_collection, checked_index))
  | TVar _ ->
      let element = fresh_var () in
      unify collection_type (TList element);
      (element, Ast.Index (checked_collection, checked_index))
  | _ ->
      fail ~code:"E_TYPE_MISMATCH" ~message:"indexing requires list/str/bytes"
        ()

and check_match current_module current_function aliases registry vars scrutinee
    (cases : Ast.case list) =
  let scrutinee_type, checked_scrutinee =
    check_expression current_module current_function aliases registry vars
      scrutinee
  in
  let result_type = fresh_var () in
  let checked_cases =
    List.map
      (fun (case : Ast.case) ->
        let pattern_vars, checked_pattern =
          Patterns.check_pattern current_module aliases registry scrutinee_type
            case.pattern
        in
        let case_vars = pattern_vars @ vars in
        let checked_guard =
          match case.guard with
          | None -> None
          | Some guard ->
              let guard_type, checked_guard =
                check_expression current_module current_function aliases
                  registry case_vars guard
              in
              unify TBool guard_type;
              Some checked_guard
        in
        let body_type, checked_body =
          check_block current_module current_function aliases registry case_vars
            case.body
        in
        unify result_type body_type;
        {
          case with
          pattern = checked_pattern;
          guard = checked_guard;
          body = checked_body;
        })
      cases
  in
  Patterns.check_exhaustiveness registry (prune scrutinee_type) checked_cases;
  (prune result_type, Ast.Match (checked_scrutinee, checked_cases))

and check_block current_module current_function aliases registry vars statements
    =
  let rec scan vars statements checked =
    match statements with
    | [] -> (TUnit, List.rev checked)
    | Ast.Errdefer cleanup :: rest ->
        let error_name = "__errdefer_error" in
        let rethrow = Ast.Expr (Ast.Raise (Ast.Variable error_name)) in
        let error_case =
          {
            Ast.pattern = Ast.VariablePattern error_name;
            guard = None;
            body = cleanup @ [ rethrow ];
            span = None;
          }
        in
        let wrapped = Ast.Try (rest, [ error_case ]) in
        scan vars [ Ast.Expr wrapped ] checked
    | [ statement ] -> (
        let checked_statement, value_type, _ =
          check_statement current_module current_function aliases registry vars
            statement
        in
        match checked_statement with
        | Ast.Expr _ -> (value_type, List.rev (checked_statement :: checked))
        | _ -> (TUnit, List.rev (checked_statement :: checked)))
    | statement :: rest ->
        let checked_statement, _, vars_for_rest =
          check_statement current_module current_function aliases registry vars
            statement
        in
        scan vars_for_rest rest (checked_statement :: checked)
  in
  scan vars statements []

and checked_function_alias current_module aliases registry vars expression =
  match expression with
  | Ast.Variable name -> (
      match List.assoc_opt name vars with
      | Some (_, _, source_function) -> source_function
      | None -> (
          match find_function current_module aliases registry name with
          | Some original_func -> Some original_func.func_qualified_name
          | None -> None))
  | _ -> None

and check_statement current_module current_function aliases registry vars
    statement =
  match statement with
  | Ast.Expr expression ->
      let expression_type, checked_expression =
        check_expression current_module current_function aliases registry vars
          expression
      in
      (Ast.Expr checked_expression, expression_type, vars)
  | Ast.Let let_decl when let_decl.let_recursive -> (
      if let_decl.let_mutable then
        fail ~code:"E_MUTABILITY" ~message:"`let rec mut` is not supported" ();
      match let_decl.let_value with
      | Ast.Closure closure ->
          let inferred_type, checked_value =
            check_recursive_closure current_module current_function aliases
              registry vars let_decl.let_name closure
          in
          let declared_type =
            match let_decl.let_type with
            | None -> inferred_type
            | Some type_expr ->
                check_type_known_with_params current_module aliases registry
                  (func_type_param_names current_function)
                  type_expr;
                let type_param_env = func_type_param_env current_function in
                let type_ =
                  type_of_with_params current_module aliases registry
                    type_param_env type_expr
                in
                unify type_ inferred_type;
                type_
          in
          let checked_decl = { let_decl with let_value = checked_value } in
          let vars_for_rest =
            ( let_decl.let_name,
              (prune declared_type, let_decl.let_mutable, None) )
            :: vars
          in
          (Ast.Let checked_decl, TUnit, vars_for_rest)
      | _ ->
          fail ~code:"E_TYPE_MISMATCH"
            ~message:"`let rec` requires a `fn` value" ())
  | Ast.Let let_decl ->
      let source_function =
        if let_decl.let_mutable then None
        else
          checked_function_alias current_module aliases registry vars
            let_decl.let_value
      in
      let inferred_type, checked_value =
        check_expression current_module current_function aliases registry vars
          let_decl.let_value
      in
      let declared_type =
        match let_decl.let_type with
        | None -> inferred_type
        | Some type_expr -> (
            check_type_known_with_params current_module aliases registry
              (func_type_param_names current_function)
              type_expr;
            let type_param_env = func_type_param_env current_function in
            let type_ =
              type_of_with_params current_module aliases registry type_param_env
                type_expr
            in
            unify type_ inferred_type;
            match prune inferred_type with
            | TFunNamed _ -> prune inferred_type
            | _ -> type_)
      in
      let checked_decl = { let_decl with let_value = checked_value } in
      let vars_for_rest =
        ( let_decl.let_name,
          (prune declared_type, let_decl.let_mutable, source_function) )
        :: vars
      in
      (Ast.Let checked_decl, TUnit, vars_for_rest)
  | Ast.Assign (name, value, span) -> (
      let value_type, checked_value =
        check_expression current_module current_function aliases registry vars
          value
      in
      match List.assoc_opt name vars with
      | None ->
          fail ~code:"E_TYPE_UNKNOWN"
            ~message:("cannot assign unknown variable `" ^ name ^ "`")
            ?span ()
      | Some (target_type, mutable_, _) ->
          if not mutable_ then
            fail ~code:"E_MUTABILITY"
              ~message:
                ("variable `" ^ name ^ "` is immutable; declare `let mut`")
              ?span ();
          unify target_type value_type;
          (Ast.Assign (name, checked_value, span), TUnit, vars))
  | Ast.FieldAssign (name, field_name, value, span) -> (
      let value_type, checked_value =
        check_expression current_module current_function aliases registry vars
          value
      in
      match List.assoc_opt name vars with
      | None ->
          fail ~code:"E_TYPE_UNKNOWN"
            ~message:("cannot assign unknown variable `" ^ name ^ "`")
            ?span ()
      | Some (record_type, mutable_, _) -> (
          if not mutable_ then
            fail ~code:"E_MUTABILITY"
              ~message:
                ("variable `" ^ name ^ "` is immutable; declare `let mut`")
              ?span ();
          match prune record_type with
          | TNamed (type_name, type_args) -> (
              match find_in registry.types type_name with
              | None ->
                  fail ~code:"E_TYPE_FIELD_UNKNOWN"
                    ~message:("unknown record type `" ^ type_name ^ "`")
                    ?span ()
              | Some type_info -> (
                  match type_info.kind with
                  | RecordType fields -> (
                      match
                        List.find_opt
                          (fun (field : field_info) ->
                            field.field_name = field_name)
                          fields
                      with
                      | None ->
                          fail ~code:"E_TYPE_FIELD_UNKNOWN"
                            ~message:
                              ("unknown field `" ^ field_name ^ "` on `"
                             ^ type_info.type_short_name ^ "`")
                            ?span ()
                      | Some field ->
                          let substitution =
                            replacements type_info.type_params type_args
                          in
                          unify
                            (substitute_type substitution field.field_type)
                            value_type;
                          ( Ast.FieldAssign
                              (name, field_name, checked_value, span),
                            TUnit,
                            vars ))
                  | EnumType _ ->
                      fail ~code:"E_TYPE_FIELD_UNKNOWN"
                        ~message:
                          ("`" ^ type_info.type_short_name
                         ^ "` is an enum, not a record")
                        ?span ()))
          | TError ->
              ( Ast.FieldAssign (name, field_name, checked_value, span),
                TUnit,
                vars )
          | _ ->
              fail ~code:"E_TYPE_FIELD_UNKNOWN"
                ~message:"field assignment requires a mutable record" ?span ()))
  | Ast.NestedFieldAssign (name, field_path, value, span) -> (
      let value_type, checked_value =
        check_expression current_module current_function aliases registry vars
          value
      in
      match List.assoc_opt name vars with
      | None ->
          fail ~code:"E_TYPE_UNKNOWN"
            ~message:("cannot assign unknown variable `" ^ name ^ "`")
            ?span ()
      | Some (record_type, mutable_, _) -> (
          if not mutable_ then
            fail ~code:"E_MUTABILITY"
              ~message:
                ("variable `" ^ name ^ "` is immutable; declare `let mut`")
              ?span ();
          match prune record_type with
          | TError ->
              ( Ast.NestedFieldAssign (name, field_path, checked_value, span),
                TUnit,
                vars )
          | _ ->
              let rec field_type current_type remaining =
                match remaining with
                | [] -> current_type
                | field_name :: rest ->
                    let inner_type, _ =
                      check_field registry current_type (Ast.Variable name)
                        field_name
                    in
                    field_type inner_type rest
              in
              let target_type = field_type record_type field_path in
              unify target_type value_type;
              ( Ast.NestedFieldAssign (name, field_path, checked_value, span),
                TUnit,
                vars )))
  | Ast.IndexAssign (name, index, value, span) -> (
      let index_type, checked_index =
        check_expression current_module current_function aliases registry vars
          index
      in
      unify TInt index_type;
      let value_type, checked_value =
        check_expression current_module current_function aliases registry vars
          value
      in
      match List.assoc_opt name vars with
      | None ->
          fail ~code:"E_TYPE_UNKNOWN"
            ~message:("cannot assign unknown variable `" ^ name ^ "`")
            ?span ()
      | Some (collection_type, mutable_, _) -> (
          if not mutable_ then
            fail ~code:"E_MUTABILITY"
              ~message:
                ("variable `" ^ name ^ "` is immutable; declare `let mut`")
              ?span ();
          match prune collection_type with
          | TList element_type ->
              unify element_type value_type;
              ( Ast.IndexAssign (name, checked_index, checked_value, span),
                TUnit,
                vars )
          | TError ->
              ( Ast.IndexAssign (name, checked_index, checked_value, span),
                TUnit,
                vars )
          | _ ->
              fail ~code:"E_TYPE_MISMATCH"
                ~message:"element assignment requires a mutable list" ?span ()))
  | Ast.Return (value, span) ->
      let checked_value =
        match value with
        | None ->
            unify current_function.func_return TUnit;
            None
        | Some expression ->
            let actual_type, checked_expression =
              check_expression current_module current_function aliases registry
                vars expression
            in
            unify actual_type current_function.func_return;
            Some checked_expression
      in
      (Ast.Return (checked_value, span), TUnit, vars)
  | Ast.If if_stmt ->
      let check_condition condition =
        let condition_type, checked_condition =
          check_expression current_module current_function aliases registry vars
            condition
        in
        unify TBool condition_type;
        checked_condition
      in
      let checked_condition = check_condition if_stmt.condition in
      let _, checked_then =
        check_block current_module current_function aliases registry vars
          if_stmt.then_body
      in
      let checked_elifs =
        List.map
          (fun (condition, body) ->
            let checked_condition = check_condition condition in
            let _, checked_body =
              check_block current_module current_function aliases registry vars
                body
            in
            (checked_condition, checked_body))
          if_stmt.elifs
      in
      let checked_else =
        match if_stmt.else_body with
        | None -> None
        | Some body ->
            let _, checked_body =
              check_block current_module current_function aliases registry vars
                body
            in
            Some checked_body
      in
      ( Ast.If
          {
            if_stmt with
            condition = checked_condition;
            then_body = checked_then;
            elifs = checked_elifs;
            else_body = checked_else;
          },
        TUnit,
        vars )
  | Ast.While (condition, body, span) ->
      let condition_type, checked_condition =
        check_expression current_module current_function aliases registry vars
          condition
      in
      unify TBool condition_type;
      let _, checked_body =
        check_block current_module current_function aliases registry vars body
      in
      (Ast.While (checked_condition, checked_body, span), TUnit, vars)
  | Ast.For (name, iterable, body, span) ->
      let iterable_type, checked_iterable =
        check_expression current_module current_function aliases registry vars
          iterable
      in
      let element_type =
        match prune iterable_type with
        | TList element -> element
        | TVar _ -> fresh_var ()
        | _ ->
            fail ~code:"E_TYPE_MISMATCH" ~message:"`for` requires list iterable"
              ()
      in
      let inner_vars = (name, (element_type, false, None)) :: vars in
      let _, checked_body =
        check_block current_module current_function aliases registry inner_vars
          body
      in
      (Ast.For (name, checked_iterable, checked_body, span), TUnit, vars)
  | Ast.With (capabilities, body, span) ->
      List.iter
        (fun (name, type_expr) ->
          let capability_type_name =
            match name with
            | "fs" -> "Fs"
            | "net" -> "Net"
            | "rng" -> "Rng"
            | "db" -> "Db"
            | "env" -> "Env"
            | "stdio" -> "Stdio"
            | "time" -> "Time"
            | "plugin" -> "Plugin"
            | "crypto" -> "Crypto"
            | "process" -> "Process"
            | "unsafe" -> "Unsafe"
            | "root_capability" -> "RootCapability"
            | _ ->
                fail ~code:"E_CAP_WITH_TYPE"
                  ~message:("unknown capability `" ^ name ^ "`")
                  ()
          in
          let _ = name in
          match type_expr with
          | Ast.Named actual when actual = capability_type_name -> ()
          | Ast.Named actual ->
              fail ~code:"E_CAP_WITH_TYPE"
                ~message:
                  ("capability `" ^ name ^ "` requires type `"
                 ^ capability_type_name ^ "`, got `" ^ actual ^ "`")
                ()
          | _ ->
              fail ~code:"E_CAP_WITH_TYPE" ~message:"invalid capability type" ())
        capabilities;
      let _, checked_body =
        check_block current_module current_function aliases registry vars body
      in
      (Ast.With (capabilities, checked_body, span), TUnit, vars)
  | Ast.Errdefer _ ->
      fail ~code:"E_TYPE_MISMATCH"
        ~message:"`errdefer` is only valid as a block statement" ()

and check_builtin_call current_module current_function aliases registry vars
    callee name arguments =
  if name = "declassify" then
    check_declassify current_module current_function aliases registry vars
      callee arguments
  else
    check_builtin_call_regular current_module current_function aliases registry
      vars callee name arguments

and check_declassify current_module current_function aliases registry vars
    callee arguments =
  let value_type = fresh_var () in
  let optional_string name =
    {
      param_name = name;
      param_type = TStr;
      param_default = Some (Ast.Literal (Ast.StringLiteral ""));
    }
  in
  let synthetic_function =
    {
      func_qualified_name = "declassify";
      func_short_name = "declassify";
      func_module = current_module;
      func_type_params = [];
      func_type_constraints = [];
      func_type_constraint_args = [];
      func_scheme_vars = [];
      func_params =
        [
          {
            param_name = "value";
            param_type = value_type;
            param_default = None;
          };
          optional_string "reason";
          optional_string "authority";
        ];
      func_return = value_type;
      func_attributes = [];
      func_caps = None;
      func_effects = None;
      func_trust = [];
      func_secret_return = false;
      func_exposed = true;
    }
  in
  let checked_arguments =
    check_arguments current_module current_function aliases registry vars
      synthetic_function arguments
  in
  (value_type, Ast.Call (callee, checked_arguments))

and check_builtin_call_regular current_module current_function aliases registry
    vars _callee name arguments =
  let checked_with_names =
    check_plain_args current_module current_function aliases registry vars
      arguments
  in
  let checked_arguments = List.map snd checked_with_names in
  let checked_types = List.map fst checked_with_names in
  let one name =
    check_arity name 1 arguments;
    List.hd checked_types
  in
  match name with
  | "print" ->
      ignore (one "print");
      if
        secret_expression current_module aliases registry []
          (List.hd arguments).value
      then
        fail ~code:"E_SECRET_PUBLIC"
          ~message:"secret data cannot flow to public sink `print`"
          ~hints:[ "use `secure_log` if authorized; `declassify` is explicit" ]
          ();
      (TUnit, Ast.Call (Ast.Variable "print", [ List.hd checked_arguments ]))
  | "secure_log" ->
      let type_ = one "secure_log" in
      unify type_ TStr;
      ( TUnit,
        Ast.Call (Ast.Variable "secure_log", [ List.hd checked_arguments ]) )
  | "len" ->
      let type_ = one "len" in
      (match prune type_ with
      | TList _ | TStr | TBytes | TTuple _ | TVar _ -> ()
      | _ ->
          fail ~code:"E_TYPE_MISMATCH" ~message:"len requires list/str/bytes" ());
      (TInt, Ast.Call (Ast.Variable "len", [ List.hd checked_arguments ]))
  | "clone" -> (
      let type_ = one "clone" in
      let type_param_name =
        match prune type_ with TVar var -> var.name | _ -> "clone"
      in
      check_type_satisfies registry current_function type_param_name "Clone"
        type_;
      let result_type = prune type_ in
      match
        checked_kind_dispatch current_function type_ "Clone" "clone"
          [ (List.hd checked_arguments).value ]
          result_type
      with
      | Some result -> result
      | None ->
          ( result_type,
            Ast.Call (Ast.Variable "clone", [ List.hd checked_arguments ]) ))
  | "to_str" -> (
      let type_ = one "to_str" in
      (match prune type_ with
      | TVar var ->
          if
            List.exists
              (fun (scheme_var : tyvar) -> scheme_var.id = var.id)
              current_function.func_scheme_vars
          then
            check_type_satisfies registry current_function var.name "Show" type_
      | _ -> ());
      match
        checked_kind_dispatch current_function type_ "Show" "to_str"
          [ (List.hd checked_arguments).value ]
          TStr
      with
      | Some result -> result
      | None ->
          (TStr, Ast.Call (Ast.Variable "to_str", [ List.hd checked_arguments ]))
      )
  | "to_int" ->
      let type_ = one "to_int" in
      (match prune type_ with
      | TStr | TInt | TFloat | TBool | TVar _ -> ()
      | _ ->
          fail ~code:"E_TYPE_MISMATCH"
            ~message:"to_int requires str/int/float/bool" ());
      (TInt, Ast.Call (Ast.Variable "to_int", [ List.hd checked_arguments ]))
  | "to_float" ->
      let type_ = one "to_float" in
      (match prune type_ with
      | TStr | TInt | TFloat | TVar _ -> ()
      | _ ->
          fail ~code:"E_TYPE_MISMATCH"
            ~message:"to_float requires str/int/float" ());
      (TFloat, Ast.Call (Ast.Variable "to_float", [ List.hd checked_arguments ]))
  | "panic" ->
      let type_ = one "panic" in
      unify type_ TStr;
      ( fresh_var (),
        Ast.Call (Ast.Variable "panic", [ List.hd checked_arguments ]) )
  | "assert" ->
      if checked_types = [] || List.length checked_types > 2 then
        fail ~code:"E_TYPE_ARITY"
          ~message:"assert expects condition and optional message" ();
      unify (List.hd checked_types) TBool;
      if List.length checked_types = 2 then
        unify (List.nth checked_types 1) TStr;
      (TUnit, Ast.Call (Ast.Variable "assert", checked_arguments))
  | _ ->
      fail ~code:"E_TYPE_UNKNOWN"
        ~message:("unknown name `" ^ name ^ "`")
        ~hints:[ "check spelling, scope, imports, and #[expose]" ]
        ()

let check_module_attribute module_attributes =
  check_unknown_attributes ~item_attributes:false module_attributes

let check_pattern = Patterns.check_pattern
let check_pattern_one = Patterns.check_pattern_one
let check_named_patterns = Patterns.check_named_patterns
let check_constructor_named_pattern = Patterns.check_constructor_named_pattern
let check_constructor_pattern = Patterns.check_constructor_pattern
let vector_exhaustive = Patterns.vector_exhaustive
let check_exhaustiveness_basic = Patterns.check_exhaustiveness_basic
let check_exhaustiveness = Patterns.check_exhaustiveness
let matching_literal = Patterns.matching_literal
let require_patterns = Patterns.require_patterns
let non_exhaustive = Patterns.non_exhaustive

let diagnostic_of_error error =
  Diagnostic.error ~code:error.code ~message:error.message ?span:error.span
    ~notes:error.notes ~hints:error.hints ()
