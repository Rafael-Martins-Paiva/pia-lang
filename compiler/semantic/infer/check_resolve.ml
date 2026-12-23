open Check_registry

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
      | None -> (
          match name with
          | "map" | "Scoped" -> 2
          | "set" | "array" | "future" | "channel" -> 1
          | _ -> 0))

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

let substitute_type = Check_types.substitute_type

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
  func.func_type_params @ func.func_lifetime_params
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
    | TFunGeneric generic ->
        List.exists
          (fun (_, type_, _) -> scan type_)
          generic.generic_named_params
        || List.exists
             (fun (_, _, tys) -> List.exists scan tys)
             generic.generic_constraint_args
        || scan generic.generic_return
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
  | Ast.TypeProjection (base, associated_type, []) -> (
      let projection_key = base ^ "::" ^ associated_type in
      match List.assoc_opt projection_key type_params with
      | Some type_ -> type_
      | None ->
          fail ~code:"E_TYPE_UNKNOWN"
            ~message:("unknown type projection `" ^ projection_key ^ "`")
            ())
  | Ast.TypeProjection (base, associated_type, arguments) ->
      (* Generic associated projections with arguments are represented
         directly as named applications `Base::Assoc[args]`; substitution
         sites expand them through the impl's associated type. *)
      let argument_types =
        List.map
          (type_of_expanding current_module aliases registry expanding
             type_params)
          arguments
      in
      TNamed (base ^ "::" ^ associated_type, argument_types)
  | Ast.Named name -> (
      match List.assoc_opt name type_params with
      | Some type_ -> type_
      | None when name = "char" -> TNamed ("char", [])
      | None when name = "thread_pool" -> TNamed ("thread_pool", [])
      | None when Check_types.is_sink_type_name name -> TNamed (name, [])
      | None when Check_types.is_ifc_label_name name ->
          fail ~code:"E_TYPE_ARITY"
            ~message:
              ("type `" ^ name ^ "` expects 1 type argument(s), got 0")
            ()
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
      | name when String.starts_with ~prefix:"&" name ->
          check_arity 1;
          TNamed (name, args)
      | "map" ->
          check_arity 2;
          TNamed ("map", args)
      | "set" ->
          check_arity 1;
          TNamed ("set", args)
      | "array" ->
          check_arity 1;
          TNamed ("array", args)
      | "future" ->
          check_arity 1;
          TNamed ("future", args)
      | "channel" ->
          check_arity 1;
          TNamed ("channel", args)
      | "Scoped" ->
          check_arity 2;
          TNamed ("Scoped", args)
      | "char" ->
          check_arity 0;
          TNamed ("char", [])
      | ("Secret" | "Untrusted" | "TenantScoped" | "Trusted") as label_name ->
          check_arity 1;
          TNamed (label_name, args)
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
    | Ast.TypeProjection (base, associated_type, arguments) ->
        let projection_key = base ^ "::" ^ associated_type in
        List.iter check arguments;
        if arguments = [] then
          if List.mem projection_key type_params then ()
          else
            fail ~code:"E_TYPE_UNKNOWN"
              ~message:("unknown type projection `" ^ projection_key ^ "`")
              ()
        else if
          List.mem base type_params
          || known_named_type registry
               (resolve_type_name current_module aliases registry base)
        then ()
        else
          fail ~code:"E_TYPE_UNKNOWN"
            ~message:("unknown type projection `" ^ projection_key ^ "`")
            ()
    | Ast.Named name ->
        if List.mem name type_params then ()
        else if name = "char" then ()
        else if name = "thread_pool" then ()
        else if name = "Scoped" then ()
        else if Check_types.is_sink_type_name name then ()
        else if Check_types.is_ifc_label_name name then
          fail ~code:"E_TYPE_ARITY"
            ~message:
              ("type `" ^ name ^ "` expects 1 type argument(s), got 0")
            ()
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
        if String.starts_with ~prefix:"&" name then check_arity 1
        else if name = "list" then check_arity 1
        else if name = "option" then check_arity 1
        else if name = "result" then check_arity 2
        else if name = "map" then check_arity 2
        else if name = "Scoped" then check_arity 2
        else if
          name = "set" || name = "array" || name = "future"
          || name = "channel" || name = "Secret" || name = "Untrusted"
          || name = "TenantScoped" || name = "Trusted"
        then
          check_arity 1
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

let int_of_literal = Check_types.int_of_literal
let render_integer_literal = Check_types.render_integer_literal
let float_of_literal = Check_types.float_of_literal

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
  (* Type-qualified constructors (`Weird::Some`): resolve the type
     part to its qualified type key, then look up the case under
     the type's module. Falls through when the head is not a type
     (e.g. module-qualified names handled below). *)
  let qualified_found =
    let last_double_colon =
      let rec search index =
        if index < 0 then None
        else if name.[index] = ':' && name.[index + 1] = ':' then Some index
        else search (index - 1)
      in
      if String.length name >= 2 then search (String.length name - 2)
      else None
    in
    match last_double_colon with
    | Some index when index > 0 ->
        let type_part = String.sub name 0 index in
        let case_part =
          String.sub name (index + 2) (String.length name - index - 2)
        in
        let type_key =
          resolve_type_name current_module aliases registry type_part
        in
        (match find_in registry.types type_key with
        | Some info ->
            find_in registry.constructors
              (info.type_module ^ "::" ^ case_part)
        | None -> None)
    | _ -> None
  in
  match qualified_found with
  | Some _ as found -> found
  | None -> (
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
      ))

let find_value current_module aliases registry name =
  let name = resolve_name current_module aliases name in
  match find_in registry.values name with
  | Some _ as found -> found
  | None -> (
      match find_in registry.values (qualified current_module name) with
      | Some _ as found -> found
      | None -> find_in_ancestors registry.values current_module name)

let unseal_modules = Check_session.unseal_modules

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
  | Ast.Call (callee, arguments) ->
      let callee_secret =
        match callee with
        | Ast.Variable name -> (
            match find_function current_module aliases registry name with
            | Some func when func.func_secret_return -> true
            | _ -> false)
        | _ -> secret_expression current_module aliases registry vars callee
      in
      callee_secret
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
  (* Every remaining composite form propagates the taint of its
     subexpressions: a conditional branch, a field, an element, or a
     constructed payload derived from a secret value is secret. The
     flow-sensitive pass in [Security_checks] extends this to locals
     and assignments; this immediate check covers direct flows with
     a precise span. *)
  | Ast.Conditional (condition, then_value, else_value) ->
      secret_expression current_module aliases registry vars condition
      || secret_expression current_module aliases registry vars then_value
      || secret_expression current_module aliases registry vars else_value
  | Ast.Field (record, _) ->
      secret_expression current_module aliases registry vars record
  | Ast.Index (collection, index) ->
      secret_expression current_module aliases registry vars collection
      || secret_expression current_module aliases registry vars index
  | Ast.Propagate expr ->
      secret_expression current_module aliases registry vars expr
  | Ast.List items | Ast.Tuple items | Ast.SetLiteral items
  | Ast.ArrayLiteral items ->
      List.exists
        (secret_expression current_module aliases registry vars)
        items
  | Ast.MapLiteral entries ->
      List.exists
        (fun (key, value) ->
          secret_expression current_module aliases registry vars key
          || secret_expression current_module aliases registry vars value)
        entries
  | Ast.Constructor _ | Ast.ConstructorValue _ | Ast.Literal _ -> false
  | Ast.Closure _ -> false
  | Ast.Match (scrutinee, cases) ->
      secret_expression current_module aliases registry vars scrutinee
      || List.exists
           (fun (case : Ast.case) ->
             (match case.guard with
             | None -> false
             | Some guard ->
                 secret_expression current_module aliases registry vars guard)
             || List.exists
                  (fun statement ->
                    secret_statement current_module aliases registry vars
                      statement)
                  case.body)
           cases
  | Ast.Raise exception_ ->
      secret_expression current_module aliases registry vars exception_
  | Ast.Try (body, cases) | Ast.TryFinally (body, cases, _) ->
      List.exists
        (secret_statement current_module aliases registry vars)
        body
      || List.exists
           (fun (case : Ast.case) ->
             (match case.guard with
             | None -> false
             | Some guard ->
                 secret_expression current_module aliases registry vars guard)
             || List.exists
                  (fun statement ->
                    secret_statement current_module aliases registry vars
                      statement)
                  case.body)
           cases

and secret_statement current_module aliases registry vars statement =
  match statement with
  | Ast.Expr expression ->
      secret_expression current_module aliases registry vars expression
  | Ast.Let let_decl ->
      secret_expression current_module aliases registry vars let_decl.let_value
  | Ast.Assign (_, value, _) | Ast.FieldAssign (_, _, value, _)
  | Ast.NestedFieldAssign (_, _, value, _) ->
      secret_expression current_module aliases registry vars value
  | Ast.IndexAssign (_, index, value, _) ->
      secret_expression current_module aliases registry vars index
      || secret_expression current_module aliases registry vars value
  | Ast.Return (Some value, _) ->
      secret_expression current_module aliases registry vars value
  | Ast.Return (None, _) -> false
  | Ast.If if_stmt ->
      secret_expression current_module aliases registry vars if_stmt.condition
      || List.exists
           (secret_statement current_module aliases registry vars)
           if_stmt.then_body
      || List.exists
           (fun (condition, body) ->
             secret_expression current_module aliases registry vars condition
             || List.exists
                  (secret_statement current_module aliases registry vars)
                  body)
           if_stmt.elifs
      || (match if_stmt.else_body with
          | None -> false
          | Some body ->
              List.exists
                (secret_statement current_module aliases registry vars)
                body)
  | Ast.While (condition, body, _) ->
      secret_expression current_module aliases registry vars condition
      || List.exists
         (secret_statement current_module aliases registry vars)
         body
  | Ast.For (_, iterable, body, _) ->
      secret_expression current_module aliases registry vars iterable
      || List.exists
           (secret_statement current_module aliases registry vars)
           body
  | Ast.With (_, body, _) | Ast.Borrow (_, _, _, body, _)
  | Ast.SpawnScope (body, _) ->
      List.exists (secret_statement current_module aliases registry vars) body
  | Ast.Select (cases, _) ->
      List.exists
        (fun (case : Ast.select_case) ->
          (match case.select_expr with
          | None -> false
          | Some expr ->
              secret_expression current_module aliases registry vars expr)
          || List.exists
               (secret_statement current_module aliases registry vars)
               case.select_body)
        cases
  | Ast.Errdefer body ->
      List.exists (secret_statement current_module aliases registry vars) body
  | Ast.Break | Ast.Continue -> false

let type_params_for registry type_name =
  match find_in registry.types type_name with
  | Some type_info -> type_info.type_params
  | None -> []

let replacements = Check_types.replacements
let instantiate = Check_types.instantiate
let fresh_type_args = Check_types.fresh_type_args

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

let collect_defined_names (module_ : Ast.module_) =
  let names = ref [] in
  List.iter
    (fun item ->
      match item with
      | Ast.Function func -> names := func.name :: !names
      | Ast.Record record -> names := record.name :: !names
      | Ast.Opaque opaque -> names := opaque.name :: !names
      | Ast.Enum enum ->
          names := enum.name :: !names;
          List.iter
            (fun (case : Ast.enum_case) -> names := case.name :: !names)
            enum.cases
      | Ast.Value value -> names := value.name :: !names
      | Ast.Trait trait -> names := trait.name :: !names
      | Ast.Exception exception_ -> names := exception_.name :: !names
      | Ast.TypeAlias type_alias -> names := type_alias.name :: !names
      | Ast.Import import_ ->
          (* An imported binding counts as defined in this module so
             a facade module can list it in #[expose] (re-export);
             exposure at the origin is still enforced separately by
             register_import when the import itself is checked. *)
          names :=
            Option.value ~default:import_.name import_.alias :: !names
      | _ -> ())
    module_.items;
  List.rev !names

