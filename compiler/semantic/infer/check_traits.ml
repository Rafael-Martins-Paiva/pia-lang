open Check_registry
open Check_resolve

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
  | TFunGeneric generic ->
      trait_type_key
        (TFunNamed (generic.generic_named_params, generic.generic_return))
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
  | TFunGeneric generic ->
      List.exists
        (fun (_, type_, _) -> trait_dictionary_type_has_vars type_)
        generic.generic_named_params
      || List.exists
           (fun (_, _, tys) ->
             List.exists trait_dictionary_type_has_vars tys)
           generic.generic_constraint_args
      || trait_dictionary_type_has_vars generic.generic_return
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
  (* Transitive supertrait closure of one constraint: the constraint
     itself plus every supertrait reachable through trait_supertraits,
     with arguments substituted (trait params from the constraint's
     checked args, Self from the constrained type parameter). *)
  let expand_constraint type_param constraint_name checked_args =
    let self_ty =
      match
        List.find_opt
          (fun (var : tyvar) -> var.name = type_param)
          func.func_scheme_vars
      with
      | Some var -> TVar var
      | None -> TError
    in
    let rec visit visited trait_key trait_args accumulated =
      let visit_key = (trait_key, rendered_type_args trait_args) in
      if List.mem visit_key visited then accumulated
      else
        let accumulated = (trait_key, trait_args) :: accumulated in
        match Hashtbl.find_opt registry.traits trait_key with
        | None -> accumulated
        | Some trait ->
            let zip_trunc left right =
              let rec loop acc = function
                | x :: xs, y :: ys -> loop ((x, y) :: acc) (xs, ys)
                | _ -> List.rev acc
              in
              loop [] (left, right)
            in
            List.fold_left
              (fun accumulated (super_key, super_tys) ->
                let replacements =
                  zip_trunc trait.trait_type_params trait_args
                  @ [ ("Self", self_ty) ]
                in
                let super_args =
                  List.map (substitute_type replacements) super_tys
                in
                visit (visit_key :: visited) super_key super_args accumulated)
              accumulated trait.trait_supertraits
    in
    List.rev (visit [] constraint_name checked_args [])
  in
  let requirements =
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
              List.filter_map
                (fun (trait_name, trait_args) ->
                  if
                    not (List.exists trait_dictionary_type_has_vars trait_args)
                  then None
                  else
                    Some
                      {
                        dictionary_param_name =
                          shared_dictionary_param type_param trait_name;
                        dictionary_type_param = type_param;
                        dictionary_trait_name = trait_name;
                        dictionary_type_args = trait_args;
                        dictionary_method_name = "";
                      })
                (expand_constraint type_param constraint_name checked_args))
          constraints)
      func.func_type_constraints
  in
  (* Deduplicate identical requirements arising from overlapping
     constraint declarations. *)
  let seen = ref [] in
  List.filter
    (fun requirement ->
      let key =
        ( requirement.dictionary_param_name,
          rendered_type_args requirement.dictionary_type_args )
      in
      if List.mem key !seen then false
      else (
        seen := key :: !seen;
        true))
    requirements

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
  | TFunGeneric generic ->
      List.exists
        (fun (_, type_, _) ->
          trait_dictionary_type_has_scheme_vars current_function type_)
        generic.generic_named_params
      || List.exists
           (fun (_, _, tys) ->
             List.exists
               (trait_dictionary_type_has_scheme_vars current_function)
               tys)
           generic.generic_constraint_args
      || trait_dictionary_type_has_scheme_vars current_function
           generic.generic_return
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
  | TFunGeneric generic ->
      trait_inference_vars generic.generic_return
        (List.fold_left
           (fun accumulated (_, _, tys) ->
             List.fold_left
               (fun accumulated ty -> trait_inference_vars ty accumulated)
               accumulated tys)
           (List.fold_left
              (fun accumulated (_, type_, _) ->
                trait_inference_vars type_ accumulated)
              accumulated generic.generic_named_params)
           generic.generic_constraint_args)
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

(* Does constraint [sub] with [sub_args] imply [target] with
   [target_args] through the supertrait graph? [self_ty] is what
   `Self` in supertrait arguments refers to (the constrained type
   parameter's own type). *)
let rec constraint_implies_supertrait registry visited subtrait_key
    subtrait_args target_key target_args self_ty =
  let visit_key = (subtrait_key, rendered_type_args subtrait_args) in
  if List.mem visit_key visited then false
  else if
    subtrait_key = target_key
    && (rendered_type_args subtrait_args = rendered_type_args target_args
        || try_match_trait_impl_args target_args subtrait_args)
  then true
  else
    match Hashtbl.find_opt registry.traits subtrait_key with
    | None -> false
    | Some trait ->
        let zip_trunc left right =
          let rec loop acc = function
            | x :: xs, y :: ys -> loop ((x, y) :: acc) (xs, ys)
            | _ -> List.rev acc
          in
          loop [] (left, right)
        in
        List.exists
          (fun (super_key, super_tys) ->
            let replacements =
              zip_trunc trait.trait_type_params subtrait_args
              @ [ ("Self", self_ty) ]
            in
            let super_args =
              List.map (substitute_type replacements) super_tys
            in
            constraint_implies_supertrait registry
              (visit_key :: visited) super_key super_args target_key
              target_args self_ty)
          trait.trait_supertraits

let rec scheme_var_has_or_infers_type_constraint registry current_function
    var constraint_name type_args =
  if
    scheme_var_has_type_constraint current_function var constraint_name
      type_args
  then true
  else
    let rec find_matching remaining =
      match remaining with
      | [] -> false
      | (type_param, name, checked_args) :: rest ->
          if type_param = var.name && name = constraint_name
             && try_match_trait_impl_args type_args checked_args
          then true
          else if
            type_param = var.name
            && constraint_implies_supertrait registry [] name checked_args
                 constraint_name type_args (TVar var)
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
        scheme_var_has_or_infers_type_constraint registry current_function
          var constraint_name type_args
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

(* Check every named-type instantiation occurring in [type_] against
   the `where`/bracket constraints declared on that type's parameters
   (records/enums). Constraint arguments are substituted with the
   instantiation's type arguments; an argument that is still a type
   variable of [current_function] propagates through its own declared
   constraints, mirroring generic call checking. *)
let check_named_type_constraints registry current_function type_ =
  let check_shallow name args =
    match Hashtbl.find_opt registry.types name with
    | None -> ()
    | Some info ->
        let replacements = List.combine info.type_params args in
        List.iter
          (fun (type_param_name, constraints) ->
            let type_arg =
              match List.assoc_opt type_param_name replacements with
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
                      info.type_param_constraint_args
                  with
                  | Some (_, _, stored_args) -> stored_args
                  | None -> []
                in
                let checked_args =
                  List.map
                    (fun stored -> substitute_type replacements stored)
                    checked_args
                in
                (* A still-unbound fresh inference variable (name
                   "_") is not yet determined: constructor type
                   arguments are commonly fixed by the surrounding
                   unification (expected argument/annotation type)
                   after the constructor expression is checked, e.g.
                   a payload-free enum case like `Nothing`. Named
                   scheme variables still propagate-check below. *)
                (match prune type_arg with
                | TVar var when var.name = "_" -> ()
                | _ ->
                    check_type_satisfies_with_args registry
                      current_function type_param_name constraint_name
                      checked_args type_arg))
              constraints)
          info.type_param_constraints
  in
  let rec visit type_ =
    match prune type_ with
    | TNamed (name, args) ->
        check_shallow name args;
        List.iter visit args
    | TList item | TOption item -> visit item
    | TTuple items -> List.iter visit items
    | TResult (ok, error) ->
        visit ok;
        visit error
    | TFun (params, return_) ->
        List.iter visit params;
        visit return_
    | TFunNamed (params, return_) ->
        List.iter (fun (_, type_, _) -> visit type_) params;
        visit return_
    | TFunGeneric generic ->
        List.iter (fun (_, type_, _) -> visit type_) generic.generic_named_params;
        List.iter
          (fun (_, _, tys) -> List.iter visit tys)
          generic.generic_constraint_args;
        visit generic.generic_return
    | _ -> ()
  in
  visit type_


(* Expand generic associated projections (`Self::Item[args]`, stored as
   `TNamed ("Self::Item", args)`) through an associated-type map:
   assoc_name -> (gat_params, impl associated type). When no impl
   entry applies and [self_base] is given, the base is renamed to the
   abstract receiver's parameter name (`X::Item[args]`); otherwise the
   projection is left as is. *)
let expand_named_projections self_base assoc_map type_ =
  let rec go ty =
    match prune ty with
    | TNamed (key, args) -> (
        let args = List.map go args in
        match String.split_on_char ':' key with
        | [ base; ""; associated ] when base = "Self" -> (
            match List.assoc_opt associated assoc_map with
            | Some (params, assoc_ty)
              when List.length params = List.length args ->
                go
                  (substitute_type (List.combine params args) assoc_ty)
            | _ -> (
                match self_base with
                | Some renamed_base ->
                    TNamed (renamed_base ^ "::" ^ associated, args)
                | None -> TNamed (key, args)))
        | _ -> TNamed (key, args))
    | TList item -> TList (go item)
    | TOption item -> TOption (go item)
    | TResult (ok, error) -> TResult (go ok, go error)
    | TTuple items -> TTuple (List.map go items)
    | TFun (params, return_type) ->
        TFun (List.map go params, go return_type)
    | TFunNamed (params, return_type) ->
        TFunNamed
          ( List.map
              (fun (name, param_type, default) ->
                (name, go param_type, default))
              params,
            go return_type )
    | other -> other
  in
  go type_
