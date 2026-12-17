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

(* Impls compete when one dispatch group (same trait, method, and
   rendered pattern trait arguments) contains implementations for
   more than one target key: the runtime guards of a single dispatch
   function cannot distinguish them (e.g. `Box[T]` vs `Box[int]`
   erased), so calls must carry a dictionary selecting the impl. *)
let impl_group_competes registry trait_key method_name rendered_args =
  let impls =
    match Hashtbl.find_opt registry.trait_impls trait_key with
    | Some impls -> impls
    | None -> []
  in
  let keys =
    List.filter_map
      (fun impl ->
        if
          impl.impl_method_name = method_name
          && rendered_type_args impl.impl_trait_type_args = rendered_args
        then Some impl.impl_type_key
        else None)
      impls
  in
  List.sort_uniq String.compare keys |> List.length > 1

let trait_has_competing_impls registry trait_key =
  let impls =
    match Hashtbl.find_opt registry.trait_impls trait_key with
    | Some impls -> impls
    | None -> []
  in
  List.exists
    (fun impl ->
      impl_group_competes registry trait_key impl.impl_method_name
        (rendered_type_args impl.impl_trait_type_args))
    impls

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
                    not
                      (List.exists trait_dictionary_type_has_vars trait_args
                      || trait_has_competing_impls registry trait_name)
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

(* ---- impl pattern matching and specialization selection ---- *)

(* Freshen every named type variable in [tys] by name, returning the
   freshened types and the name->fresh replacements used. *)
let freshen_named_types tys =
  let vars = List.fold_left (fun accumulated type_ -> trait_inference_vars type_ accumulated) [] tys in
  let replacements = ref [] in
  List.iter
    (fun var ->
      if not (List.mem_assoc var.name !replacements) then
        replacements :=
          (var.name, Check_types.fresh_named_var var.name) :: !replacements)
    vars;
  (List.map (substitute_type !replacements) tys, !replacements)

let save_var_links tys =
  let vars = List.fold_left (fun accumulated type_ -> trait_inference_vars type_ accumulated) [] tys in
  List.map (fun var -> (var, var.link)) vars

let restore_var_links saved =
  List.iter (fun (var, link) -> var.link <- link) saved

type impl_match = {
  impl_match_impl : trait_impl_info;
  impl_match_pattern_args : ty list;
  impl_match_trait_args : ty list;
  impl_match_assoc_types : (string * string list * ty) list;
  (* Impl header constraints instantiated against this receiver:
     (impl param, constraint name, substituted constraint args,
     substituted param type). Concrete entries are enforced at
     selection; still-variable entries are propagation obligations
     checked against the caller's declared constraints at the
     trait-call site (impl_match_constraints_ok). *)
  impl_match_constraint_checks : (string * string * ty list * ty) list;
}

let impl_pattern_tys impl =
  impl.impl_target_type :: impl.impl_trait_type_args

let impl_specificity_score impl =
  let tys = impl_pattern_tys impl in
  let vars = List.fold_left (fun accumulated type_ -> trait_inference_vars type_ accumulated) [] tys in
  let distinct =
    List.fold_left
      (fun accumulated var ->
        if List.mem var.name accumulated then accumulated else var.name :: accumulated)
      [] vars
    |> List.length
  in
  let rec count_occurrences type_ =
    match prune type_ with
    | TVar _ -> 1
    | TList item | TOption item -> count_occurrences item
    | TTuple items | TNamed (_, items) ->
        List.fold_left (fun total item -> total + count_occurrences item) 0 items
    | TResult (ok, error) -> count_occurrences ok + count_occurrences error
    | TFun (params, return_) ->
        List.fold_left (fun total item -> total + count_occurrences item)
          (count_occurrences return_) params
    | TFunNamed (params, return_) ->
        List.fold_left
          (fun total (_, type_, _) -> total + count_occurrences type_)
          (count_occurrences return_) params
    | TFunGeneric generic ->
        List.fold_left
          (fun total (_, type_, _) -> total + count_occurrences type_)
          (count_occurrences generic.generic_return)
          generic.generic_named_params
    | _ -> 0
  in
  let rec count_concrete type_ =
    match prune type_ with
    | TVar _ -> 0
    | TList item -> 1 + count_concrete item
    | TOption item -> 1 + count_concrete item
    | TTuple items ->
        List.fold_left (fun total item -> total + 1 + count_concrete item) 1 items
    | TNamed (_, items) ->
        List.fold_left (fun total item -> total + count_concrete item) 1 items
    | TResult (ok, error) -> 1 + count_concrete ok + count_concrete error
    | TFun (params, return_) ->
        List.fold_left (fun total item -> total + count_concrete item)
          (1 + count_concrete return_) params
    | TFunNamed (params, return_) ->
        List.fold_left
          (fun total (_, type_, _) -> total + count_concrete type_)
          (1 + count_concrete return_) params
    | TFunGeneric generic ->
        List.fold_left
          (fun total (_, type_, _) -> total + count_concrete type_)
          (1 + count_concrete generic.generic_return)
          generic.generic_named_params
    | _ -> 1
  in
  let occurrences =
    List.fold_left (fun total type_ -> total + count_occurrences type_) 0 tys
  in
  let concrete =
    List.fold_left (fun total type_ -> total + count_concrete type_) 0 tys
  in
  (distinct, occurrences, -concrete)

(* Trial-match one impl's target pattern against a receiver type.
   Receiver variable links are restored after the trial; the returned
   trait arguments and associated types are instantiated snapshots.
   Pattern trait arguments are separate unlinked fresh copies (names
   preserved) suitable for dispatch naming. *)
let dummy_current_function : function_info =
  {
    func_qualified_name = "";
    func_short_name = "";
    func_module = "";
    func_type_params = [];
    func_type_constraints = [];
    func_type_constraint_args = [];
    func_scheme_vars = [];
    func_params = [];
    func_return = TError;
    func_attributes = [];
    func_caps = None;
    func_effects = None;
    func_privileges = None;
    func_trust = [];
    func_secret_return = false;
    func_exposed = false;
    func_extern = None;
    func_lifetime_params = [];
    func_lifetime_bounds = [];
  }

(* Does [candidate]'s pattern cover every instance of [target_ty]
   (used for supertrait requirements of generic impls)? The candidate
   pattern is freshened and unified with the target; coverage holds
   when unification succeeds, does not narrow the target's variables,
   and the instantiated trait arguments render as required. *)
let impl_covers candidate target_ty required_rendered =
  let all =
    candidate.impl_target_type :: candidate.impl_trait_type_args
  in
  let freshened, _replacements = freshen_named_types all in
  let saved = save_var_links [ target_ty ] in
  let covers =
    try
      (match freshened with
      | target_fresh :: args_fresh ->
          unify target_fresh target_ty;
          let rendered =
            rendered_type_args (List.map prune args_fresh)
          in
          let unchanged =
            List.for_all
              (fun (var, link) ->
                match (var.link, link) with
                | None, None -> true
                | Some _, Some _ -> true
                | _ -> false)
              saved
          in
          unchanged && rendered = required_rendered
      | [] -> false)
    with Check_error _ -> false
  in
  restore_var_links saved;
  covers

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
            let rendered_args = rendered_type_args type_args in
            (* Pattern matching: generic and specialized impls whose
               target patterns match the concrete type, keeping their
               instantiated trait arguments. *)
            let matching_pairs =
              List.filter_map
                (fun impl ->
                  Option.map
                    (fun matched -> (impl, matched))
                    (try_impl_match registry impl type_))
                impls
              |> List.filter (fun (_, matched) ->
                     impl_match_constraints_ok registry current_function
                       matched)
            in
            let matching_rendered =
              List.filter_map
                (fun (impl, matched) ->
                  if
                    rendered_type_args matched.impl_match_trait_args
                    = rendered_args
                  then Some impl
                  else None)
                matching_pairs
            in
            let impls =
              match matching_rendered with
              | _ :: _ as matching -> matching
              | [] when List.exists type_contains_vars type_args ->
                  List.filter_map
                    (fun (impl, matched) ->
                      if
                        try_match_trait_impl_args type_args
                          matched.impl_match_trait_args
                      then Some impl
                      else None)
                    matching_pairs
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

and try_impl_match registry impl receiver =
  match prune receiver with
  | TVar _ -> None
  | _ ->
      let assoc_tys =
        List.map (fun (_, _, type_) -> type_) impl.impl_associated_types
      in
      let constraint_tys =
        List.concat_map (fun (_, _, tys) -> tys) impl.impl_constraints
      in
      let all =
        impl.impl_target_type
        :: (impl.impl_trait_type_args @ assoc_tys @ constraint_tys)
      in
      let freshened, replacements = freshen_named_types all in
      let pattern_args, _ = freshen_named_types impl.impl_trait_type_args in
      let saved = save_var_links [ receiver ] in
      (try
         (match freshened with
         | target_fresh :: rest ->
             unify target_fresh receiver;
             let trait_args_fresh =
               List.filteri
                 (fun index _ -> index < List.length impl.impl_trait_type_args)
                 rest
             in
             let assoc_fresh =
               List.filteri
                 (fun index _ -> index >= List.length impl.impl_trait_type_args)
                 rest
             in
             let constraint_checks =
               List.filter_map
                 (fun (param, cname, stored_tys) ->
                   match List.assoc_opt param replacements with
                   | None -> None
                   | Some fresh_ty ->
                       Some
                         ( param,
                           cname,
                           List.map
                             (fun ty ->
                               prune (substitute_type replacements ty))
                             stored_tys,
                           prune fresh_ty ))
                 impl.impl_constraints
             in
             let constraints_ok =
               List.for_all
                 (fun (param, cname, arg_tys, param_ty) ->
                   match param_ty with
                   | TVar _ -> true
                   | _ -> (
                       try
                         check_type_satisfies_with_args registry
                           dummy_current_function param cname arg_tys
                           param_ty;
                         true
                       with Check_error _ -> false))
                 constraint_checks
             in
             let trait_args = List.map prune trait_args_fresh in
             let assoc_types =
               List.map2
                 (fun (name, params, _) type_ -> (name, params, prune type_))
                 impl.impl_associated_types assoc_fresh
             in
             restore_var_links saved;
             (if constraints_ok then
                Some
                  {
                    impl_match_impl = impl;
                    impl_match_pattern_args = pattern_args;
                    impl_match_trait_args = trait_args;
                    impl_match_assoc_types = assoc_types;
                    impl_match_constraint_checks = constraint_checks;
                  }
              else None)
         | [] ->
             restore_var_links saved;
             None)
       with Check_error _ ->
         restore_var_links saved;
         None)

(* Select the most specific impl whose target pattern matches the
   receiver (specialization). Equally specific matching impls are an
   ambiguity error. *)
and select_impl_match registry trait_key receiver ~method_name
    ~expected_rendered =
  match prune receiver with
  | TVar _ -> None
  | _ ->
      let impls =
        match Hashtbl.find_opt registry.trait_impls trait_key with
        | Some impls -> impls
        | None -> []
      in
      let impls =
        match method_name with
        | None -> impls
        | Some name ->
            List.filter (fun impl -> impl.impl_method_name = name) impls
      in
      let candidates =
        List.filter_map (fun impl -> try_impl_match registry impl receiver) impls
      in
      let candidates =
        match expected_rendered with
        | None -> candidates
        | Some rendered ->
            List.filter
              (fun candidate ->
                rendered_type_args candidate.impl_match_trait_args = rendered)
              candidates
      in
      (* Registry entries are per-method: several entries can belong
         to one impl. Deduplicate by target key + pattern arguments. *)
      let candidates =
        let seen = ref [] in
        List.filter
          (fun candidate ->
            let key =
              ( candidate.impl_match_impl.impl_type_key,
                rendered_type_args candidate.impl_match_pattern_args )
            in
            if List.mem key !seen then false
            else (
              seen := key :: !seen;
              true))
          candidates
      in
      let sorted =
        List.sort
          (fun left right ->
            compare
              (impl_specificity_score left.impl_match_impl)
              (impl_specificity_score right.impl_match_impl))
          candidates
      in
      (match sorted with
      | [] -> None
      | [ best ] -> Some best
      | best :: second :: _ ->
          if
            impl_specificity_score best.impl_match_impl
            = impl_specificity_score second.impl_match_impl
          then
            fail ~code:"E_TRAIT_IMPL_AMBIGUOUS"
              ~message:
                ("ambiguous implementation of trait `"
                ^ constructor_short trait_key
                ^ "` for type `" ^ trait_type_key receiver
                ^ "`: multiple equally specific implementations match")
              ()
          else Some best)

(* Propagation obligations from a selected impl match: an entry
   whose instantiated param type is still a variable of the
   enclosing generic function holds only when that function
   declares the constraint itself (checked-kind or supertrait
   implication included). Fresh inference variables ("_") are
   not yet determined and are deferred, mirroring named-type
   constraint checking. *)
and impl_match_constraints_ok registry current_function matched =
  List.for_all
    (fun (param, cname, arg_tys, param_ty) ->
      match prune param_ty with
      | TVar var when var.name = "_" -> true
      | _ -> (
          try
            check_type_satisfies_with_args registry current_function param
              cname arg_tys param_ty;
            true
          with Check_error _ -> false))
    matched.impl_match_constraint_checks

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
          (* With overlapping (generic/specialized) impls sharing a
             dispatch name, suffix the selected impl's target key so
             dictionary construction picks that impl. *)
          let concrete_dispatch_name =
            match
              select_impl_match registry
                requirement.dictionary_trait_name receiver_type
                ~method_name:None ~expected_rendered:(Some rendered_args)
            with
            | Some matched ->
                concrete_dispatch_name
                ^ "|" ^ matched.impl_match_impl.impl_type_key
            | None -> concrete_dispatch_name
          in
          Ast.Literal (Ast.StringLiteral concrete_dispatch_name)
      in
      dictionary_argument value)
    (user_trait_dictionary_requirements registry func)

let trait_dictionary_arguments current_function registry func type_args =
  user_trait_dictionary_arguments registry func type_args
  @ checked_kind_dictionary_arguments current_function func type_args

(* Does constraint [sub] with [sub_args] imply [target] with
   [target_args] through the supertrait graph? [self_ty] is what
   `Self` in supertrait arguments refers to (the constrained type
   parameter's own type). *)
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


(* Serializable shapes for the safe-serialization slice: primitive,
   list/array/set/map/tuple/option/result composites, and named
   records/enums whose type is not opaque, not linear, and whose
   #[data(...)] labels do not intersect [forbidden_labels] (by
   default secret/trusted/tenant: labels that serialized input must
   never forge), with all field/payload and type-argument types
   serializable. Functions, exceptions, dictionaries, type
   variables, and unknown named types are rejected. Recursive named
   types are accepted coinductively (visited assumed serializable). *)
let serializable_type ~forbidden_labels registry type_ =
  let rec go visited type_ =
    match prune type_ with
    | TUnit | TBool | TInt | TFloat | TStr | TBytes -> true
    | TList element | TOption element -> go visited element
    | TNamed ("map", [ key; value ]) -> go visited key && go visited value
    | TNamed ("set", [ element ]) | TNamed ("array", [ element ]) ->
        go visited element
    | TTuple items -> List.for_all (go visited) items
    | TResult (ok, error) -> go visited ok && go visited error
    | TNamed (name, args) ->
        let visit_key = (name, rendered_type_args args) in
        if List.mem visit_key visited then true
        else
          (match Hashtbl.find_opt registry.types name with
          | None -> false
          | Some info ->
              let has_attr attribute_name =
                List.exists
                  (fun (attribute : Ast.attribute) ->
                    attribute.Ast.name = attribute_name)
                  info.type_attributes
              in
              let forbidden =
                match
                  List.find_opt
                    (fun (attribute : Ast.attribute) ->
                      attribute.Ast.name = "data")
                    info.type_attributes
                with
                | Some attribute ->
                    List.exists
                      (fun label -> List.mem label attribute.payload)
                      forbidden_labels
                | None -> false
              in
              if has_attr "opaque" || has_attr "linear" || forbidden then false
              else
                let visited = visit_key :: visited in
                let replacements =
                  List.combine info.type_params args
                in
                let component_tys =
                  match info.kind with
                  | RecordType fields ->
                      List.map
                        (fun field ->
                          substitute_type replacements field.field_type)
                        fields
                  | EnumType cases ->
                      List.concat_map
                        (fun case ->
                          List.map
                            (substitute_type replacements)
                            case.enum_payload)
                        cases
                in
                List.for_all (go visited) component_tys
                && List.for_all (go visited) args)
    | _ -> false
  in
  go [] type_

let module_policy_labels registry module_name =
  match Hashtbl.find_opt registry.modules module_name with
  | Some info -> info.Check_registry.module_policy
  | None -> []

let forbidden_data_labels ~strict =
  (* Serialized input must never forge `secret`, `trusted`, or
     `tenant` values. Under `#[policy(no_unchecked_deserialization)]`
     no #[data(...)]-labeled type may cross the boundary at all. *)
  if strict then [ "secret"; "trusted"; "tenant"; "untrusted"; "public" ]
  else [ "secret"; "trusted"; "tenant" ]

let check_serializable ~strict registry type_ =
  if
    not
      (serializable_type ~forbidden_labels:(forbidden_data_labels ~strict)
         registry type_)
  then
    fail ~code:"E_SERIALIZE"
      ~message:
        ("value of type `" ^ type_name type_
       ^ "` cannot be serialized; secret/trusted/tenant-labeled, linear, \
          opaque, function, and exception values are not serializable")
      ()

let check_pending_serializable registry (ctx : Check_context.t) =
  let strict =
    List.mem "no_unchecked_deserialization"
      (module_policy_labels registry ctx.Check_context.module_name)
  in
  List.iter
    (fun type_ -> check_serializable ~strict registry (prune type_))
    !(ctx.pending_serializable)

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
