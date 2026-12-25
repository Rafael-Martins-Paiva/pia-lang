type checked_value = {
  checked_value_info : Check_registry.value_info;
  checked_value_expression : Ast.expression;
  (* Typed lowering of the checked expression, built structurally by
     the synthetic typed lowering after checking. *)
  checked_value_hir : Hir.expression;
}

let dummy_function module_name return_type =
  {
    Check_registry.func_qualified_name = "";
    func_short_name = "";
    func_module = module_name;
    func_type_params = [];
    func_type_constraints = [];
    func_type_constraint_args = [];
    func_scheme_vars = [];
    func_params = [];
    func_return = return_type;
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

let register_values registry module_name (module_ : Ast.module_) aliases =
  Check_registration.register_values registry module_name module_ aliases

let check_value registry module_name (value : Ast.value_decl) aliases =
  let qualified_name = Check_registry.qualified module_name value.name in
  match Hashtbl.find_opt registry.Check_registry.values qualified_name with
  | None -> None
  | Some value_info ->
      let ctx =
        Check_context.create module_name
          (dummy_function module_name value_info.value_type)
          aliases registry
      in
      let actual_type, checked_expression =
        Check.check_expression ctx [] value.value
      in
      Check_types.unify value_info.value_type actual_type;
      Check_traits.check_pending_serializable registry ctx;
      let value_info =
        { value_info with value_type = Check_types.prune value_info.value_type }
      in
      Hashtbl.replace registry.Check_registry.values qualified_name value_info;
      Some
        {
          checked_value_info = value_info;
          checked_value_expression = checked_expression;
          checked_value_hir =
            snd
              (Check_synthetic.typed_expression registry aliases module_name []
                 [] value_info.value_type checked_expression);
        }

let check_values registry module_name (module_ : Ast.module_) aliases =
  List.filter_map
    (fun item ->
      match item with
      | Ast.Value value -> check_value registry module_name value aliases
      | _ -> None)
    module_.items
