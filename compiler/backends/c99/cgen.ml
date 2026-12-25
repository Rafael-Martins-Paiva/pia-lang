open Cgen_emitter
open Cgen_mono
open Cgen_decls

module Literals = Cgen_literals.Make (struct
  type nonrec emitter = emitter

  let temp = temp
  let emit = emit
end)

module Patterns = Cgen_patterns.Make (struct
  type nonrec emitter = emitter

  let temp = temp
  let emit = emit
  let literal_string = Literals.literal_string
end)

let gen_mir_expression_cell :
    (Cgen_context.t -> Mir_types.mir_expression -> string) ref =
  ref (fun _ _ -> failwith "calls service not installed")

module Calls = Cgen_calls.Make (struct
  let gen_mir_expression ctx expression =
    !gen_mir_expression_cell ctx expression

  let literal_string emitter text = Literals.literal_string emitter text
end)

module Statements = Cgen_statements.Make (struct
  let gen_mir_expression ctx expression =
    !gen_mir_expression_cell ctx expression

  let emit_pattern emitter registry scrut pattern success =
    Patterns.emit_pattern emitter registry scrut pattern success
end)

module Expressions = Cgen_expressions.Make (struct
  let gen_mir_named_call ctx name arguments =
    Calls.gen_mir_named_call ctx name arguments

  let gen_mir_call ctx callee arguments =
    Calls.gen_mir_call ctx callee arguments

  let gen_mir_indirect_call ctx callee arguments =
    Calls.gen_mir_indirect_call ctx callee arguments

  let prepare_mir_cases ctx cases = Statements.prepare_mir_cases ctx cases

  let gen_match_ast ctx scrutinee cases =
    Statements.gen_match_ast ctx scrutinee cases

  let gen_mir_match_cases ctx scrut result done_name cases =
    Statements.gen_mir_match_cases ctx scrut result done_name cases

  let emit_mir_block_value ctx statements result =
    Statements.emit_mir_block_value ctx statements result

  let gen_try_finally_mir ctx body cases finalizer =
    Statements.gen_try_finally_mir ctx body cases finalizer

  let finish_mir_block ctx statements =
    Statements.finish_mir_block ctx statements

  let gen_literal emitter literal = Literals.gen_literal emitter literal
  let literal_string emitter text = Literals.literal_string emitter text
end)

let gen_expression (ctx : Cgen_context.t) expression =
  let expression =
    Mir_erase.erase_expression_types
      (Mir_ssa.ssa_rename_expression
         (Mir_mono.rewrite_function_value_expression
            (mono_clone_for ctx.emitter ctx.registry ctx.current_module)
            (optimize_expression_named ctx.emitter ctx.current_module
               (Mir_mono.rewrite_expression
                  (mono_clone_for ctx.emitter ctx.registry ctx.current_module)
                  (Mir_mono.lower_expression expression)))))
  in
  Expressions.gen_mir_expression ctx expression

let () = gen_mir_expression_cell := Expressions.gen_mir_expression
let emit_pattern = Patterns.emit_pattern
let _ = emit_pattern
let literal_string = Literals.literal_string
let gen_literal = Literals.gen_literal
let _ = (literal_string, gen_literal)

let checked_kind_dispatch_name kind method_name =
  "__trait_dispatch_" ^ kind ^ "_" ^ method_name

let checked_kind_concrete_dispatch_name name key = name ^ "_concrete_" ^ key

let emit_concrete_dispatch emitter name arity body =
  let rendered_dispatch_name = mangle name in
  let args = List.init arity (fun index -> Printf.sprintf "a%d" index) in
  let rendered_dispatch_params =
    if args = [] then "void"
    else String.concat ", " (List.map (fun name -> "PValue " ^ name) args)
  in
  emitf emitter "PValue %s(%s);" rendered_dispatch_name rendered_dispatch_params;
  emitf emitter "PIA_WEAK PValue %s(%s) {" rendered_dispatch_name
    rendered_dispatch_params;
  emitf emitter "return %s;" body;
  emit emitter "}"

let emit_checked_dispatch emitter name arity body_of_key keys =
  let rendered_dispatch_name = mangle name in
  let args = List.init arity (fun index -> Printf.sprintf "a%d" index) in
  let dispatch_args = args @ [ "pia_dict_key" ] in
  let rendered_dispatch_params =
    String.concat ", " (List.map (fun name -> "PValue " ^ name) dispatch_args)
  in
  let rendered_call_args = String.concat ", " args in
  let key_match key =
    "pia_dictionary_key_is(pia_dict_key, " ^ c_string key ^ ")"
  in
  List.iter
    (fun key ->
      let concrete_name = checked_kind_concrete_dispatch_name name key in
      emit_concrete_dispatch emitter concrete_name arity (body_of_key key))
    keys;
  emitf emitter "PValue %s(%s);" rendered_dispatch_name rendered_dispatch_params;
  emitf emitter "PIA_WEAK PValue %s(%s) {" rendered_dispatch_name
    rendered_dispatch_params;
  (* Synthetic stubs may have no keys/impls referencing every parameter;
     void casts keep generated C warning-free under -Wextra. *)
  List.iter (fun param -> emitf emitter "(void)%s;" param) dispatch_args;
  List.iter
    (fun key ->
      let concrete_name = checked_kind_concrete_dispatch_name name key in
      let rendered_concrete_name = mangle concrete_name in
      let call = rendered_concrete_name ^ "(" ^ rendered_call_args ^ ")" in
      emitf emitter "if (%s) return %s;" (key_match key) call)
    keys;
  emitf emitter "pia_fail(%s);" (c_string "no checked trait implementation");
  emit emitter "return pia_unit();";
  emit emitter "}"

let pattern_bound_names = Cgen_checked_kinds.pattern_bound_names
let drop_checked = Cgen_checked_kinds.drop_checked

let checked_kind_dictionary_keys =
  Cgen_checked_kinds.checked_kind_dictionary_keys

let checked_kind_keys_for keys kind =
  List.filter_map
    (fun (keyed_kind, key) -> if keyed_kind = kind then Some key else None)
    keys

let derive_payload_of type_info =
  match
    Check_attributes.attribute "derive" type_info.Check_patterns.type_attributes
  with
  | Some attribute -> attribute.payload
  | None -> []

let type_derives_show registry key =
  let base =
    match String.index_opt key '[' with
    | Some index -> String.sub key 0 index
    | None -> key
  in
  match Hashtbl.find_opt registry.Check_registry.types base with
  | Some type_info -> List.mem "show" (derive_payload_of type_info)
  | None -> false

let derived_show_name qualified_name = "pia_show_" ^ mangle qualified_name

(* Per-type render functions for #[derive(show)] records and enums.
   Field/payload rendering recurses into derived functions for
   derived field types and falls back to pia_to_str otherwise, so
   the output format matches the runtime renderer exactly. *)
let emit_derived_show_functions emitter registry =
  let derived_types =
    Hashtbl.fold
      (fun qualified_name type_info accumulated ->
        if
          List.mem "show" (derive_payload_of type_info)
          && (not
                (List.exists
                   (fun (attribute : Ast.attribute) ->
                     attribute.Ast.name = "opaque")
                   type_info.Check_patterns.type_attributes))
          &&
          match type_info.Check_patterns.kind with
          | Check_patterns.RecordType _ | Check_patterns.EnumType _ -> true
        then (qualified_name, type_info) :: accumulated
        else accumulated)
      registry.Check_registry.types []
    |> List.sort (fun (left, _) (right, _) -> compare left right)
  in
  let render_field_expr field_type value_expr =
    match Check_types.prune field_type with
    | Check_types.TNamed (name, _) when type_derives_show registry name ->
        derived_show_name name ^ "(" ^ value_expr ^ ")"
    | _ -> "pia_to_str(" ^ value_expr ^ ")"
  in
  List.iter
    (fun (qualified_name, _) ->
      emitf emitter "PValue %s(PValue a0);" (derived_show_name qualified_name))
    derived_types;
  List.iter
    (fun (qualified_name, type_info) ->
      let fn_name = derived_show_name qualified_name in
      emitf emitter "PIA_WEAK PValue %s(PValue a0) {" fn_name;
      let result = temp emitter "show_result" in
      let short_name = type_info.Check_patterns.type_short_name in
      (match type_info.Check_patterns.kind with
      | Check_patterns.RecordType fields ->
          emitf emitter "PValue %s = pia_str(%s);" result
            (c_string (short_name ^ "("));
          List.iteri
            (fun index field ->
              if index > 0 then
                emitf emitter "%s = pia_add(%s, pia_str(%s));" result result
                  (c_string ", ");
              emitf emitter "%s = pia_add(%s, pia_str(%s));" result result
                (c_string (field.Check_patterns.field_name ^ "="));
              emitf emitter "%s = pia_add(%s, %s);" result result
                (render_field_expr field.Check_patterns.field_type
                   ("pia_field(a0, "
                   ^ c_string field.Check_patterns.field_name
                   ^ ")")))
            fields;
          emitf emitter "%s = pia_add(%s, pia_str(%s));" result result
            (c_string ")");
          emitf emitter "return %s;" result
      | Check_patterns.EnumType cases ->
          List.iter
            (fun case ->
              emitf emitter "if (strcmp(a0.name, %s) == 0) {"
                (c_string case.Check_patterns.enum_case_name);
              if case.Check_patterns.enum_payload = [] then
                emitf emitter "return pia_str(%s);"
                  (c_string case.Check_patterns.enum_case_name)
              else (
                emitf emitter "PValue %s = pia_str(%s);" result
                  (c_string (case.Check_patterns.enum_case_name ^ "("));
                List.iteri
                  (fun index payload_type ->
                    if index > 0 then
                      emitf emitter "%s = pia_add(%s, pia_str(%s));" result
                        result (c_string ", ");
                    emitf emitter "%s = pia_add(%s, %s);" result result
                      (render_field_expr payload_type
                         ("a0.items[" ^ string_of_int index ^ "]")))
                  case.Check_patterns.enum_payload;
                emitf emitter "%s = pia_add(%s, pia_str(%s));" result result
                  (c_string ")");
                emitf emitter "return %s;" result);
              emit emitter "}")
            cases;
          emitf emitter "return pia_to_str(a0);");
      emit emitter "}")
    derived_types

let emit_checked_kind_dispatch emitter registry keys =
  emit_derived_show_functions emitter registry;
  let keys_for kind = checked_kind_keys_for keys kind in
  let emit kind method_name arity body =
    let name = checked_kind_dispatch_name kind method_name in
    emit_checked_dispatch emitter name arity (fun _ -> body) (keys_for kind)
  in
  let ordered method_name operator =
    emit "Ordered" method_name 2
      ("pia_bool(pia_compare(a0, a1) " ^ operator ^ " 0)")
  in
  ordered "less" "<";
  ordered "less_equal" "<=";
  ordered "greater" ">";
  ordered "greater_equal" ">=";
  emit "Eq" "equal" 2 "pia_bool(pia_equal(a0, a1))";
  emit "Eq" "not_equal" 2 "pia_bool(!pia_equal(a0, a1))";
  emit "Num" "add" 2 "pia_add(a0, a1)";
  emit "Num" "subtract" 2 "pia_arith(a0, a1, 2)";
  emit "Num" "multiply" 2 "pia_arith(a0, a1, 3)";
  emit "Num" "divide" 2 "pia_arith(a0, a1, 5)";
  emit "Num" "negate" 1 "pia_neg(a0)";
  emit_checked_dispatch emitter
    (checked_kind_dispatch_name "Show" "to_str")
    1
    (fun key ->
      if type_derives_show registry key then
        derived_show_name
          (match String.index_opt key '[' with
          | Some index -> String.sub key 0 index
          | None -> key)
        ^ "(a0)"
      else "pia_to_str(a0)")
    (keys_for "Show");
  emit "Clone" "clone" 1 "pia_clone(a0)"

let emit_trait_dispatch emitter registry =
  let dispatches =
    Hashtbl.fold
      (fun trait_key trait accumulated ->
        List.fold_left
          (fun accumulated (trait_method : Check_registry.trait_method_info) ->
            let method_impls =
              match
                Hashtbl.find_opt registry.Check_registry.trait_impls trait_key
              with
              | Some impls ->
                  List.filter
                    (fun impl ->
                      impl.Check_registry.impl_method_name
                      = trait_method.trait_method_name)
                    impls
              | None -> []
            in
            let requested_type_args =
              let from_impls =
                List.map
                  (fun impl -> impl.Check_registry.impl_trait_type_args)
                  method_impls
              in
              let from_functions =
                Hashtbl.fold
                  (fun _ func accumulated ->
                    List.filter_map
                      (fun (_, name, type_args) ->
                        if name = trait_key then Some type_args else None)
                      func.Check_registry.func_type_constraint_args
                    @ accumulated)
                  registry.Check_registry.functions []
              in
              (* Expanded dictionary requirements (supertrait closure)
                 are the actual dispatch consumers: a function
                 constrained only by a subtrait still needs the
                 supertrait's dispatch entries. *)
              let from_requirements =
                Hashtbl.fold
                  (fun _ func accumulated ->
                    List.filter_map
                      (fun requirement ->
                        if
                          requirement.Check_registry.dictionary_trait_name
                          = trait_key
                        then Some requirement.dictionary_type_args
                        else None)
                      (Check_traits.trait_dictionary_requirements registry func)
                    @ accumulated)
                  registry.Check_registry.functions []
              in
              ([] :: from_impls) @ from_functions @ from_requirements
            in
            let rendered_requested =
              List.map Check_traits.rendered_type_args requested_type_args
            in
            let rendered_requested =
              List.sort_uniq String.compare rendered_requested
            in
            let rendered_requested =
              if List.mem "" rendered_requested then rendered_requested
              else "" :: rendered_requested
            in
            List.fold_left
              (fun accumulated rendered_args ->
                let type_args =
                  match
                    List.find_opt
                      (fun type_args ->
                        Check_traits.rendered_type_args type_args
                        = rendered_args)
                      requested_type_args
                  with
                  | Some type_args -> type_args
                  | None -> []
                in
                let dispatch_name =
                  Check_traits.trait_dispatch_name ~type_args trait_key
                    trait_method.trait_method_name
                in
                let impls =
                  List.filter
                    (fun impl ->
                      impl.Check_registry.impl_method_name
                      = trait_method.trait_method_name
                      && Check_traits.rendered_type_args
                           impl.Check_registry.impl_trait_type_args
                         = rendered_args)
                    method_impls
                in
                let impls =
                  List.sort
                    (fun left right ->
                      compare
                        (Check_traits.impl_specificity_score left)
                        (Check_traits.impl_specificity_score right))
                    impls
                in
                let competing =
                  impls
                  |> List.map (fun impl -> impl.Check_registry.impl_type_key)
                  |> List.sort_uniq String.compare
                  |> List.length > 1
                in
                let dictionary_enabled =
                  List.exists Check_traits.trait_dictionary_type_has_vars
                    type_args
                  || competing
                in
                let dictionary_impls =
                  if dictionary_enabled then
                    List.map
                      (fun impl ->
                        ( Check_traits.trait_dispatch_name
                            ~type_args:impl.Check_registry.impl_trait_type_args
                            trait_key trait_method.trait_method_name,
                          impl ))
                      method_impls
                  else []
                in
                let method_dict_names =
                  let is_kind cname =
                    List.mem cname Check_traits.known_type_constraints
                  in
                  let has_vars_for param cname =
                    match
                      List.find_opt
                        (fun (p, n, _) -> p = param && n = cname)
                        trait_method.trait_method_type_constraint_args
                    with
                    | Some (_, _, tys) ->
                        List.exists Check_traits.trait_dictionary_type_has_vars
                          tys
                    | None -> false
                  in
                  let user_dicts =
                    List.concat_map
                      (fun (param, constraints) ->
                        List.filter_map
                          (fun cname ->
                            if (not (is_kind cname)) && has_vars_for param cname
                            then Some ()
                            else None)
                          constraints)
                      trait_method.trait_method_type_constraints
                  in
                  let kind_dicts =
                    List.concat_map
                      (fun (_, constraints) ->
                        List.filter_map
                          (fun cname -> if is_kind cname then Some () else None)
                          constraints)
                      trait_method.trait_method_type_constraints
                  in
                  List.mapi
                    (fun index _ -> "pia_method_dict_" ^ string_of_int index)
                    (user_dicts @ kind_dicts)
                in
                ( dispatch_name,
                  List.length trait_method.trait_method_params,
                  impls,
                  dictionary_impls,
                  dictionary_enabled,
                  method_dict_names )
                :: accumulated)
              accumulated rendered_requested)
          accumulated trait.Check_registry.trait_methods)
      registry.Check_registry.traits []
    |> List.sort (fun (left, _, _, _, _, _) (right, _, _, _, _, _) ->
           compare left right)
  in
  List.iter
    (fun ( dispatch_name,
           arity,
           impls,
           dictionary_impls,
           dictionary_enabled,
           method_dict_names ) ->
      let rendered_dispatch_name = mangle dispatch_name in
      let regular_names =
        List.init arity (fun index -> Printf.sprintf "a%d" index)
      in
      let rendered_call_args =
        if method_dict_names = [] then c_args arity
        else String.concat ", " (regular_names @ method_dict_names)
      in
      let dispatch_arg_names =
        regular_names
        @ (if dictionary_enabled then [ "pia_dict_key" ] else [])
        @ method_dict_names
      in
      let rendered_dispatch_params =
        if dispatch_arg_names = [] then "void"
        else
          String.concat ", "
            (List.map (fun name -> "PValue " ^ name) dispatch_arg_names)
      in
      emitf emitter "PValue %s(%s);" rendered_dispatch_name
        rendered_dispatch_params;
      emitf emitter "PIA_WEAK PValue %s(%s) {" rendered_dispatch_name
        rendered_dispatch_params;
      List.iter
        (fun param -> emitf emitter "(void)%s;" param)
        dispatch_arg_names;
      let emit_impl_call impl =
        let call =
          func_name impl.Check_registry.impl_func_name
          ^ "(" ^ rendered_call_args ^ ")"
        in
        match impl.Check_registry.impl_runtime_tag with
        | "P_RECORD" | "P_ENUM" | "P_EXCEPTION" ->
            emitf emitter
              "if (a0.tag == %s && strcmp(a0.name, %s) == 0) return %s;"
              impl.Check_registry.impl_runtime_tag
              (c_string impl.Check_registry.impl_runtime_name)
              call
        | tag ->
            if tag = "" then emitf emitter "return %s;" call
            else emitf emitter "if (a0.tag == %s) return %s;" tag call
      in
      let emit_dictionary_impl_call (concrete_dispatch_name, impl) =
        let call =
          func_name impl.Check_registry.impl_func_name
          ^ "(" ^ rendered_call_args ^ ")"
        in
        (* Competing impls can share a dispatch target name; the
           dictionary key (the selected impl's target key, set at
           dictionary construction) disambiguates them. *)
        emitf emitter
          "if (pia_dictionary_has_target(pia_dict_key, %s) && \
           pia_dictionary_key_is(pia_dict_key, %s)) return %s;"
          (c_string concrete_dispatch_name)
          (c_string impl.Check_registry.impl_type_key)
          call
      in
      (* Competing impls in one dispatch group are selected by the
         dictionary, not by runtime guards (which cannot tell e.g.
         Box[int] from Box[str] apart after erasure). *)
      let competing =
        impls
        |> List.map (fun impl -> impl.Check_registry.impl_type_key)
        |> List.sort_uniq String.compare
        |> List.length > 1
      in
      if not competing then List.iter emit_impl_call impls;
      List.iter emit_dictionary_impl_call dictionary_impls;
      emitf emitter "pia_fail(%s);" (c_string "no checked trait implementation");
      emit emitter "return pia_unit();";
      emit emitter "}")
    dispatches

let emit_function_ptr_wrappers emitter registry =
  let functions =
    Hashtbl.fold
      (fun _ func accumulated -> func :: accumulated)
      registry.Check_registry.functions []
    |> List.filter (fun func -> func.Check_registry.func_extern = None)
    |> List.sort (fun left right ->
           compare left.Check_registry.func_qualified_name
             right.Check_registry.func_qualified_name)
  in
  List.iter
    (fun func ->
      let name = func.Check_registry.func_qualified_name in
      let count = List.length func.func_params in
      let dictionary_count =
        List.length (Check_traits.trait_dictionary_requirements registry func)
      in
      let total_count = count + dictionary_count in
      let wrapper_name = function_pointer_name name in
      emitf emitter "PIA_WEAK PValue %s(PValue *pia_args, void *pia_env) {"
        wrapper_name;
      emit emitter "    (void)pia_env;";
      if total_count = 0 then emit emitter "    (void)pia_args;";
      let arguments =
        List.init total_count (fun index -> Printf.sprintf "pia_args[%d]" index)
      in
      emitf emitter "    return %s(%s);" (func_name name)
        (String.concat ", " arguments);
      emit emitter "}";
      List.iter
        (fun suffix ->
          let clone_name = name ^ "__mono_" ^ suffix in
          if Hashtbl.mem emitter.mono_value_clones clone_name then (
            emitf emitter
              "PIA_WEAK PValue %s(PValue *pia_args, void *pia_env) {"
              (function_pointer_name clone_name);
            emit emitter "    (void)pia_env;";
            if total_count = 0 then emit emitter "    (void)pia_args;";
            emitf emitter "    return %s(%s);" (func_name clone_name)
              (String.concat ", " arguments);
            emit emitter "}"))
        (clone_suffixes_for emitter name))
    functions

module Driver = Cgen_driver.Make (struct
  let emit_block_value_hir ctx statements result =
    Statements.emit_block_value_hir ctx statements result

  let gen_expression ctx expression = gen_expression ctx expression

  let emit_checked_kind_dispatch emitter registry keys =
    emit_checked_kind_dispatch emitter registry keys

  let emit_trait_dispatch emitter registry =
    emit_trait_dispatch emitter registry

  let emit_function_ptr_wrappers emitter registry =
    emit_function_ptr_wrappers emitter registry
end)

let generate = Driver.generate

let write_file path contents =
  let channel = open_out_bin path in
  Fun.protect
    ~finally:(fun () -> close_out_noerr channel)
    (fun () -> output_string channel contents)

let read_file path =
  try
    let channel = open_in_bin path in
    let contents =
      Fun.protect
        ~finally:(fun () -> close_in_noerr channel)
        (fun () -> really_input_string channel (in_channel_length channel))
    in
    Some contents
  with Sys_error _ -> None

let shell_quote = Filename.quote

let find_runtime_dir () =
  let has_runtime dir =
    Sys.file_exists (Filename.concat dir "pia_runtime.c")
    && Sys.file_exists (Filename.concat dir "pia_runtime.h")
  in
  match Sys.getenv_opt "PIA_RUNTIME_DIR" with
  | Some dir when dir <> "" && has_runtime dir -> Some dir
  | _ ->
      let executable_dir = Filename.dirname Sys.executable_name in
      let canonical_executable_dir =
        if Filename.is_relative executable_dir then
          Filename.concat (Sys.getcwd ()) executable_dir
        else executable_dir
      in
      let repo_root =
        Filename.dirname
          (Filename.dirname (Filename.dirname canonical_executable_dir))
      in
      (* SECURITY: the working directory is deliberately NOT searched for
         the C runtime. A checked-out project carrying its own
         runtime/pia_runtime.c must not be able to substitute the TCB
         that every built program links, merely because the victim ran
         `pia build` inside it. The runtime comes from the installed
         compiler location or PIA_RUNTIME_DIR (explicit opt-in). *)
      let candidates =
        [
          Filename.concat repo_root "runtime";
          Filename.concat canonical_executable_dir "runtime";
          Filename.concat (Filename.dirname canonical_executable_dir) "runtime";
          Filename.concat canonical_executable_dir "share/pia/runtime";
          Filename.concat
            (Filename.dirname canonical_executable_dir)
            "share/pia/runtime";
          Filename.concat
            (Filename.dirname canonical_executable_dir)
            "share/pia";
          Filename.concat (Filename.dirname canonical_executable_dir) "include";
          "/usr/local/share/pia/runtime";
          "/usr/share/pia/runtime";
        ]
      in
      List.find_opt has_runtime candidates

let source_map_json entries =
  let entry_json (generated_line, span) =
    Json.Obj
      [
        ("generated_line", Json.Int generated_line);
        ("file", Json.Str span.Span.file);
        ("line", Json.Int span.Span.start_pos.line);
        ("column", Json.Int span.Span.start_pos.column);
        ("end_line", Json.Int span.Span.end_pos.line);
        ("end_column", Json.Int span.Span.end_pos.column);
      ]
  in
  Json.render
    (Json.Obj
       [
         ("version", Json.Int 1);
         ("entries", Json.Arr (List.map entry_json entries));
       ])

(* Runtime-object cache: the five runtime translation units are a pure
   function of their sources and the C compiler, yet every program
   build used to recompile them (dominant cost of test suites). Cache
   the relocatable objects under <cache>/runtime-objects/<sha256>,
   keyed by compiler, runtime dir, cwd (the prefix-map root) and
   every runtime source/header; compile to a unique temp file and
   rename into place. Any failure falls back to compiling the .c
   files directly in the link step, so caching can never change (or
   break) a build -- only skip work whose result is byte-identical.
   PIA_NO_CACHE=1 disables it; --cache-dir is a driver-level
   whole-artifact concern and is not consulted here. *)

let runtime_cache_flag name =
  match Sys.getenv_opt name with
  | Some value ->
      let value = String.lowercase_ascii (String.trim value) in
      value = "1" || value = "true" || value = "yes"
  | None -> false

let runtime_cache_mkdir_p path =
  let rec mkdir_p path =
    if path = "" || path = Filename.current_dir_name then ()
    else if Sys.file_exists path then ()
    else (
      mkdir_p (Filename.dirname path);
      try Unix.mkdir path 0o700 with Sys_error _ -> ())
  in
  mkdir_p path

(* SECURITY: like the whole-artifact cache, there is no
   <cwd>/.pia/cache fallback — a cache directory shipped inside a
   cloned project is attacker-controlled and its objects would be
   linked into every binary built from it. No user cache dir means
   no runtime-object cache (sources compile directly). *)
let runtime_cache_dir () =
  let non_empty = function Some v when v <> "" -> Some v | _ -> None in
  let from_env var = non_empty (Sys.getenv_opt var) in
  match from_env "PIA_CACHE_DIR" with
  | Some dir -> Some dir
  | None -> (
      match from_env "XDG_CACHE_HOME" with
      | Some base -> Some (Filename.concat base "pia")
      | None -> (
          match from_env "HOME" with
          | Some home ->
              Some (Filename.concat (Filename.concat home ".cache") "pia")
          | None -> None))

(* Runtime sources by convention: every pia_runtime*.c file in the
   runtime directory, sorted. Adding a runtime file needs no list
   update in the compiler or scripts. *)
let runtime_source_paths runtime_dir =
  (try Array.to_list (Sys.readdir runtime_dir) with Sys_error _ -> [])
  |> List.filter (fun name ->
         String.starts_with ~prefix:"pia_runtime" name
         && Filename.check_suffix name ".c")
  |> List.sort String.compare
  |> List.map (Filename.concat runtime_dir)

let runtime_object_paths ~c_compiler ~runtime_dir ~runtime_sources =
  if runtime_cache_flag "PIA_NO_CACHE" then None
  else
  match runtime_cache_dir () with
  | None -> None
  | Some cache_base ->
    let headers =
      [
        Filename.concat runtime_dir "pia_runtime.h";
        Filename.concat runtime_dir "pia_runtime_internal.h";
      ]
    in
    let inputs = runtime_sources @ headers in
    let contents =
      List.map
        (fun path -> match read_file path with Some text -> text | None -> "")
        inputs
    in
    if List.exists (fun text -> text = "") contents then None
    else
      let key =
        Sha256.hex
          (String.concat "\n"
             ([ c_compiler; runtime_dir; Sys.getcwd () ]
             @ List.map2
                 (fun path text -> Filename.basename path ^ "\n" ^ text ^ "\n")
                 inputs contents))
      in
      let dir =
        Filename.concat (Filename.concat cache_base "runtime-objects") key
      in
      let dest_of source =
        Filename.concat dir
          (Filename.chop_extension (Filename.basename source) ^ ".o")
      in
      let dests = List.map dest_of runtime_sources in
      (* SECURITY: cached objects are trusted only when a manifest
         written at compile time hashes to the exact object bytes on
         disk. Existence alone (the previous check) let anyone who
         could write the cache dir — or ship a prepared cache —
         substitute a trojaned runtime object into every link. *)
      let manifest_path = Filename.concat dir "manifest.json" in
      let file_content_hash path =
        match read_file path with Some c -> Sha256.hex c | None -> ""
      in
      let manifest_ok =
        match read_file manifest_path with
        | None -> false
        | Some contents ->
            let expected =
              List.filter_map
                (fun line ->
                  match String.split_on_char ' ' (String.trim line) with
                  | [ name; hash ] -> Some (name, hash)
                  | _ -> None)
                (String.split_on_char '\n' contents)
            in
            expected <> []
            && List.for_all
                 (fun dest ->
                   List.assoc_opt (Filename.basename dest) expected
                   = Some (file_content_hash dest))
                 dests
      in
      if manifest_ok then Some dests
      else
        let () = runtime_cache_mkdir_p dir in
        let compile_one source dest =
          let tmp = Filename.temp_file ~temp_dir:dir "runtime-" ".o" in
          let log = tmp ^ ".log" in
          let command =
            String.concat " "
              [
                shell_quote c_compiler;
                "-std=c99";
                "-O2";
                "-Wdate-time";
                shell_quote ("-ffile-prefix-map=" ^ Sys.getcwd () ^ "=.");
                shell_quote ("-ffile-prefix-map=" ^ runtime_dir ^ "=pia-runtime");
                shell_quote ("-frandom-seed=" ^ Filename.basename source);
                "-I" ^ shell_quote runtime_dir;
                "-c";
                shell_quote source;
                "-o";
                shell_quote tmp;
                "2>" ^ shell_quote log;
              ]
          in
          let status = Sys.command command in
          (try Sys.remove log with Sys_error _ -> ());
          if status = 0 then (
            match
              try
                Sys.rename tmp dest;
                true
              with Sys_error _ -> false
            with
            | true -> true
            | false ->
                (try Sys.remove tmp with Sys_error _ -> ());
                false)
          else (
            (try Sys.remove tmp with Sys_error _ -> ());
            false)
        in
        if List.for_all2 compile_one runtime_sources dests then (
          let manifest =
            String.concat ""
              (List.map
                 (fun dest ->
                   Filename.basename dest ^ " " ^ file_content_hash dest
                   ^ "\n")
                 dests)
          in
          (try write_file manifest_path manifest with Sys_error _ -> ());
          Some dests)
        else
          let () =
            List.iter
              (fun dest -> try Sys.remove dest with Sys_error _ -> ())
              dests
          in
          None

let build checked ~output_path ~object_mode ~extra_objects ~debug_hooks =
  let generated_c = output_path ^ ".c" in
  let log_path = output_path ^ ".build.log" in
  let c_source, source_map =
    Driver.generate_with_map checked ~object_mode ~debug_hooks
  in
  (try
     write_file generated_c c_source;
     write_file (generated_c ^ ".map.json") (source_map_json source_map)
   with Sys_error message ->
     Check_error.fail ~code:"E_BUILD"
       ~message:("cannot write generated C: " ^ message)
       ());
  let c_compiler =
    match Sys.getenv_opt "CC" with
    | Some compiler when compiler <> "" -> compiler
    | _ -> "cc"
  in
  let runtime_dir =
    match find_runtime_dir () with
    | Some dir -> dir
    | None ->
        Check_error.fail ~code:"E_BUILD"
          ~message:
            "pia C runtime not found (pia_runtime.c/pia_runtime.h); set \
             PIA_RUNTIME_DIR to the runtime directory"
          ()
  in
  let runtime_sources = runtime_source_paths runtime_dir in
  let extra_objects_text =
    String.concat " " (List.map shell_quote extra_objects)
  in
  (* Reproducible C compilation: strip absolute build paths from any
     __FILE__/debug info the C compiler embeds, warn on __DATE__/__TIME__
     use, and seed internal randomisation from the output basename so
     identical sources produce identical objects across directories.
     scripts/verify.sh pins this with a build-twice-and-compare gate. *)
  let repro_flags =
    String.concat " "
      [
        "-Wdate-time";
        shell_quote ("-ffile-prefix-map=" ^ Sys.getcwd () ^ "=.");
        shell_quote ("-ffile-prefix-map=" ^ runtime_dir ^ "=pia-runtime");
        shell_quote ("-frandom-seed=" ^ Filename.basename output_path);
      ]
  in
  let command =
    let base =
      String.concat " "
        [
          shell_quote c_compiler;
          "-std=c99";
          "-O2";
          (* Symbol table for the runtime backtrace on fatal errors;
             ignored by -c object compiles. *)
          "-rdynamic";
          "-ldl";
          repro_flags;
          "-I" ^ shell_quote runtime_dir;
        ]
    in
    if object_mode then
      String.concat " "
        [
          base;
          "-c";
          shell_quote generated_c;
          "-o";
          shell_quote output_path;
          "2>" ^ shell_quote log_path;
        ]
    else
      let runtime_link =
        match
          runtime_object_paths ~c_compiler ~runtime_dir ~runtime_sources
        with
        | Some objects -> String.concat " " (List.map shell_quote objects)
        | None -> String.concat " " (List.map shell_quote runtime_sources)
      in
      String.concat " "
        [
          base;
          "-o";
          shell_quote output_path;
          shell_quote generated_c;
          runtime_link;
          extra_objects_text;
          "-lm";
          "-pthread";
          "2>" ^ shell_quote log_path;
        ]
  in
  let status = Sys.command command in
  (if status <> 0 then
     let log = match read_file log_path with Some log -> log | None -> "" in
     Check_error.fail ~code:"E_BUILD"
       ~message:("C compiler rejected generated program\n" ^ log)
       ~hints:[ "generated C retained at `" ^ generated_c ^ "`" ]
       ()
   else
     match read_file log_path with
     | Some _ -> ( try Sys.remove log_path with Sys_error _ -> ())
     | None -> ());
  output_path
