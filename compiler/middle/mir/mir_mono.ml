open Mir_types
open Mir_analysis
open Mir_lower
open Mir_optimize
open Mir_ssa
open Mir_dce
open Mir_convert
open Mir_erase

let call_instantiation_key callee arguments =
  let is_builtin =
    match callee.node with
    | Variable name ->
        List.mem name
          [
            "__print";
            "__secure_log";
            "__read_line";
            "__read_all";
            "__eprint";
            "__read_file";
            "__read_file_chunks";
            "__write_file";
            "__file_exists";
            "__is_dir";
            "__list_dir";
            "__make_dir";
            "__remove_path";
            "__rename_path";
            "__append_file";
            "__read_file_bytes";
            "__file_stat";
            "__get_env";
            "__now";
            "__now_monotonic_ms";
            "__sleep_ms";
            "__random_int";
            "__tcp_connect";
            "__tcp_listen";
            "__tcp_accept";
            "__tcp_send";
            "__tcp_recv";
            "__tcp_close";
            "__tcp_local_port";
            "__udp_bind";
            "__udp_send_to";
            "__udp_recv_from";
            "__udp_close";
            "__set_sock_timeout";
            "__poll_readable";
            "__tls_connect";
            "__tls_connect_verified";
            "__tls_send";
            "__tls_recv";
            "__tls_close";
            "__tls_listen";
            "__tls_accept";
            "__sha256";
            "__hmac_sha256";
            "__pbkdf2_sha256";
            "__random_bytes";
            "__chacha20_poly1305_encrypt";
            "__chacha20_poly1305_decrypt";
            "__secret_wrap";
            "__untrusted_wrap";
            "__tenant_wrap";
            "__scoped_wrap";
            "__tenant_id";
            "__tenant_id_text";
            "__has_grant";
            "__secure_eq";
            "__trusted_wrap";
            "__html_escape";
            "__sql_template";
            "__shell_command";
            "__shell_command_with_cwd";
            "__shell_command_with_env";
            "__exec_argv";
            "__run_capture";
            "__try_parse_int";
            "__try_parse_float";
            "__builder_new";
            "__builder_push";
            "__builder_build";
            "__builder_len";
            "__wipe_buffer";
            "__ed25519_public";
            "__ed25519_sign";
            "__ed25519_verify";
            "__x25519_public";
            "__x25519_shared";
            "__argon2id";
            "__sql_exec";
            "__sql_exec_typed";
            "__sql_query";
            "__sql_query_typed";
            "__sha256_new";
            "__sha256_update";
            "__sha256_final";
            "__aead_enc_new";
            "__aead_dec_new";
            "__aead_stream_update";
            "__aead_enc_final";
            "__aead_dec_final";
            "__exec_argv_ex";
            "__exec_argv_capture";
            "__trust_url";
            "__url_trusted_text";
            "__file_path_safe";
            "__file_path_text";
            "len";
            "array_push";
            "to_array";
            "array_to_list";
            "array_reserve";
            "to_char";
            "char_code";
            "char_at";
            "chars";
            "char_lower";
            "char_upper";
            "serialize";
            "deserialize";
            "spawn";
            "block_on";
            "cancel";
            "spawn_value";
            "await";
            "channel";
            "channel_with_capacity";
            "thread_pool";
            "pool_submit";
            "pool_shutdown";
            "send";
            "recv";
            "recv_blocking";
            "close";
            "__ref";
            "__ref_mut";
            "__deref";
            "__set_field";
            "__set_index";
            "__set_deref";
            "pia_iter_items";
            "pia_gc_safepoint";
            "to_str";
            "to_int";
            "to_float";
            "panic";
            "assert";
            "clone";
            "declassify";
          ]
    | _ -> false
  in
  if is_builtin then []
  else
    let from_callee =
      match callee.type_ with
      | None -> []
      | Some type_ -> (
          match Check_types.prune type_ with
          | Check_types.TFunNamed (params, _) ->
              [
                String.concat ","
                  (List.map
                     (fun (_, param_type, _) ->
                       Check_types.type_name (Check_types.prune param_type))
                     params);
              ]
          | Check_types.TFun (params, _) ->
              [
                String.concat ","
                  (List.map
                     (fun param_type ->
                       Check_types.type_name (Check_types.prune param_type))
                     params);
              ]
          | _ -> [])
    in
    match from_callee with
    | _ :: _ -> from_callee
    | [] -> (
        match callee.node with
        | Variable name ->
            let argument_types =
              List.map
                (fun argument ->
                  match argument.value.type_ with
                  | Some type_ ->
                      Some (Check_types.type_name (Check_types.prune type_))
                  | None -> None)
                arguments
            in
            if List.exists Option.is_some argument_types then
              [
                name ^ "("
                ^ String.concat ","
                    (List.map
                       (function Some type_name -> type_name | None -> "_")
                       argument_types)
                ^ ")";
              ]
            else []
        | _ -> [])

let rec monomorphization_keys_expression (expression : mir_expression) =
  let own =
    match expression.node with
    | Call (callee, arguments) | CallIndirect (callee, arguments) ->
        call_instantiation_key callee arguments
    | _ -> []
  in
  own
  @
  match expression.node with
  | Literal _ | Variable _ | Constructor _ | ConstructorValue _ -> []
  | List items | Tuple items | SetLiteral items | ArrayLiteral items ->
      List.concat_map monomorphization_keys_expression items
  | MapLiteral entries ->
      List.concat_map
        (fun (k, v) -> monomorphization_keys_expression k @ monomorphization_keys_expression v)
        entries
  | Call (callee, arguments) | CallIndirect (callee, arguments) ->
      monomorphization_keys_expression callee
      @ List.concat_map
          (fun argument -> monomorphization_keys_expression argument.value)
          arguments
  | Closure closure -> monomorphization_keys_closure closure
  | Field (record, _) -> monomorphization_keys_expression record
  | Binary (_, left, right) ->
      monomorphization_keys_expression left
      @ monomorphization_keys_expression right
  | Unary (_, operand) -> monomorphization_keys_expression operand
  | Conditional (condition, then_value, else_value) ->
      monomorphization_keys_expression condition
      @ monomorphization_keys_expression then_value
      @ monomorphization_keys_expression else_value
  | Match (scrutinee, cases) ->
      monomorphization_keys_expression scrutinee
      @ List.concat_map monomorphization_keys_case cases
  | Raise value -> monomorphization_keys_expression value
  | Try (body, cases) ->
      monomorphization_keys_block body
      @ List.concat_map monomorphization_keys_case cases
  | TryFinally (body, cases, finalizer) ->
      monomorphization_keys_block body
      @ List.concat_map monomorphization_keys_case cases
      @ monomorphization_keys_block finalizer
  | FString parts ->
      List.concat_map
        (fun part ->
          match part with
          | FLiteral _ -> []
          | FExpression expression ->
              monomorphization_keys_expression expression)
        parts
  | Index (collection, index) ->
      monomorphization_keys_expression collection
      @ monomorphization_keys_expression index

and monomorphization_keys_case (case : mir_case) =
  (match case.guard with
  | None -> []
  | Some guard -> monomorphization_keys_expression guard)
  @ monomorphization_keys_block case.body

and monomorphization_keys_closure (closure : mir_closure_decl) =
  List.concat_map
    (fun (_, _, default) ->
      match default with
      | None -> []
      | Some expression -> monomorphization_keys_expression expression)
    closure.closure_params
  @ monomorphization_keys_block closure.closure_body

and monomorphization_keys_statement = function
  | Expr expression -> monomorphization_keys_expression expression
  | Let let_decl -> monomorphization_keys_expression let_decl.let_value
  | Assign (_, value, _)
  | FieldAssign (_, _, value, _)
  | NestedFieldAssign (_, _, value, _)
  | Return (Some value, _) ->
      monomorphization_keys_expression value
  | Return (None, _) -> []
  | IndexAssign (_, index, value, _) ->
      monomorphization_keys_expression index
      @ monomorphization_keys_expression value
  | If if_stmt -> (
      monomorphization_keys_expression if_stmt.condition
      @ monomorphization_keys_block if_stmt.then_body
      @ List.concat_map
          (fun (condition, body) ->
            monomorphization_keys_expression condition
            @ monomorphization_keys_block body)
          if_stmt.elifs
      @
      match if_stmt.else_body with
      | None -> []
      | Some body -> monomorphization_keys_block body)
  | While (condition, body, _) ->
      monomorphization_keys_expression condition
      @ monomorphization_keys_block body
  | For (_, collection, body, _) ->
      monomorphization_keys_expression collection
      @ monomorphization_keys_block body
  | Phi _ -> []
  | With (_, body, _) | Borrow (_, _, _, body, _) | SpawnScope (body, _)
  | Errdefer body ->
      monomorphization_keys_block body
  | Break | Continue -> []
  | Select (cases, _) ->
      List.concat_map
        (fun (case : mir_select_case) ->
          (match case.select_expr with
          | Some expr -> monomorphization_keys_expression expr
          | None -> [])
          @ monomorphization_keys_block case.select_body)
        cases

and monomorphization_keys_block statements =
  List.concat_map monomorphization_keys_statement statements

let monomorphization_keys statements =
  List.sort_uniq String.compare (monomorphization_keys_block statements)

type call_instantiation = {
  callee : string;
  argument_types : Check_types.ty list;
}

let rec ty_has_var ty =
  match Check_types.prune ty with
  | Check_types.TVar _ -> true
  | Check_types.TList element -> ty_has_var element
  | Check_types.TTuple elements -> List.exists ty_has_var elements
  | Check_types.TOption element -> ty_has_var element
  | Check_types.TResult (left, right) -> ty_has_var left || ty_has_var right
  | Check_types.TNamed (_, args) -> List.exists ty_has_var args
  | Check_types.TFun (params, return_type) ->
      List.exists ty_has_var params || ty_has_var return_type
  | Check_types.TFunNamed (params, return_type) ->
      List.exists (fun (_, param_type, _) -> ty_has_var param_type) params
      || ty_has_var return_type
  | Check_types.TFunGeneric generic ->
      List.exists
        (fun (_, param_type, _) -> ty_has_var param_type)
        generic.generic_named_params
      || List.exists
           (fun (_, _, tys) -> List.exists ty_has_var tys)
           generic.generic_constraint_args
      || ty_has_var generic.generic_return
  | Check_types.TUnit | Check_types.TBool | Check_types.TInt
  | Check_types.TFloat | Check_types.TStr | Check_types.TBytes
  | Check_types.TError ->
      false

let function_value_params expression =
  match expression.type_ with
  | None -> None
  | Some type_ -> (
      match Check_types.prune type_ with
      | Check_types.TFunNamed (params, _) ->
          let param_types =
            List.map (fun (_, param_type, _) -> param_type) params
          in
          if List.exists ty_has_var param_types then None else Some param_types
      | Check_types.TFun (params, _) ->
          if List.exists ty_has_var params then None else Some params
      | _ -> None)

let rec call_instantiations_expression (expression : mir_expression) =
  let own =
    match expression.node with
    | Variable name -> (
        match function_value_params expression with
        | Some param_types when param_types <> [] ->
            [ { callee = name; argument_types = param_types } ]
        | _ -> [])
    | Call (callee, arguments) -> (
        match callee.node with
        | Variable name -> (
            let rec collect = function
              | [] -> Some []
              | argument :: rest -> (
                  match argument.value.type_ with
                  | None -> None
                  | Some type_ ->
                      Option.map (fun types -> type_ :: types) (collect rest))
            in
            match collect arguments with
            | Some types when types <> [] ->
                [ { callee = name; argument_types = types } ]
            | _ -> [])
        | _ -> [])
    | _ -> []
  in
  own
  @
  match expression.node with
  | Literal _ | Variable _ | Constructor _ | ConstructorValue _ -> []
  | List items | Tuple items | SetLiteral items | ArrayLiteral items ->
      List.concat_map call_instantiations_expression items
  | MapLiteral entries ->
      List.concat_map
        (fun (k, v) -> call_instantiations_expression k @ call_instantiations_expression v)
        entries
  | Call (callee, arguments) | CallIndirect (callee, arguments) ->
      call_instantiations_expression callee
      @ List.concat_map
          (fun argument -> call_instantiations_expression argument.value)
          arguments
  | Closure closure -> call_instantiations_closure closure
  | Field (record, _) -> call_instantiations_expression record
  | Binary (_, left, right) ->
      call_instantiations_expression left @ call_instantiations_expression right
  | Unary (_, operand) -> call_instantiations_expression operand
  | Conditional (condition, then_value, else_value) ->
      call_instantiations_expression condition
      @ call_instantiations_expression then_value
      @ call_instantiations_expression else_value
  | Match (scrutinee, cases) ->
      call_instantiations_expression scrutinee
      @ List.concat_map call_instantiations_case cases
  | Raise value -> call_instantiations_expression value
  | Try (body, cases) ->
      call_instantiations_block body
      @ List.concat_map call_instantiations_case cases
  | TryFinally (body, cases, finalizer) ->
      call_instantiations_block body
      @ List.concat_map call_instantiations_case cases
      @ call_instantiations_block finalizer
  | FString parts ->
      List.concat_map
        (fun part ->
          match part with
          | FLiteral _ -> []
          | FExpression expression -> call_instantiations_expression expression)
        parts
  | Index (collection, index) ->
      call_instantiations_expression collection
      @ call_instantiations_expression index

and call_instantiations_case (case : mir_case) =
  (match case.guard with
  | None -> []
  | Some guard -> call_instantiations_expression guard)
  @ call_instantiations_block case.body

and call_instantiations_closure (closure : mir_closure_decl) =
  List.concat_map
    (fun (_, _, default) ->
      match default with
      | None -> []
      | Some expression -> call_instantiations_expression expression)
    closure.closure_params
  @ call_instantiations_block closure.closure_body

and call_instantiations_statement = function
  | Expr expression -> call_instantiations_expression expression
  | Let let_decl -> call_instantiations_expression let_decl.let_value
  | Assign (_, value, _)
  | FieldAssign (_, _, value, _)
  | NestedFieldAssign (_, _, value, _) ->
      call_instantiations_expression value
  | IndexAssign (_, index, value, _) ->
      call_instantiations_expression index
      @ call_instantiations_expression value
  | Return (value, _) -> (
      match value with
      | None -> []
      | Some value -> call_instantiations_expression value)
  | If if_stmt -> (
      call_instantiations_expression if_stmt.condition
      @ call_instantiations_block if_stmt.then_body
      @ List.concat_map
          (fun (condition, body) ->
            call_instantiations_expression condition
            @ call_instantiations_block body)
          if_stmt.elifs
      @
      match if_stmt.else_body with
      | None -> []
      | Some body -> call_instantiations_block body)
  | While (condition, body, _) ->
      call_instantiations_expression condition @ call_instantiations_block body
  | For (_, collection, body, _) ->
      call_instantiations_expression collection @ call_instantiations_block body
  | Phi _ -> []
  | With (_, body, _) | Borrow (_, _, _, body, _) | SpawnScope (body, _)
  | Errdefer body ->
      call_instantiations_block body
  | Break | Continue -> []
  | Select (cases, _) ->
      List.concat_map
        (fun (case : mir_select_case) ->
          (match case.select_expr with
          | Some expr -> call_instantiations_expression expr
          | None -> [])
          @ call_instantiations_block case.select_body)
        cases

and call_instantiations_block statements =
  List.concat_map call_instantiations_statement statements

let call_instantiations statements =
  let key_of inst =
    inst.callee ^ "("
    ^ String.concat ","
        (List.map
           (fun type_ -> Check_types.type_name (Check_types.prune type_))
           inst.argument_types)
    ^ ")"
  in
  let seen = Hashtbl.create 16 in
  List.filter
    (fun inst ->
      let key = key_of inst in
      if Hashtbl.mem seen key then false
      else (
        Hashtbl.add seen key ();
        true))
    (call_instantiations_block statements)
  |> List.sort (fun left right -> String.compare (key_of left) (key_of right))

let rec value_instantiations_expression as_value (expression : mir_expression) =
  let own =
    match expression.node with
    | Variable name when as_value -> (
        match function_value_params expression with
        | Some param_types when param_types <> [] ->
            [ { callee = name; argument_types = param_types } ]
        | _ -> [])
    | _ -> []
  in
  own
  @
  match expression.node with
  | Literal _ | Variable _ | Constructor _ | ConstructorValue _ -> []
  | List items | Tuple items | SetLiteral items | ArrayLiteral items ->
      List.concat_map (value_instantiations_expression true) items
  | MapLiteral entries ->
      List.concat_map
        (fun (k, v) -> (value_instantiations_expression true) k @ (value_instantiations_expression true) v)
        entries
  | Call (callee, arguments) ->
      value_instantiations_expression false callee
      @ List.concat_map
          (fun argument -> value_instantiations_expression true argument.value)
          arguments
  | CallIndirect (callee, arguments) ->
      value_instantiations_expression true callee
      @ List.concat_map
          (fun argument -> value_instantiations_expression true argument.value)
          arguments
  | Closure closure -> value_instantiations_closure closure
  | Field (record, _) -> value_instantiations_expression true record
  | Binary (_, left, right) ->
      value_instantiations_expression true left
      @ value_instantiations_expression true right
  | Unary (_, operand) -> value_instantiations_expression true operand
  | Conditional (condition, then_value, else_value) ->
      value_instantiations_expression true condition
      @ value_instantiations_expression true then_value
      @ value_instantiations_expression true else_value
  | Match (scrutinee, cases) ->
      value_instantiations_expression true scrutinee
      @ List.concat_map value_instantiations_case cases
  | Raise value -> value_instantiations_expression true value
  | Try (body, cases) ->
      value_instantiations_block body
      @ List.concat_map value_instantiations_case cases
  | TryFinally (body, cases, finalizer) ->
      value_instantiations_block body
      @ List.concat_map value_instantiations_case cases
      @ value_instantiations_block finalizer
  | FString parts ->
      List.concat_map
        (fun part ->
          match part with
          | FLiteral _ -> []
          | FExpression expression ->
              value_instantiations_expression true expression)
        parts
  | Index (collection, index) ->
      value_instantiations_expression true collection
      @ value_instantiations_expression true index

and value_instantiations_case (case : mir_case) =
  (match case.guard with
  | None -> []
  | Some guard -> value_instantiations_expression true guard)
  @ value_instantiations_block case.body

and value_instantiations_closure (closure : mir_closure_decl) =
  List.concat_map
    (fun (_, _, default) ->
      match default with
      | None -> []
      | Some expression -> value_instantiations_expression true expression)
    closure.closure_params
  @ value_instantiations_block closure.closure_body

and value_instantiations_statement = function
  | Expr expression -> value_instantiations_expression true expression
  | Let let_decl -> value_instantiations_expression true let_decl.let_value
  | Assign (_, value, _)
  | FieldAssign (_, _, value, _)
  | NestedFieldAssign (_, _, value, _) ->
      value_instantiations_expression true value
  | IndexAssign (_, index, value, _) ->
      value_instantiations_expression true index
      @ value_instantiations_expression true value
  | Return (value, _) -> (
      match value with
      | None -> []
      | Some value -> value_instantiations_expression true value)
  | If if_stmt -> (
      value_instantiations_expression true if_stmt.condition
      @ value_instantiations_block if_stmt.then_body
      @ List.concat_map
          (fun (condition, body) ->
            value_instantiations_expression true condition
            @ value_instantiations_block body)
          if_stmt.elifs
      @
      match if_stmt.else_body with
      | None -> []
      | Some body -> value_instantiations_block body)
  | While (condition, body, _) ->
      value_instantiations_expression true condition
      @ value_instantiations_block body
  | For (_, collection, body, _) ->
      value_instantiations_expression true collection
      @ value_instantiations_block body
  | Phi _ -> []
  | With (_, body, _) | Borrow (_, _, _, body, _) | SpawnScope (body, _)
  | Errdefer body ->
      value_instantiations_block body
  | Break | Continue -> []
  | Select (cases, _) ->
      List.concat_map
        (fun (case : mir_select_case) ->
          (match case.select_expr with
          | Some expr -> (value_instantiations_expression true) expr
          | None -> [])
          @ value_instantiations_block case.select_body)
        cases

and value_instantiations_block statements =
  List.concat_map value_instantiations_statement statements

let function_value_instantiations statements =
  let key_of inst =
    inst.callee ^ "("
    ^ String.concat ","
        (List.map
           (fun type_ -> Check_types.type_name (Check_types.prune type_))
           inst.argument_types)
    ^ ")"
  in
  let seen = Hashtbl.create 16 in
  List.filter
    (fun inst ->
      let key = key_of inst in
      if Hashtbl.mem seen key then false
      else (
        Hashtbl.add seen key ();
        true))
    (value_instantiations_block statements)
  |> List.sort (fun left right -> String.compare (key_of left) (key_of right))

let rec rewrite_mir_expression callback (expression : mir_expression) :
    mir_expression =
  { expression with node = rewrite_mir_node callback expression.node }

and rewrite_mir_node callback = function
  | (Literal _ | Variable _ | Constructor _ | ConstructorValue _) as node ->
      node
  | List items -> List (List.map (rewrite_mir_expression callback) items)
  | MapLiteral entries ->
      MapLiteral
        (List.map
           (fun (k, v) ->
             ( rewrite_mir_expression callback k,
               rewrite_mir_expression callback v ))
           entries)
  | SetLiteral items ->
      SetLiteral (List.map (rewrite_mir_expression callback) items)
  | ArrayLiteral items ->
      ArrayLiteral (List.map (rewrite_mir_expression callback) items)
  | Tuple items -> Tuple (List.map (rewrite_mir_expression callback) items)
  | Call (callee, arguments) -> (
      let rewritten_arguments =
        List.map (rewrite_mir_argument callback) arguments
      in
      let replacement =
        match callee.node with
        | Variable name -> (
            let rec collect = function
              | [] -> Some []
              | argument :: rest -> (
                  match argument.value.type_ with
                  | None -> None
                  | Some type_ ->
                      Option.map (fun types -> type_ :: types) (collect rest))
            in
            match collect arguments with
            | Some types when types <> [] -> callback name types
            | _ -> None)
        | _ -> None
      in
      match replacement with
      | Some new_name ->
          Call ({ callee with node = Variable new_name }, rewritten_arguments)
      | None ->
          Call (rewrite_mir_expression callback callee, rewritten_arguments))
  | CallIndirect (callee, arguments) ->
      CallIndirect
        ( rewrite_mir_expression callback callee,
          List.map (rewrite_mir_argument callback) arguments )
  | Closure closure -> Closure (rewrite_mir_closure callback closure)
  | Field (record, field) ->
      Field (rewrite_mir_expression callback record, field)
  | Binary (operator, left, right) ->
      Binary
        ( operator,
          rewrite_mir_expression callback left,
          rewrite_mir_expression callback right )
  | Unary (operator, operand) ->
      Unary (operator, rewrite_mir_expression callback operand)
  | Conditional (condition, then_value, else_value) ->
      Conditional
        ( rewrite_mir_expression callback condition,
          rewrite_mir_expression callback then_value,
          rewrite_mir_expression callback else_value )
  | Match (scrutinee, cases) ->
      Match
        ( rewrite_mir_expression callback scrutinee,
          List.map (rewrite_mir_case callback) cases )
  | Raise value -> Raise (rewrite_mir_expression callback value)
  | Try (body, cases) ->
      Try
        ( rewrite_mir_block callback body,
          List.map (rewrite_mir_case callback) cases )
  | TryFinally (body, cases, finalizer) ->
      TryFinally
        ( rewrite_mir_block callback body,
          List.map (rewrite_mir_case callback) cases,
          rewrite_mir_block callback finalizer )
  | FString parts ->
      FString (List.map (rewrite_mir_fstring_part callback) parts)
  | Index (collection, index) ->
      Index
        ( rewrite_mir_expression callback collection,
          rewrite_mir_expression callback index )

and rewrite_mir_argument callback (argument : mir_argument) : mir_argument =
  { argument with value = rewrite_mir_expression callback argument.value }

and rewrite_mir_fstring_part callback = function
  | FLiteral value -> FLiteral value
  | FExpression expression ->
      FExpression (rewrite_mir_expression callback expression)

and rewrite_mir_case callback (case : mir_case) : mir_case =
  {
    case with
    guard = Option.map (rewrite_mir_expression callback) case.guard;
    body = rewrite_mir_block callback case.body;
  }

and rewrite_mir_closure callback (closure : mir_closure_decl) : mir_closure_decl
    =
  {
    closure with
    closure_params =
      List.map
        (fun (name, type_, default) ->
          (name, type_, Option.map (rewrite_mir_expression callback) default))
        closure.closure_params;
    closure_body = rewrite_mir_block callback closure.closure_body;
  }

and rewrite_mir_statement callback = function
  | Expr expression -> Expr (rewrite_mir_expression callback expression)
  | Let let_decl ->
      Let
        {
          let_decl with
          let_value = rewrite_mir_expression callback let_decl.let_value;
        }
  | Assign (name, value, span) ->
      Assign (name, rewrite_mir_expression callback value, span)
  | FieldAssign (name, field, value, span) ->
      FieldAssign (name, field, rewrite_mir_expression callback value, span)
  | NestedFieldAssign (name, field_path, value, span) ->
      NestedFieldAssign
        (name, field_path, rewrite_mir_expression callback value, span)
  | IndexAssign (name, index, value, span) ->
      IndexAssign
        ( name,
          rewrite_mir_expression callback index,
          rewrite_mir_expression callback value,
          span )
  | Return (value, span) ->
      Return (Option.map (rewrite_mir_expression callback) value, span)
  | If if_stmt ->
      If
        {
          if_stmt with
          condition = rewrite_mir_expression callback if_stmt.condition;
          then_body = rewrite_mir_block callback if_stmt.then_body;
          elifs =
            List.map
              (fun (condition, body) ->
                ( rewrite_mir_expression callback condition,
                  rewrite_mir_block callback body ))
              if_stmt.elifs;
          else_body = Option.map (rewrite_mir_block callback) if_stmt.else_body;
        }
  | While (condition, body, span) ->
      While
        ( rewrite_mir_expression callback condition,
          rewrite_mir_block callback body,
          span )
  | For (name, collection, body, span) ->
      For
        ( name,
          rewrite_mir_expression callback collection,
          rewrite_mir_block callback body,
          span )
  | With (capabilities, body, span) ->
      With (capabilities, rewrite_mir_block callback body, span)
  | Borrow (name, mutable_, region, body, span) ->
      Borrow (name, mutable_, region, rewrite_mir_block callback body, span)
  | SpawnScope (body, span) ->
      SpawnScope (rewrite_mir_block callback body, span)
  | Select (cases, span) ->
      Select
        ( List.map
            (fun (case : mir_select_case) ->
              {
                case with
                select_expr =
                  Option.map
                    (rewrite_mir_expression callback)
                    case.select_expr;
                select_body = rewrite_mir_block callback case.select_body;
              })
            cases,
          span )
  | Phi phi -> Phi phi
  | Errdefer body -> Errdefer (rewrite_mir_block callback body)
  | Break -> Break
  | Continue -> Continue

and rewrite_mir_block callback statements =
  List.map (rewrite_mir_statement callback) statements

let rewrite_calls callback statements = rewrite_mir_block callback statements

let rewrite_expression callback expression =
  rewrite_mir_expression callback expression

let rewrite_statement callback statement =
  rewrite_mir_statement callback statement

let rec rewrite_value_expression callback (expression : mir_expression) :
    mir_expression =
  match expression.node with
  | Variable name -> (
      match function_value_params expression with
      | Some param_types -> (
          match callback name param_types with
          | Some new_name -> { expression with node = Variable new_name }
          | None -> expression)
      | None -> expression)
  | _ -> { expression with node = rewrite_value_node callback expression.node }

and rewrite_value_node callback = function
  | (Literal _ | Variable _ | Constructor _ | ConstructorValue _) as node ->
      node
  | List items -> List (List.map (rewrite_value_expression callback) items)
  | MapLiteral entries ->
      MapLiteral
        (List.map
           (fun (k, v) ->
             ( rewrite_value_expression callback k,
               rewrite_value_expression callback v ))
           entries)
  | SetLiteral items ->
      SetLiteral (List.map (rewrite_value_expression callback) items)
  | ArrayLiteral items ->
      ArrayLiteral (List.map (rewrite_value_expression callback) items)
  | Tuple items -> Tuple (List.map (rewrite_value_expression callback) items)
  | Call (callee, arguments) ->
      let callee =
        match callee.node with
        | Variable _ -> callee
        | _ -> rewrite_value_expression callback callee
      in
      Call (callee, List.map (rewrite_value_argument callback) arguments)
  | CallIndirect (callee, arguments) ->
      CallIndirect
        ( rewrite_value_expression callback callee,
          List.map (rewrite_value_argument callback) arguments )
  | Closure closure -> Closure (rewrite_value_closure callback closure)
  | Field (record, field) ->
      Field (rewrite_value_expression callback record, field)
  | Binary (operator, left, right) ->
      Binary
        ( operator,
          rewrite_value_expression callback left,
          rewrite_value_expression callback right )
  | Unary (operator, operand) ->
      Unary (operator, rewrite_value_expression callback operand)
  | Conditional (condition, then_value, else_value) ->
      Conditional
        ( rewrite_value_expression callback condition,
          rewrite_value_expression callback then_value,
          rewrite_value_expression callback else_value )
  | Match (scrutinee, cases) ->
      Match
        ( rewrite_value_expression callback scrutinee,
          List.map (rewrite_value_case callback) cases )
  | Raise value -> Raise (rewrite_value_expression callback value)
  | Try (body, cases) ->
      Try
        ( rewrite_value_block callback body,
          List.map (rewrite_value_case callback) cases )
  | TryFinally (body, cases, finalizer) ->
      TryFinally
        ( rewrite_value_block callback body,
          List.map (rewrite_value_case callback) cases,
          rewrite_value_block callback finalizer )
  | FString parts ->
      FString (List.map (rewrite_value_fstring_part callback) parts)
  | Index (collection, index) ->
      Index
        ( rewrite_value_expression callback collection,
          rewrite_value_expression callback index )

and rewrite_value_argument callback (argument : mir_argument) : mir_argument =
  { argument with value = rewrite_value_expression callback argument.value }

and rewrite_value_fstring_part callback = function
  | FLiteral value -> FLiteral value
  | FExpression expression ->
      FExpression (rewrite_value_expression callback expression)

and rewrite_value_case callback (case : mir_case) : mir_case =
  {
    case with
    guard = Option.map (rewrite_value_expression callback) case.guard;
    body = rewrite_value_block callback case.body;
  }

and rewrite_value_closure callback (closure : mir_closure_decl) :
    mir_closure_decl =
  {
    closure with
    closure_params =
      List.map
        (fun (name, type_, default) ->
          (name, type_, Option.map (rewrite_value_expression callback) default))
        closure.closure_params;
    closure_body = rewrite_value_block callback closure.closure_body;
  }

and rewrite_value_statement callback = function
  | Expr expression -> Expr (rewrite_value_expression callback expression)
  | Let let_decl ->
      Let
        {
          let_decl with
          let_value = rewrite_value_expression callback let_decl.let_value;
        }
  | Assign (name, value, span) ->
      Assign (name, rewrite_value_expression callback value, span)
  | FieldAssign (name, field, value, span) ->
      FieldAssign (name, field, rewrite_value_expression callback value, span)
  | NestedFieldAssign (name, field_path, value, span) ->
      NestedFieldAssign
        (name, field_path, rewrite_value_expression callback value, span)
  | IndexAssign (name, index, value, span) ->
      IndexAssign
        ( name,
          rewrite_value_expression callback index,
          rewrite_value_expression callback value,
          span )
  | Return (value, span) ->
      Return (Option.map (rewrite_value_expression callback) value, span)
  | If if_stmt ->
      If
        {
          if_stmt with
          condition = rewrite_value_expression callback if_stmt.condition;
          then_body = rewrite_value_block callback if_stmt.then_body;
          elifs =
            List.map
              (fun (condition, body) ->
                ( rewrite_value_expression callback condition,
                  rewrite_value_block callback body ))
              if_stmt.elifs;
          else_body =
            Option.map (rewrite_value_block callback) if_stmt.else_body;
        }
  | While (condition, body, span) ->
      While
        ( rewrite_value_expression callback condition,
          rewrite_value_block callback body,
          span )
  | For (name, collection, body, span) ->
      For
        ( name,
          rewrite_value_expression callback collection,
          rewrite_value_block callback body,
          span )
  | With (capabilities, body, span) ->
      With (capabilities, rewrite_value_block callback body, span)
  | Borrow (name, mutable_, region, body, span) ->
      Borrow (name, mutable_, region, rewrite_value_block callback body, span)
  | SpawnScope (body, span) ->
      SpawnScope (rewrite_value_block callback body, span)
  | Select (cases, span) ->
      Select
        ( List.map
            (fun (case : mir_select_case) ->
              {
                case with
                select_expr =
                  Option.map
                    (rewrite_value_expression callback)
                    case.select_expr;
                select_body = rewrite_value_block callback case.select_body;
              })
            cases,
          span )
  | Phi phi -> Phi phi
  | Errdefer body -> Errdefer (rewrite_value_block callback body)
  | Break -> Break
  | Continue -> Continue

and rewrite_value_block callback statements =
  List.map (rewrite_value_statement callback) statements

let rewrite_function_values callback statements =
  rewrite_value_block callback statements

let rewrite_function_value_expression callback expression =
  rewrite_value_expression callback expression

let rewrite_function_value_statement callback statement =
  rewrite_value_statement callback statement

type aliased_mode =
  | Collect_aliases of (string * Check_types.ty list) list ref
  | Rewrite_aliases of (string * string) list

let rec aliased_traverse_expression mode env expression =
  (match mode with
   | Collect_aliases found -> (
       match expression.node with
       | Variable name -> (
           match function_value_params expression with
           | Some param_types when param_types <> [] ->
               let source =
                 Option.value ~default:name (List.assoc_opt name env)
               in
               let entry = (source, param_types) in
               if not (List.mem entry !found) then found := entry :: !found
           | _ -> ())
       | _ -> ())
   | Rewrite_aliases _ -> ());
  { expression with node = aliased_traverse_node mode env expression.node }

and aliased_traverse_node mode env = function
  | (Literal _ | Variable _ | Constructor _ | ConstructorValue _) as node ->
      node
  | List items ->
      List
        (List.map (aliased_traverse_expression mode env) items)
  | MapLiteral entries ->
      MapLiteral
        (List.map
           (fun (k, v) ->
             ( aliased_traverse_expression mode env k,
               aliased_traverse_expression mode env v ))
           entries)
  | SetLiteral items ->
      SetLiteral (List.map (aliased_traverse_expression mode env) items)
  | ArrayLiteral items ->
      ArrayLiteral (List.map (aliased_traverse_expression mode env) items)
  | Tuple items ->
      Tuple
        (List.map (aliased_traverse_expression mode env) items)
  | Call (callee, arguments) ->
      Call
        ( aliased_traverse_expression mode env callee,
          List.map (aliased_traverse_argument mode env) arguments )
  | CallIndirect (callee, arguments) ->
      CallIndirect
        ( aliased_traverse_expression mode env callee,
          List.map (aliased_traverse_argument mode env) arguments )
  | Closure closure -> Closure (aliased_traverse_closure mode env closure)
  | Field (record, field) ->
      Field (aliased_traverse_expression mode env record, field)
  | Binary (operator, left, right) ->
      Binary
        ( operator,
          aliased_traverse_expression mode env left,
          aliased_traverse_expression mode env right )
  | Unary (operator, operand) ->
      Unary (operator, aliased_traverse_expression mode env operand)
  | Conditional (condition, then_value, else_value) ->
      Conditional
        ( aliased_traverse_expression mode env condition,
          aliased_traverse_expression mode env then_value,
          aliased_traverse_expression mode env else_value )
  | Match (scrutinee, cases) ->
      Match
        ( aliased_traverse_expression mode env scrutinee,
          List.map (aliased_traverse_case mode env) cases )
  | Raise value -> Raise (aliased_traverse_expression mode env value)
  | Try (body, cases) ->
      Try
        ( aliased_traverse_block mode env body,
          List.map (aliased_traverse_case mode env) cases )
  | TryFinally (body, cases, finalizer) ->
      TryFinally
        ( aliased_traverse_block mode env body,
          List.map (aliased_traverse_case mode env) cases,
          aliased_traverse_block mode env finalizer )
  | FString parts ->
      FString (List.map (aliased_traverse_fstring_part mode env) parts)
  | Index (collection, index) ->
      Index
        ( aliased_traverse_expression mode env collection,
          aliased_traverse_expression mode env index )

and aliased_traverse_argument mode env argument =
  {
    argument with
    value = aliased_traverse_expression mode env argument.value;
  }

and aliased_traverse_fstring_part mode env = function
  | FLiteral value -> FLiteral value
  | FExpression expression ->
      FExpression (aliased_traverse_expression mode env expression)

and aliased_traverse_case mode env case =
  let env =
    List.fold_left
      (fun env name -> List.remove_assoc name env)
      env (pattern_bound_names case.pattern)
  in
  {
    case with
    guard =
      Option.map (aliased_traverse_expression mode env) case.guard;
    body = aliased_traverse_block mode env case.body;
  }

and aliased_traverse_closure mode env closure =
  let body_env =
    List.fold_left
      (fun env (name, _, _) -> List.remove_assoc name env)
      env closure.closure_params
  in
  {
    closure with
    closure_params =
      List.map
        (fun (name, type_, default) ->
          ( name,
            type_,
            Option.map (aliased_traverse_expression mode env) default ))
        closure.closure_params;
    closure_body = aliased_traverse_block mode body_env closure.closure_body;
  }

and aliased_traverse_statement mode env = function
  | Expr expression ->
      (Expr (aliased_traverse_expression mode env expression), env)
  | Let let_decl ->
      let value =
        aliased_traverse_expression mode env let_decl.let_value
      in
      let value =
        match mode with
        | Rewrite_aliases clones -> (
            match let_decl.let_value.node with
            | Variable source -> (
                match List.assoc_opt source clones with
                | Some clone_name ->
                    { value with node = Variable clone_name }
                | None -> value)
            | _ -> value)
        | Collect_aliases _ -> value
      in
      let env =
        match let_decl.let_value.node with
        | Variable source ->
            let resolved =
              Option.value ~default:source (List.assoc_opt source env)
            in
            (let_decl.let_name, resolved)
            :: List.remove_assoc let_decl.let_name env
        | _ -> List.remove_assoc let_decl.let_name env
      in
      (Let { let_decl with let_value = value }, env)
  | Assign (name, value, span) ->
      ( Assign (name, aliased_traverse_expression mode env value, span),
        List.remove_assoc name env )
  | FieldAssign (name, field, value, span) ->
      ( FieldAssign
          (name, field, aliased_traverse_expression mode env value, span),
        env )
  | NestedFieldAssign (name, field_path, value, span) ->
      ( NestedFieldAssign
          ( name,
            field_path,
            aliased_traverse_expression mode env value,
            span ),
        env )
  | IndexAssign (name, index, value, span) ->
      ( IndexAssign
          ( name,
            aliased_traverse_expression mode env index,
            aliased_traverse_expression mode env value,
            span ),
        env )
  | Return (value, span) ->
      ( Return
          (Option.map (aliased_traverse_expression mode env) value, span),
        env )
  | If if_stmt ->
      ( If
          {
            if_stmt with
            condition = aliased_traverse_expression mode env if_stmt.condition;
            then_body = aliased_traverse_block mode env if_stmt.then_body;
            elifs =
              List.map
                (fun (condition, body) ->
                  ( aliased_traverse_expression mode env condition,
                    aliased_traverse_block mode env body ))
                if_stmt.elifs;
            else_body =
              Option.map
                (aliased_traverse_block mode env)
                if_stmt.else_body;
          },
        env )
  | While (condition, body, span) ->
      ( While
          ( aliased_traverse_expression mode env condition,
            aliased_traverse_block mode env body,
            span ),
        env )
  | For (name, collection, body, span) ->
      ( For
          ( name,
            aliased_traverse_expression mode env collection,
            aliased_traverse_block mode
              (List.remove_assoc name env)
              body,
            span ),
        env )
  | With (capabilities, body, span) ->
      ( With
          ( capabilities,
            aliased_traverse_block mode env body,
            span ),
        env )
  | Borrow (name, mutable_, region, body, span) ->
      ( Borrow (name, mutable_, region, aliased_traverse_block mode env body, span), env )
  | SpawnScope (body, span) ->
      ( SpawnScope (aliased_traverse_block mode env body, span), env )
  | Select (cases, span) ->
      ( Select
          ( List.map
              (fun (case : mir_select_case) ->
                {
                  case with
                  select_expr =
                    Option.map
                      (aliased_traverse_expression mode env)
                      case.select_expr;
                  select_body = aliased_traverse_block mode env case.select_body;
                })
              cases,
            span ),
        env )
  | Phi phi -> (Phi phi, env)
  | Errdefer body ->
      (Errdefer (aliased_traverse_block mode env body), env)
  | Break -> (Break, env)
  | Continue -> (Continue, env)

and aliased_traverse_block mode env statements =
  let statements, _ =
    List.fold_left
      (fun (statements, env) statement ->
        let statement, env = aliased_traverse_statement mode env statement in
        (statements @ [ statement ], env))
      ([], env) statements
  in
  statements

let aliased_function_values block =
  let found = ref [] in
  let _ =
    aliased_traverse_block (Collect_aliases found) [] block
  in
  !found

let rewrite_aliased_function_values resolver block =
  let clones =
    List.filter_map
      (fun (source, param_types) ->
        Option.map (fun clone -> (source, clone)) (resolver source param_types))
      (aliased_function_values block)
  in
  match clones with
  | [] -> block
  | _ -> aliased_traverse_block (Rewrite_aliases clones) [] block


let lower_expression expression =
  lower_mir_expression (of_hir_expression expression)

let lower_statement statement = lower_mir_statement (of_hir_statement statement)

let lower_block statements =
  lower_mir_block (List.map of_hir_statement statements)

let lower_case case = lower_mir_case (of_hir_case case)
let lower_cases cases = lower_mir_cases (List.map of_hir_case cases)
let lower_closure closure = lower_mir_closure (of_hir_closure_decl closure)

let convert_closure ?(dictionary_captures = []) ?mono_resolver closure :
    converted_closure =
  let lowered = lower_closure closure in
  let rewrite_expression_types expression =
    match mono_resolver with
    | None -> expression
    | Some resolver ->
        rewrite_function_value_expression resolver
          (rewrite_expression resolver expression)
  in
  let rewrite_block_types block =
    match mono_resolver with
    | None -> block
    | Some resolver ->
        rewrite_aliased_function_values resolver
          (rewrite_function_values resolver (rewrite_calls resolver block))
  in
  {
    params =
      List.map
        (fun (name, _, default) ->
          {
            name;
            default =
              Option.map
                (fun default ->
                  erase_expression_types
                    (ssa_rename_expression
                       (optimize_expression (rewrite_expression_types default))))
                default;
          })
        lowered.closure_params
      @ (let dict_names =
           let short name =
             match String.rindex_opt name ':' with
             | Some index ->
                 String.sub name (index + 1) (String.length name - index - 1)
             | None -> name
           in
           let dict_param param cname =
             "__pia_dict_" ^ param ^ "_" ^ short cname
           in
           let user_dicts =
             List.concat_map
               (fun (param, constraints) ->
                 List.filter_map
                   (fun cname ->
                     if List.mem cname Check_traits.known_type_constraints
                     then None
                     else
                       let tys =
                         match
                           List.find_opt
                             (fun (p, n, _) -> p = param && n = cname)
                             lowered.closure_type_constraint_args
                         with
                         | Some (_, _, tys) -> tys
                         | None -> []
                       in
                       if
                         List.exists
                           Check_traits.trait_dictionary_type_has_vars tys
                       then Some (dict_param param cname)
                       else None)
                   constraints)
               lowered.closure_type_constraints
           in
           let kind_dicts =
             List.concat_map
               (fun (param, constraints) ->
                 List.filter_map
                   (fun cname ->
                     if List.mem cname Check_traits.known_type_constraints
                     then Some (dict_param param cname)
                     else None)
                   constraints)
               lowered.closure_type_constraints
           in
           user_dicts @ kind_dicts
         in
         List.map (fun name -> { name; default = None }) dict_names);
    body =
      erase_block_types
        (eliminate_dead_code
           (ssa_rename_block
              (optimize_block (rewrite_block_types lowered.closure_body))));
    environment = closure_environment ~dictionary_captures lowered;
    type_params = lowered.closure_type_params;
    type_constraints = lowered.closure_type_constraints;
    type_constraint_args = lowered.closure_type_constraint_args;
  }

let converted_environment converted = converted.environment

let to_hir_converted_closure (converted : converted_closure) : Hir.closure_decl
    =
  {
    Hir.closure_type_params = converted.type_params;
    closure_type_constraints = converted.type_constraints;
    closure_type_constraint_args = converted.type_constraint_args;
    Hir.closure_mutable_params = [];
    Hir.closure_params =
      List.map
        (fun param ->
          (param.name, Ast.Unit, Option.map to_hir_mir_expression param.default))
        converted.params;
    closure_return = None;
    closure_body = List.map to_hir_mir_statement converted.body;
    closure_captures = converted.environment;
  }
