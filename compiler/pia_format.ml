let rstrip value =
  let rec last_non_space index =
    if index < 0 then -1
    else
      match value.[index] with
      | ' ' | '\t' | '\r' -> last_non_space (index - 1)
      | _ -> index
  in
  let last = last_non_space (String.length value - 1) in
  if last < 0 then "" else String.sub value 0 (last + 1)

let convert_leading_tabs value =
  let rec find_non_space index =
    if
      index < String.length value
      && (value.[index] = ' ' || value.[index] = '\t')
    then find_non_space (index + 1)
    else index
  in
  let first = find_non_space 0 in
  let rec leading index accumulated =
    if index >= first then accumulated
    else
      let spaces = if value.[index] = '\t' then "    " else " " in
      leading (index + 1) (accumulated ^ spaces)
  in
  let prefix = leading 0 "" in
  if first >= String.length value then prefix
  else prefix ^ String.sub value first (String.length value - first)

let rec collapse_blank previous_blank accumulated = function
  | [] -> List.rev accumulated
  | line :: rest ->
      let blank = line = "" in
      if blank && previous_blank then collapse_blank true accumulated rest
      else collapse_blank blank (line :: accumulated) rest

let rec drop_leading_blank = function
  | [] -> []
  | "" :: rest -> drop_leading_blank rest
  | rest -> rest

let rec drop_trailing_blank = function
  | [] -> []
  | "" :: rest -> drop_trailing_blank rest
  | rest -> rest

let finish lines =
  let trimmed = lines |> collapse_blank false [] |> drop_leading_blank in
  let trimmed = List.rev trimmed |> drop_trailing_blank |> List.rev in
  match trimmed with [] -> "" | _ -> String.concat "\n" trimmed ^ "\n"

let lstrip line =
  let rec advance index =
    if
      index < String.length line
      && (line.[index] = ' ' || line.[index] = '\t')
    then advance (index + 1)
    else index
  in
  let first = advance 0 in
  String.sub line first (String.length line - first)

let indent_of_line tokens line_count =
  let depths : int option array = Array.make line_count None in
  let apply token (depth, bracket) =
    match token.Token.kind with
    | Token.Indent -> (depth + 1, bracket)
    | Token.Dedent -> (max 0 (depth - 1), bracket)
    | Token.Newline | Token.Eof -> (depth, bracket)
    | kind ->
        let bracket =
          match kind with
          | Token.Op ("(" | "[" | "{") -> bracket + 1
          | Token.Op (")" | "]" | "}") -> max 0 (bracket - 1)
          | _ -> bracket
        in
        (* Lines strictly inside a multiline attribute indent one level
           past the attribute's own line. *)
        (match kind with
        | Token.Attribute _ ->
            let first = token.Token.span.start_pos.line in
            let last = token.Token.span.end_pos.line in
            for span_line = first + 1 to last - 1 do
              let target = span_line - 1 in
              if target >= 0 && target < line_count then
                match depths.(target) with
                | Some _ -> ()
                | None -> depths.(target) <- Some (depth + 1)
            done
        | _ -> ());
        let line_index = token.Token.span.start_pos.line - 1 in
        if line_index >= 0 && line_index < line_count then
          (match depths.(line_index) with
          | Some _ -> ()
          | None ->
              depths.(line_index) <-
                Some (depth + if bracket > 0 then 1 else 0));
        (depth, bracket)
  in
  ignore (List.fold_left (fun state token -> apply token state) (0, 0) tokens);
  let next_depth = ref 0 in
  for index = line_count - 1 downto 0 do
    match depths.(index) with
    | Some depth -> next_depth := depth
    | None -> depths.(index) <- Some !next_depth
  done;
  depths

let reindent lines =
  let source = String.concat "\n" lines ^ "\n" in
  match Lexer.lex_or_diagnostic ~file:"<format>" source with
  | Error _ -> None
  | Ok tokens ->
      let line_array = Array.of_list lines in
      let depths = indent_of_line tokens (Array.length line_array) in
      let formatted =
        List.mapi
          (fun index line ->
            if line = "" then ""
            else
              let depth =
                match depths.(index) with Some depth -> depth | None -> 0
              in
              String.make (4 * depth) ' ' ^ lstrip line)
          lines
      in
      Some formatted

module Ast_printer = struct
  [@@@warning "-32"]
  open Ast

  let print_type ty =
    let rec aux = function
      | Unit -> "unit"
      | Bool -> "bool"
      | Int -> "int"
      | Float -> "float"
      | Str -> "str"
      | Bytes -> "bytes"
      | Named s -> s
      | TypeProjection (a, b, ts) -> a ^ "::" ^ b ^ print_type_args ts
      | Apply (s, ts) -> s ^ print_type_args ts
      | ListOf t -> "list[" ^ aux t ^ "]"
      | OptionOf t -> "option[" ^ aux t ^ "]"
      | ResultOf (t1, t2) -> "result[" ^ aux t1 ^ ", " ^ aux t2 ^ "]"
      | TupleOf ts ->
          let inner = String.concat ", " (List.map aux ts) in
          let trailing = if List.length ts = 1 then "," else "" in
          "(" ^ inner ^ trailing ^ ")"
      | FunctionOf (ts, r) ->
          "fn(" ^ String.concat ", " (List.map aux ts) ^ ") -> " ^ aux r
    and print_type_args ts =
      match ts with [] -> "" | _ -> "[" ^ String.concat ", " (List.map aux ts) ^ "]"
    in
    aux ty

  let print_literal = function
    | BoolLiteral b -> string_of_bool b
    | IntLiteral s -> s
    | FloatLiteral s -> s
    | StringLiteral s -> "\"" ^ s ^ "\""
    | BytesLiteral s -> "b\"" ^ s ^ "\""
    | UnitLiteral -> "()"

  let print_binary_op = function
    | Add -> "+" | Subtract -> "-" | Multiply -> "*" | Divide -> "/" | Modulo -> "%"
    | Equal -> "==" | NotEqual -> "!=" | Less -> "<" | LessEqual -> "<="
    | Greater -> ">" | GreaterEqual -> ">=" | And -> "and" | Or -> "or" | In -> "in"

  let print_unary_op = function
    | Negate -> "-"
    | Not -> "not "

  let rec print_pattern = function
    | AnyPattern -> "_"
    | VariablePattern name -> name
    | LiteralPattern lit -> print_literal lit
    | ConstructorPattern (name, args) ->
        if args = [] then name
        else name ^ "(" ^ String.concat ", " (List.map print_pattern args) ^ ")"
    | ConstructorNamedPattern (name, fields) ->
        let printed = List.map (fun (k, p) -> k ^ ": " ^ print_pattern p) fields in
        name ^ "(" ^ String.concat ", " printed ^ ")"
    | TuplePattern pats ->
        let inner = String.concat ", " (List.map print_pattern pats) in
        let trailing = if List.length pats = 1 then "," else "" in
        "(" ^ inner ^ trailing ^ ")"
    | ListPattern pats -> "[" ^ String.concat ", " (List.map print_pattern pats) ^ "]"
    | RestPattern name -> ".." ^ name
    | OrPattern (p1, p2) -> print_pattern p1 ^ " | " ^ print_pattern p2

  let rec print_expression expr =
    match expr with
    | Literal lit -> print_literal lit
    | Variable name -> name
    | Constructor name -> name
    | ConstructorValue name -> name
    | List exprs -> "[" ^ String.concat ", " (List.map print_expression exprs) ^ "]"
    | MapLiteral kvs ->
        let pairs = List.map (fun (k, v) -> print_expression k ^ ": " ^ print_expression v) kvs in
        "{" ^ String.concat ", " pairs ^ "}"
    | SetLiteral exprs -> "set[" ^ String.concat ", " (List.map print_expression exprs) ^ "]"
    | ArrayLiteral exprs -> "array[" ^ String.concat ", " (List.map print_expression exprs) ^ "]"
    | Tuple exprs ->
        let inner = String.concat ", " (List.map print_expression exprs) in
        let trailing = if List.length exprs = 1 then "," else "" in
        "(" ^ inner ^ trailing ^ ")"
    | Call (callee, args) | CallIndirect (callee, args) ->
        let arg_strs = List.map print_argument args in
        print_expression callee ^ "(" ^ String.concat ", " arg_strs ^ ")"
    | Closure decl -> print_closure_decl decl
    | Field (e, name) -> print_expression e ^ "." ^ name
    | Binary (op, e1, e2) ->
        print_expression e1 ^ " " ^ print_binary_op op ^ " " ^ print_expression e2
    | Unary (op, e) -> print_unary_op op ^ print_expression e
    | Conditional (cond, then_e, else_e) ->
        print_expression then_e ^ " if " ^ print_expression cond ^ " else " ^ print_expression else_e
    | Match (scrutinee, _) -> "match " ^ print_expression scrutinee
    | Raise e -> "raise " ^ print_expression e
    | Try _ -> "try"
    | TryFinally _ -> "try"
    | FString parts ->
        let print_part = function
          | FLiteral text -> text
          | FExpression e -> "{" ^ print_expression e ^ "}"
        in
        "f\"" ^ String.concat "" (List.map print_part parts) ^ "\""
    | Index (e1, e2) -> print_expression e1 ^ "[" ^ print_expression e2 ^ "]"

  and print_argument arg =
    match arg.Ast.name with
    | Some n -> n ^ " = " ^ print_expression arg.Ast.value
    | None -> print_expression arg.Ast.value

  and print_closure_decl decl =
    let { closure_params; closure_return; _ } = decl in
    let params_str = String.concat ", " (List.map (fun (name, ty, default_opt) ->
        let base = name ^ ": " ^ print_type ty in
        match default_opt with Some d -> base ^ " = " ^ print_expression d | None -> base
      ) closure_params) in
    let ret_str = match closure_return with Some r -> " -> " ^ print_type r | None -> "" in
    "fn(" ^ params_str ^ ")" ^ ret_str

  let print_attribute (attr : Ast.attribute) =
    let payload_str = match attr.Ast.payload with [] -> "" | ps -> "(" ^ String.concat ", " ps ^ ")" in
    "#[" ^ attr.Ast.name ^ payload_str ^ "]"

  let print_param p =
    let { name; type_expr; default; _ } = p in
    let base = name ^ ": " ^ print_type type_expr in
    match default with Some d -> base ^ " = " ^ print_expression d | None -> base

  let rec print_statement stmt =
    match stmt with
    | Expr e -> print_expression e
    | Let decl ->
        let { let_name; let_type; let_value; let_mutable; let_recursive; _ } = decl in
        let mut_str = if let_mutable then "mut " else "" in
        let rec_str = if let_recursive then "rec " else "" in
        let ty_str = match let_type with Some t -> ": " ^ print_type t | None -> "" in
        "let " ^ mut_str ^ rec_str ^ let_name ^ ty_str ^ " = " ^ print_expression let_value
    | Assign (name, e, _) -> name ^ " = " ^ print_expression e
    | FieldAssign (base, field, e, _) -> base ^ "." ^ field ^ " = " ^ print_expression e
    | NestedFieldAssign (base, fields, e, _) -> base ^ "." ^ String.concat "." fields ^ " = " ^ print_expression e
    | IndexAssign (base, idx, e, _) -> base ^ "[" ^ print_expression idx ^ "] = " ^ print_expression e
    | Return (e_opt, _) ->
        (match e_opt with Some e -> "return " ^ print_expression e | None -> "return")
    | If if_stmt ->
        let { condition; _ } = if_stmt in
        "if " ^ print_expression condition ^ ":"
    | While (cond, _, _) -> "while " ^ print_expression cond ^ ":"
    | For (var, expr, _, _) -> "for " ^ var ^ " in " ^ print_expression expr ^ ":"
    | With (bindings, _, _) ->
        "with " ^ String.concat ", " (List.map (fun (n, t) -> n ^ ": " ^ print_type t) bindings) ^ ":"
    | Borrow (name, mut, as_name_opt, _, _) ->
        "borrow " ^ (if mut then "mut " else "") ^ name ^
        (match as_name_opt with Some a -> " as " ^ a | None -> "") ^ ":"
    | SpawnScope _ -> "spawn_scope:"
    | Select _ -> "select:"
    | Errdefer _ -> "errdefer:"

  and print_block buf indent_level statements =
    if statements = [] then begin
      for _ = 1 to indent_level do Buffer.add_string buf "    " done;
      Buffer.add_string buf "pass\n"
    end else begin
      let rec print_stmts = function
        | [] -> ()
        | stmt :: rest ->
            for _ = 1 to indent_level do Buffer.add_string buf "    " done;
            Buffer.add_string buf (print_statement stmt);
            Buffer.add_char buf '\n';
            (match stmt with
            | If if_stmt ->
                let { then_body; elifs; else_body; _ } = if_stmt in
                print_block buf indent_level then_body;
                List.iter (fun (c, body) ->
                    for _ = 1 to indent_level do Buffer.add_string buf "    " done;
                    Buffer.add_string buf ("elif " ^ print_expression c ^ ":\n");
                    print_block buf indent_level body
                  ) elifs;
                (match else_body with
                | Some eb ->
                    for _ = 1 to indent_level do Buffer.add_string buf "    " done;
                    Buffer.add_string buf "else:\n";
                    print_block buf indent_level eb
                | None -> ())
            | While (_, body, _) | For (_, _, body, _) | With (_, body, _) | Borrow (_, _, _, body, _) | SpawnScope (body, _) | Errdefer body ->
                print_block buf indent_level body
            | Select (cases, _) ->
                List.iter (fun c ->
                    let { select_body; _ } = c in
                    for _ = 1 to indent_level do Buffer.add_string buf "    " done;
                    Buffer.add_string buf "case:\n";
                    print_block buf (indent_level + 1) select_body
                  ) cases
            | _ -> ());
            print_stmts rest
      in
      print_stmts statements
    end

  let rec print_item buf item =
    match item with
    | Function fn ->
        let { name; type_params; params; return_type; attributes; body; _ } = fn in
        List.iter (fun a -> Buffer.add_string buf (print_attribute a ^ "\n")) attributes;
        let tp = match type_params with [] -> "" | ps -> "[" ^ String.concat ", " ps ^ "]" in
        let params_str = String.concat ", " (List.map print_param params) in
        let ret = match return_type with Some t -> " -> " ^ print_type t | None -> "" in
        Buffer.add_string buf ("def " ^ name ^ tp ^ "(" ^ params_str ^ ")" ^ ret ^ ":\n");
        print_block buf 1 body;
        Buffer.add_char buf '\n'
    | Record r ->
        let { name; type_params; attributes; fields; _ } = r in
        List.iter (fun a -> Buffer.add_string buf (print_attribute a ^ "\n")) attributes;
        let tp = match type_params with [] -> "" | ps -> "[" ^ String.concat ", " ps ^ "]" in
        Buffer.add_string buf ("record " ^ name ^ tp ^ ":\n");
        List.iter (fun (f : Ast.field) ->
            Buffer.add_string buf "    ";
            Buffer.add_string buf (f.name ^ ": " ^ print_type f.type_expr);
            (match f.default with Some d -> Buffer.add_string buf (" = " ^ print_expression d) | None -> ());
            Buffer.add_char buf '\n'
          ) fields;
        Buffer.add_char buf '\n'
    | Opaque r ->
        let { name; type_params; attributes; fields; _ } = r in
        List.iter (fun a -> Buffer.add_string buf (print_attribute a ^ "\n")) attributes;
        let tp = match type_params with [] -> "" | ps -> "[" ^ String.concat ", " ps ^ "]" in
        Buffer.add_string buf ("opaque record " ^ name ^ tp ^ ":\n");
        List.iter (fun (f : Ast.field) ->
            Buffer.add_string buf "    ";
            Buffer.add_string buf (f.name ^ ": " ^ print_type f.type_expr);
            (match f.default with Some d -> Buffer.add_string buf (" = " ^ print_expression d) | None -> ());
            Buffer.add_char buf '\n'
          ) fields;
        Buffer.add_char buf '\n'
    | Enum e ->
        let { name; type_params; attributes; cases; _ } = e in
        List.iter (fun a -> Buffer.add_string buf (print_attribute a ^ "\n")) attributes;
        let tp = match type_params with [] -> "" | ps -> "[" ^ String.concat ", " ps ^ "]" in
        Buffer.add_string buf ("enum " ^ name ^ tp ^ ":\n");
        List.iter (fun (c : Ast.enum_case) ->
            Buffer.add_string buf "    ";
            Buffer.add_string buf c.Ast.name;
            if c.Ast.payload <> [] then
              Buffer.add_string buf ("(" ^ String.concat ", " (List.map print_type c.Ast.payload) ^ ")");
            Buffer.add_char buf '\n'
          ) cases;
        Buffer.add_char buf '\n'
    | Import imp ->
        let { module_name; name; alias; _ } = imp in
        Buffer.add_string buf ("from " ^ module_name ^ " import " ^ name);
        (match alias with Some a -> Buffer.add_string buf (" as " ^ a) | None -> ());
        Buffer.add_string buf "\n\n"
    | Value v ->
        let { name; type_expr; value; attributes; _ } = v in
        List.iter (fun a -> Buffer.add_string buf (print_attribute a ^ "\n")) attributes;
        let ty = match type_expr with Some t -> ": " ^ print_type t | None -> "" in
        Buffer.add_string buf ("let " ^ name ^ ty ^ " = " ^ print_expression value ^ "\n\n")
    | TypeAlias ta ->
        let { name; type_params; target; attributes; _ } = ta in
        List.iter (fun a -> Buffer.add_string buf (print_attribute a ^ "\n")) attributes;
        let tp = match type_params with [] -> "" | ps -> "[" ^ String.concat ", " ps ^ "]" in
        Buffer.add_string buf ("type " ^ name ^ tp ^ " = " ^ print_type target ^ "\n\n")
    | Exception ex ->
        let { name; type_params; payload; attributes; _ } = ex in
        List.iter (fun a -> Buffer.add_string buf (print_attribute a ^ "\n")) attributes;
        let tp = match type_params with [] -> "" | ps -> "[" ^ String.concat ", " ps ^ "]" in
        let pay = if payload = [] then "" else "(" ^ String.concat ", " (List.map print_type payload) ^ ")" in
        Buffer.add_string buf ("exception " ^ name ^ tp ^ pay ^ "\n\n")
    | Trait t ->
        let { name; type_params; attributes; methods; _ } = t in
        List.iter (fun a -> Buffer.add_string buf (print_attribute a ^ "\n")) attributes;
        let tp = match type_params with [] -> "" | ps -> "[" ^ String.concat ", " ps ^ "]" in
        Buffer.add_string buf ("trait " ^ name ^ tp ^ ":\n");
        List.iter (fun m ->
            let { name; type_params; params; return_type; _ } = m in
            Buffer.add_string buf "    ";
            let mtp = match type_params with [] -> "" | ps -> "[" ^ String.concat ", " ps ^ "]" in
            let params_str = String.concat ", " (List.map print_param params) in
            let ret = match return_type with Some ty -> " -> " ^ print_type ty | None -> "" in
            Buffer.add_string buf ("def " ^ name ^ mtp ^ "(" ^ params_str ^ ")" ^ ret ^ "\n")
          ) methods;
        Buffer.add_char buf '\n'
    | TraitImpl impl ->
        let { trait_name; trait_type_args; target; methods; _ } = impl in
        let tas = match trait_type_args with [] -> "" | ts -> "[" ^ String.concat ", " (List.map print_type ts) ^ "]" in
        Buffer.add_string buf ("impl " ^ trait_name ^ tas ^ " for " ^ print_type target ^ ":\n");
        List.iter (fun fn ->
            let { name; type_params; params; return_type; body; _ } = fn in
            let tp = match type_params with [] -> "" | ps -> "[" ^ String.concat ", " ps ^ "]" in
            let params_str = String.concat ", " (List.map print_param params) in
            let ret = match return_type with Some t -> " -> " ^ print_type t | None -> "" in
            Buffer.add_string buf "    ";
            Buffer.add_string buf ("def " ^ name ^ tp ^ "(" ^ params_str ^ ")" ^ ret ^ ":\n");
            print_block buf 2 body
          ) methods;
        Buffer.add_char buf '\n'
    | Submodule sub ->
        let { name; items; _ } = sub in
        let name_str = match name with Some n -> n | None -> "" in
        Buffer.add_string buf ("module " ^ name_str ^ ":\n");
        List.iter (print_item buf) items

  let print_module (mod_ : module_) =
    let { attributes; items; _ } = mod_ in
    let buf = Buffer.create 2048 in
    List.iter (fun a -> Buffer.add_string buf (print_attribute a ^ "\n")) attributes;
    List.iter (print_item buf) items;
    Buffer.contents buf
end

let has_comments source =
  let lines = String.split_on_char '\n' source in
  List.exists (fun line ->
    let trimmed = String.trim line in
    (String.starts_with ~prefix:"#" trimmed && not (String.starts_with ~prefix:"#[" trimmed))
    || (let idx = String.index_opt trimmed '#' in
        match idx with
        | Some i -> i > 0 && trimmed.[0] <> '"' && not (String.starts_with ~prefix:"#[" (String.sub trimmed i (min 2 (String.length trimmed - i))))
        | None -> false)
  ) lines

let format_source source =
  let lines = String.split_on_char '\n' source in
  let normalized =
    List.map
      (fun raw_line ->
        let line = rstrip raw_line in
        let line =
          if String.ends_with ~suffix:"\r" line then
            String.sub line 0 (String.length line - 1)
          else line
        in
        if String.trim line = "" then "" else convert_leading_tabs line)
      lines
  in
  let source_str = String.concat "\n" normalized ^ "\n" in
  if has_comments source_str then
    (match reindent normalized with Some formatted -> finish formatted | None -> finish normalized)
  else
    try
      let ast = Parser.parse_source ~file:"<format>" source_str in
      let printed = Ast_printer.print_module ast in
      finish (String.split_on_char '\n' printed)
    with _ ->
      (match reindent normalized with Some formatted -> finish formatted | None -> finish normalized)
