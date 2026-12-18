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
  (* Formatter is token-based reindent only: line contents (interior
     spacing, comments) are preserved verbatim and blocks are
     re-indented to canonical depth from lexer tokens. An earlier
     AST-printer path silently dropped match/try cases and closure
     bodies for comment-free files; it was removed rather than
     completed because a lossy formatter is worse than a shallow
     one. A real pretty-printer can return behind round-trip tests
     (parse . print = parse over every shipped .pia). *)
  match reindent normalized with
  | Some formatted -> finish formatted
  | None -> finish normalized
