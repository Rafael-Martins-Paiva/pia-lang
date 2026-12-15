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

let format_source source =
  let lines = String.split_on_char '\n' source in
  let formatted =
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
  let trimmed = formatted |> collapse_blank false [] |> drop_leading_blank in
  let trimmed = List.rev trimmed |> drop_trailing_blank |> List.rev in
  match trimmed with [] -> "" | _ -> String.concat "\n" trimmed ^ "\n"
