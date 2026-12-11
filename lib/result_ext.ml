let return value = Ok value
let bind result next = Result.bind result next
let map fn result = Result.map fn result
let map_error fn result = Result.map_error fn result

let sequence results =
  let rec loop accumulated_errors accumulated_values remaining =
    match remaining with
    | [] ->
        if accumulated_errors = [] then Ok (List.rev accumulated_values)
        else Error accumulated_errors
    | Ok value :: rest ->
        loop accumulated_errors (value :: accumulated_values) rest
    | Error errors :: rest ->
        loop (accumulated_errors @ errors) accumulated_values rest
  in
  loop [] [] results

let traverse fn values = sequence (List.map fn values)

let ( let* ) result next = bind result next
let ( let+ ) result fn = map fn result
