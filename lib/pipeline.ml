type 'a pass = {
  name : string;
  run : 'a -> ('a, Diagnostic.t list) result;
}

let named name run = { name; run }

let run passes initial =
  let rec loop current remaining =
    match remaining with
    | [] -> Ok current
    | pass :: rest -> (
        match pass.run current with
        | Error diagnostics -> Error diagnostics
        | Ok next -> loop next rest)
  in
  loop initial passes
