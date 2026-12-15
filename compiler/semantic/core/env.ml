type aliases = {
  names : (string, string) Hashtbl.t;
  type_names : (string, string) Hashtbl.t;
}

let aliases () = { names = Hashtbl.create 16; type_names = Hashtbl.create 16 }
