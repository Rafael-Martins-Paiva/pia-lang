type 'a pass = {
  name : string;
  run : 'a -> ('a, Diagnostic.t list) result;
}

val run : 'a pass list -> 'a -> ('a, Diagnostic.t list) result
val named : string -> ('a -> ('a, Diagnostic.t list) result) -> 'a pass
