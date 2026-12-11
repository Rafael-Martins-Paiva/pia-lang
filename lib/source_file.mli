type t = {
  name : string;
  contents : string;
}

val make : name:string -> contents:string -> t
val span : t -> start_offset:int -> end_offset:int -> Span.t
