type pos = {
  offset : int;
  line : int;
  column : int;
}

type t = {
  file : string;
  start_pos : pos;
  end_pos : pos;
}

val empty : file:string -> t
val point : file:string -> line:int -> column:int -> offset:int -> t
val make : file:string -> start_pos:pos -> end_pos:pos -> t
val pos_of_offset : string -> int -> pos
val of_offsets : file:string -> contents:string -> start_offset:int -> end_offset:int -> t
val merge : t -> t -> t
val format_location : t -> string
