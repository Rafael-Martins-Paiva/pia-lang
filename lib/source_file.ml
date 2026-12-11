type t = {
  name : string;
  contents : string;
}

let make ~name ~contents = { name; contents }

let span source ~start_offset ~end_offset =
  Span.of_offsets
    ~file:source.name
    ~contents:source.contents
    ~start_offset
    ~end_offset
