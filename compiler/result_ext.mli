val return : 'a -> ('a, 'e) result
val bind : ('a, 'e) result -> ('a -> ('b, 'e) result) -> ('b, 'e) result
val map : ('a -> 'b) -> ('a, 'e) result -> ('b, 'e) result
val map_error : ('e -> 'f) -> ('a, 'e) result -> ('a, 'f) result
val sequence : ('a, 'e list) result list -> ('a list, 'e list) result

val traverse :
  ('a -> ('b, 'e list) result) -> 'a list -> ('b list, 'e list) result

val ( let* ) : ('a, 'e) result -> ('a -> ('b, 'e) result) -> ('b, 'e) result
val ( let+ ) : ('a, 'e) result -> ('a -> 'b) -> ('b, 'e) result
