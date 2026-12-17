type requirements = {
  caps : string list;
  effects : string list;
  privs : Check_attributes.privilege list;
}

val empty : requirements
val merge_unique : String.t list -> String.t list -> String.t list
val add_cap : requirements -> String.t -> requirements
val add_effect : requirements -> String.t -> requirements
val subset : 'a list -> 'a list -> bool
val scan_expression : requirements -> Ast.expression -> requirements
val scan_call : requirements -> Ast.expression -> requirements
val scan_block : requirements -> Ast.statement list -> requirements
val scan_statement : requirements -> Ast.statement -> requirements
val called_functions_in_block : Ast.statement list -> Ast.ident list

val check :
  registry:Check_registry.registry ->
  ?strict:bool ->
  Checker.checked_module list ->
  (Ast.ident, requirements) Hashtbl.t
(** [strict] (from [--strict], [--release], or a project's
    [pia.toml [policy] strict]) makes capability/effect caller
    checking unconditional and requires every exposed function with
    non-empty inferred caps/effects/privileges to declare an
    envelope. *)
