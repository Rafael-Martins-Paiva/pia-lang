val has_signed : ?key:string option -> Check.trust_clause list -> bool
val has_hash : Check.trust_clause list -> bool
val has_root : Check.trust_clause list -> bool
val has_allow : Check.trust_clause list -> bool

val check_caller_requirements :
  caller_trust:Check.trust_clause list ->
  callee_trust:Check.trust_clause list ->
  callee_module:string ->
  called_name:string ->
  unit

val scan_expression :
  Check.registry ->
  Check_driver.checked_module ->
  Check_driver.checked_function ->
  Ast.expression ->
  unit

val check_call :
  Check.registry ->
  Check_driver.checked_module ->
  Check_driver.checked_function ->
  Ast.expression ->
  unit

val module_trust : Check.registry -> string -> Check.trust_clause list

val scan_block :
  Check.registry ->
  Check_driver.checked_module ->
  Check_driver.checked_function ->
  Ast.statement list ->
  unit

val check : registry:Check.registry -> Check_driver.checked_module list -> unit
