val has_signed :
  ?key:string option -> Check_attributes.trust_clause list -> bool

val has_hash : Check_attributes.trust_clause list -> bool
val has_root : Check_attributes.trust_clause list -> bool
val has_allow : Check_attributes.trust_clause list -> bool

val check_caller_requirements :
  caller_trust:Check_attributes.trust_clause list ->
  callee_trust:Check_attributes.trust_clause list ->
  callee_module:string ->
  called_name:string ->
  unit

val scan_expression :
  Check_registry.registry ->
  Checker.checked_module ->
  Checker.checked_function ->
  Ast.expression ->
  unit

val check_call :
  Check_registry.registry ->
  Checker.checked_module ->
  Checker.checked_function ->
  Ast.expression ->
  unit

val module_trust :
  Check_registry.registry -> string -> Check_attributes.trust_clause list

val scan_block :
  Check_registry.registry ->
  Checker.checked_module ->
  Checker.checked_function ->
  Ast.statement list ->
  unit

val check :
  registry:Check_registry.registry -> Checker.checked_module list -> unit
