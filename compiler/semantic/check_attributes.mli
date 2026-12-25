type trust_clause =
  | TSigned of string
  | THash of string
  | TRequireSigned of string option
  | TRejectIfUnsigned
  | TRoot of string
  | TAllow of string

val trust_clause_name : trust_clause -> string
val known_caps : string list
val known_effects : string list
val known_policies : string list
val known_confirmations : string list
val attribute : Ast.ident -> Ast.attribute list -> Ast.attribute option
val attribute_payload : Ast.ident -> Ast.attribute list -> string list
val has_attribute : Ast.ident -> Ast.attribute list -> bool
val check_duplicate_attributes : Ast.attribute list -> unit

val check_unknown_attributes :
  item_attributes:bool -> Ast.attribute list -> unit

val check_values :
  string list -> string list -> string -> ?span:Span.t -> unit -> unit

val caps_of : Ast.attribute list -> Ast.ident -> string list option
val effects_of : Ast.attribute list -> Ast.ident -> string list option

type privilege_param_value =
  | PInt of int
  | PIntList of int list
  | PStrList of string list

type privilege = {
  priv_name : string;
  priv_params : (string * privilege_param_value) list;
}

val known_privileges : string list
val privileges_of : Ast.attribute list -> privilege list option
val privileges_of_string_opt : string -> privilege list option
val privilege_string : privilege -> string
val sort_privileges : privilege list -> privilege list
val merge_privileges : privilege list -> privilege list -> privilege list

val merge_privilege_requirements :
  privilege list -> privilege list -> privilege list

val call_missing : privilege list -> privilege list -> privilege list
val narrowing_ok : privilege list -> privilege list -> bool
val privilege_names_subset : privilege list -> privilege list -> bool

(* Decidable path scopes for [filesystem.read/write(paths=[...])]:
   an exact relative path or a `prefix/**` scope. *)
val path_scope_contains : string -> string -> bool
val path_in_scopes : string list -> string -> bool
val privileges_for_cap : string -> privilege list

val check_privilege_consistency :
  ?span:Span.t ->
  caps:string list option ->
  effects:string list option ->
  privilege list ->
  unit

val quoted_after : string -> string -> (string * string) option
val quoted_required : string -> string -> string
val parse_trust_clause : string -> trust_clause list
val trust_of : Ast.attribute list -> Ast.ident -> trust_clause list
val secret_of : Ast.attribute list -> Ast.ident -> bool
val validate_confirm : Ast.attribute list -> string list
val validate_policy : Ast.attribute list -> string list
val validate_derive : Ast.attribute list -> unit
