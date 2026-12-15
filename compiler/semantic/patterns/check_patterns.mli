type field_info = {
  field_name : string;
  field_type : Check_types.ty;
  field_default : Ast.expression option;
}

type enum_case_info = {
  enum_case_name : string;
  enum_payload : Check_types.ty list;
  enum_payload_names : string list;
}

type type_kind =
  | RecordType of field_info list
  | EnumType of enum_case_info list

type type_info = {
  type_qualified_name : string;
  type_module : string;
  type_short_name : string;
  type_attributes : Ast.attribute list;
  type_params : string list;
  type_param_constraints : (string * string list) list;
  type_param_constraint_args : (string * string * Check_types.ty list) list;
  kind : type_kind;
}

type constructor_kind =
  | EnumConstructor
  | RecordConstructor
  | ExceptionConstructor

type constructor_info = {
  ctor_qualified_name : string;
  ctor_short_name : string;
  ctor_module : string;
  ctor_kind : constructor_kind;
  ctor_type : string;
}

module type S = sig
  type registry
  type aliases

  val find_constructor :
    string -> aliases -> registry -> string -> constructor_info option

  val check_ctor_exposure : registry -> string -> constructor_info -> unit

  val constructor_type_args :
    registry -> constructor_info -> Check_types.ty -> Check_types.ty list

  val find_type : registry -> string -> type_info
  val find_type_opt : registry -> string -> type_info option
  val find_exception_payload : registry -> string -> Check_types.ty list option
  val find_exception_payload_names : registry -> string -> string list option
  val find_exception_type_params : registry -> string -> string list option
end

module Make : functor (R : S) -> sig
  val fail :
    code:string ->
    message:string ->
    ?span:Span.t ->
    ?notes:string list ->
    ?hints:string list ->
    unit ->
    'a

  val fresh_var : unit -> Check_types.ty
  val prune : Check_types.ty -> Check_types.ty
  val unify : Check_types.ty -> Check_types.ty -> unit
  val type_name : Check_types.ty -> string
  val replacements : 'a list -> 'b list -> ('a * 'b) list

  val substitute_type :
    (string * Check_types.ty) list -> Check_types.ty -> Check_types.ty

  val fresh_type_args : 'a list -> Check_types.ty list
  val constructor_short : string -> string

  val check_pattern :
    string ->
    R.aliases ->
    R.registry ->
    Check_types.ty ->
    Ast.pattern ->
    (String.t * (Check_types.ty * bool * 'a option)) list * Ast.pattern

  val check_pattern_one :
    string ->
    R.aliases ->
    R.registry ->
    Check_types.ty ->
    Ast.pattern ->
    (String.t * (Check_types.ty * bool * 'a option)) list * Ast.pattern

  val check_named_patterns :
    string ->
    R.aliases ->
    R.registry ->
    Ast.ident ->
    Ast.ident list ->
    Check_types.ty list ->
    (Ast.ident * Ast.pattern) list ->
    (String.t * (Check_types.ty * bool * 'a option)) list * Ast.pattern list

  val check_constructor_named_pattern :
    string ->
    R.aliases ->
    R.registry ->
    Check_types.ty ->
    Ast.ident ->
    (Ast.ident * Ast.pattern) list ->
    (String.t * (Check_types.ty * bool * 'a option)) list * Ast.pattern

  val check_constructor_pattern :
    string ->
    R.aliases ->
    R.registry ->
    Check_types.ty ->
    Ast.ident ->
    Ast.pattern list ->
    (String.t * (Check_types.ty * bool * 'a option)) list * Ast.pattern

  val vector_exhaustive :
    R.registry -> Check_types.ty list -> Ast.pattern list list -> bool

  val check_exhaustiveness_basic :
    R.registry -> Check_types.ty -> Ast.case list -> unit

  val check_exhaustiveness :
    R.registry -> Check_types.ty -> Ast.case list -> unit

  val matching_literal : Ast.literal -> Ast.case list -> bool

  val require_patterns :
    string -> (Ast.case list -> bool) -> Ast.case list -> unit

  val non_exhaustive : string -> unit
end
