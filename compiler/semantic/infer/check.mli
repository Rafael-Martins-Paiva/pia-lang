type tyvar = Check_types.tyvar = {
  id : int;
  name : string;
  mutable link : ty option;
}

and ty = Check_types.ty =
  | TUnit
  | TBool
  | TInt
  | TFloat
  | TStr
  | TBytes
  | TList of ty
  | TTuple of ty list
  | TOption of ty
  | TResult of ty * ty
  | TNamed of string * ty list
  | TFun of ty list * ty
  | TFunNamed of (string * ty * Ast.expression option) list * ty
  | TVar of tyvar
  | TError

type trust_clause = Check_attributes.trust_clause =
  | TSigned of string
  | THash of string
  | TRequireSigned of string option
  | TRejectIfUnsigned
  | TRoot of string
  | TAllow of string

val trust_clause_name : Check_attributes.trust_clause -> string
val known_caps : string list
val known_effects : string list
val known_policies : string list
val known_confirmations : string list

type error = Check_error.error = {
  code : string;
  message : string;
  span : Span.t option;
  notes : string list;
  hints : string list;
}

exception Check_error of Check_error.error

val current_span : Span.t option ref

val fail :
  code:string ->
  message:string ->
  ?span:Span.t ->
  ?notes:string list ->
  ?hints:string list ->
  unit ->
  'a

val fresh_var : unit -> Check_types.ty
val fresh_named_var : string -> Check_types.ty
val prune : Check_types.ty -> Check_types.ty
val occurs : Check_types.tyvar -> Check_types.ty -> bool
val unify : Check_types.ty -> Check_types.ty -> unit
val type_mismatch : Check_types.ty -> Check_types.ty -> unit
val type_name : Check_types.ty -> string

type field_info = Check_patterns.field_info = {
  field_name : string;
  field_type : ty;
  field_default : Ast.expression option;
}

type enum_case_info = Check_patterns.enum_case_info = {
  enum_case_name : string;
  enum_payload : ty list;
  enum_payload_names : string list;
}

type type_kind = Check_patterns.type_kind =
  | RecordType of field_info list
  | EnumType of enum_case_info list

type type_info = Check_patterns.type_info = {
  type_qualified_name : string;
  type_module : string;
  type_short_name : string;
  type_attributes : Ast.attribute list;
  type_params : string list;
  kind : type_kind;
}

type constructor_kind = Check_patterns.constructor_kind =
  | EnumConstructor
  | RecordConstructor
  | ExceptionConstructor

type constructor_info = Check_patterns.constructor_info = {
  ctor_qualified_name : string;
  ctor_short_name : string;
  ctor_module : string;
  ctor_kind : constructor_kind;
  ctor_type : string;
}

type param_info = {
  param_name : string;
  param_type : ty;
  param_default : Ast.expression option;
}

type function_info = {
  func_qualified_name : string;
  func_short_name : string;
  func_module : string;
  func_type_params : string list;
  func_type_constraints : (string * string list) list;
  func_type_constraint_args : (string * string * ty list) list;
  func_scheme_vars : tyvar list;
  func_params : param_info list;
  func_return : ty;
  func_attributes : Ast.attribute list;
  func_caps : string list option;
  func_effects : string list option;
  func_trust : trust_clause list;
  func_secret_return : bool;
  func_exposed : bool;
}

type value_info = {
  value_qualified_name : string;
  value_short_name : string;
  value_module : string;
  value_type : ty;
  value_attributes : Ast.attribute list;
  value_secret : bool;
}

type trait_method_info = {
  trait_method_name : string;
  trait_method_params : (string * ty) list;
  trait_method_return : ty;
}

type trait_info = {
  trait_qualified_name : string;
  trait_short_name : string;
  trait_type_params : string list;
  trait_associated_types : string list;
  trait_methods : trait_method_info list;
}

type trait_dictionary_requirement = {
  dictionary_param_name : string;
  dictionary_type_param : string;
  dictionary_trait_name : string;
  dictionary_type_args : ty list;
  dictionary_method_name : string;
}

type trait_impl_info = {
  impl_trait_name : string;
  impl_type_key : string;
  impl_trait_type_args : ty list;
  impl_associated_types : (string * ty) list;
  impl_method_name : string;
  impl_func_name : string;
  impl_runtime_tag : string;
  impl_runtime_name : string;
}

type registry = {
  types : (string, type_info) Hashtbl.t;
  type_aliases : (string, string * string list * Ast.type_expr) Hashtbl.t;
  constructors : (string, constructor_info) Hashtbl.t;
  functions : (string, function_info) Hashtbl.t;
  traits : (string, trait_info) Hashtbl.t;
  trait_impls : (string, trait_impl_info list) Hashtbl.t;
  values : (string, value_info) Hashtbl.t;
  exception_payloads : (string, ty list) Hashtbl.t;
  exception_payload_names : (string, string list) Hashtbl.t;
  exception_type_params : (string, string list) Hashtbl.t;
  modules : (string, module_info) Hashtbl.t;
}

and module_info = {
  module_name : string;
  module_path : string;
  exposed_names : string list;
  exposed_all : bool;
  defined_names : string list;
  module_caps : string list option;
  module_effects : string list option;
  module_trust : trust_clause list;
  module_policy : string list;
  module_confirmations : string list;
}

val registry : unit -> registry

type aliases = Env.aliases = {
  names : (string, string) Hashtbl.t;
  type_names : (string, string) Hashtbl.t;
}

val aliases : unit -> aliases
val module_key : string -> string
val qualified : string -> string -> string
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
val quoted_after : string -> string -> (string * string) option
val quoted_required : string -> string -> string
val parse_trust_clause : string -> Check_attributes.trust_clause list

val trust_of :
  Ast.attribute list -> Ast.ident -> Check_attributes.trust_clause list

val secret_of : Ast.attribute list -> Ast.ident -> bool
val validate_confirm : Ast.attribute list -> string list
val validate_policy : Ast.attribute list -> string list
val validate_derive : Ast.attribute list -> unit
val find_in : ('a, 'b) Hashtbl.t -> 'a -> 'b option
val known_named_type : registry -> string -> bool
val named_type_arity : registry -> string -> int
val find_type_in_ancestors : string -> registry -> string -> string option
val find_module_key : string -> registry -> string -> string option
val resolve_type_name : string -> aliases -> registry -> string -> string

val substitute_type :
  (string * Check_types.ty) list -> Check_types.ty -> Check_types.ty

val func_type_scheme_vars : function_info -> tyvar list
val func_projection_scheme_vars : function_info -> tyvar list
val func_type_param_names : function_info -> string list
val func_type_param_env : function_info -> (string * ty) list
val type_contains_vars : ty -> bool
val type_of : string -> aliases -> registry -> Ast.type_expr -> ty

val type_of_with_params :
  string -> aliases -> registry -> (Ast.ident * ty) list -> Ast.type_expr -> ty

val type_of_expanding :
  string ->
  aliases ->
  registry ->
  Ast.ident list ->
  (Ast.ident * ty) list ->
  Ast.type_expr ->
  ty

val check_type_known : string -> aliases -> registry -> Ast.type_expr -> unit

val check_type_known_with_params :
  string -> aliases -> registry -> Ast.ident list -> Ast.type_expr -> unit

val int_of_literal : string -> int64
val render_integer_literal : string -> string
val float_of_literal : string -> float
val resolve_name : 'a -> aliases -> string -> string
val find_in_ancestors : (string, 'a) Hashtbl.t -> string -> string -> 'a option

val find_function :
  string -> aliases -> registry -> string -> function_info option

val find_constructor :
  string -> aliases -> registry -> string -> constructor_info option

val find_value : string -> aliases -> registry -> string -> value_info option
val unseal_modules : string list ref
val check_ctor_exposure : registry -> string -> constructor_info -> unit
val check_call_exposure : string -> 'a -> function_info -> unit
val check_no_dynamic_eval : string -> unit

val secret_expression :
  string -> aliases -> registry -> 'a -> Ast.expression -> bool

val type_params_for : registry -> string -> string list
val replacements : 'a list -> 'b list -> ('a * 'b) list

val instantiate :
  string list -> Check_types.ty list -> Check_types.ty -> Check_types.ty

val fresh_type_args : 'a list -> Check_types.ty list

val constructor_type_args :
  registry -> constructor_info -> Check_types.ty -> ty list

module Patterns : sig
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
    aliases ->
    registry ->
    Check_types.ty ->
    Ast.pattern ->
    (String.t * (Check_types.ty * bool * 'a option)) list * Ast.pattern

  val check_pattern_one :
    string ->
    aliases ->
    registry ->
    Check_types.ty ->
    Ast.pattern ->
    (String.t * (Check_types.ty * bool * 'a option)) list * Ast.pattern

  val check_named_patterns :
    string ->
    aliases ->
    registry ->
    Ast.ident ->
    Ast.ident list ->
    Check_types.ty list ->
    (Ast.ident * Ast.pattern) list ->
    (String.t * (Check_types.ty * bool * 'a option)) list * Ast.pattern list

  val check_constructor_named_pattern :
    string ->
    aliases ->
    registry ->
    Check_types.ty ->
    Ast.ident ->
    (Ast.ident * Ast.pattern) list ->
    (String.t * (Check_types.ty * bool * 'a option)) list * Ast.pattern

  val check_constructor_pattern :
    string ->
    aliases ->
    registry ->
    Check_types.ty ->
    Ast.ident ->
    Ast.pattern list ->
    (String.t * (Check_types.ty * bool * 'a option)) list * Ast.pattern

  val vector_exhaustive :
    registry -> Check_types.ty list -> Ast.pattern list list -> bool

  val check_exhaustiveness_basic :
    registry -> Check_types.ty -> Ast.case list -> unit

  val check_exhaustiveness : registry -> Check_types.ty -> Ast.case list -> unit
  val matching_literal : Ast.literal -> Ast.case list -> bool

  val require_patterns :
    string -> (Ast.case list -> bool) -> Ast.case list -> unit

  val non_exhaustive : string -> unit
end

val scheme_var_has_constraint : function_info -> tyvar -> string -> bool
val constructor_short : string -> string
val trait_type_key : Check_types.ty -> string
val known_type_constraints : string list
val dictionary_argument : Ast.expression -> Ast.argument
val rendered_type_args : Check_types.ty list -> string
val safe_component : string -> string

val trait_dispatch_name :
  ?type_args:Check_types.ty list -> string -> string -> string

val trait_dictionary_type_has_vars : Check_types.ty -> bool
val trait_dictionary_param_name : string -> string
val shared_dictionary_param : string -> string -> string
val checked_kind_dictionary_param : string -> string -> string

val checked_kind_dictionary_requirements :
  function_info -> trait_dictionary_requirement list

val user_trait_dictionary_requirements :
  registry -> function_info -> trait_dictionary_requirement list

val trait_dictionary_requirements :
  registry -> function_info -> trait_dictionary_requirement list

val user_trait_dictionary_arguments :
  registry ->
  function_info ->
  (string * Check_types.ty) list ->
  Ast.argument list

val trait_dictionary_type_has_scheme_vars :
  function_info -> Check_types.ty -> bool

val checked_kind_dictionary_arguments :
  function_info -> function_info -> (string * ty) list -> Ast.argument list

val trait_dictionary_arguments :
  function_info ->
  registry ->
  function_info ->
  (string * ty) list ->
  Ast.argument list

val scheme_var_has_type_constraint :
  function_info -> tyvar -> string -> Check_types.ty list -> bool

val trait_inference_vars : ty -> tyvar list -> tyvar list

val try_match_trait_impl_args :
  Check_types.ty list -> Check_types.ty list -> bool

val infer_trait_type_args : Check_types.ty list -> trait_impl_info list -> bool

val scheme_var_has_or_infers_type_constraint :
  function_info -> tyvar -> string -> Check_types.ty list -> bool

val check_type_satisfies :
  registry -> function_info -> string -> string -> Check_types.ty -> unit

val check_type_satisfies_with_args :
  registry ->
  function_info ->
  string ->
  string ->
  Check_types.ty list ->
  Check_types.ty ->
  unit

val check_type_constraints :
  registry ->
  function_info ->
  function_info ->
  (string * Check_types.ty) list ->
  unit

val check_expression :
  string ->
  function_info ->
  aliases ->
  registry ->
  (Ast.ident * (ty * bool * string option)) list ->
  Ast.expression ->
  ty * Ast.expression

val check_variable :
  string ->
  function_info ->
  aliases ->
  registry ->
  (Ast.ident * (ty * bool * string option)) list ->
  Ast.ident ->
  ty * Ast.expression

val check_builtin_value : Ast.ident -> ty * Ast.expression
val builtin_function : Ast.ident -> bool

val check_call :
  string ->
  function_info ->
  aliases ->
  registry ->
  (Ast.ident * (ty * bool * string option)) list ->
  Ast.expression ->
  Ast.argument list ->
  ty * Ast.expression

val module_call_target :
  string ->
  registry ->
  (Ast.ident * (ty * bool * string option)) list ->
  Ast.expression ->
  Ast.argument list ->
  (Ast.ident * Ast.argument list) option

val check_call_regular :
  string ->
  function_info ->
  aliases ->
  registry ->
  (Ast.ident * (ty * bool * string option)) list ->
  Ast.expression ->
  Ast.argument list ->
  ty * Ast.expression

val check_closure_defaults :
  string ->
  function_info ->
  aliases ->
  registry ->
  (Ast.ident * (ty * bool * string option)) list ->
  (Ast.ident * (Check_types.ty * bool)) list ->
  (Ast.ident * Ast.type_expr * Ast.expression option) list ->
  unit

val check_recursive_closure :
  string ->
  function_info ->
  aliases ->
  registry ->
  (Ast.ident * (ty * bool * string option)) list ->
  Ast.ident ->
  Ast.closure_decl ->
  Check_types.ty * Ast.expression

val check_closure :
  string ->
  function_info ->
  aliases ->
  registry ->
  (Ast.ident * (ty * bool * string option)) list ->
  Ast.closure_decl ->
  ty * Ast.expression

val check_indirect_call_alias :
  string ->
  function_info ->
  aliases ->
  registry ->
  (Ast.ident * (ty * bool * string option)) list ->
  Ast.expression ->
  Ast.argument list ->
  function_info ->
  ty * Ast.expression

val check_indirect_call :
  string ->
  function_info ->
  aliases ->
  registry ->
  (Ast.ident * (ty * bool * string option)) list ->
  Ast.expression ->
  Ast.argument list ->
  Check_types.ty ->
  ty * Ast.expression

val check_named_indirect_call :
  string ->
  function_info ->
  aliases ->
  registry ->
  (Ast.ident * (ty * bool * string option)) list ->
  Ast.expression ->
  Ast.argument list ->
  (Ast.ident * ty * Ast.expression option) list ->
  ty ->
  ty * Ast.expression

val check_indirect_call_plain :
  string ->
  function_info ->
  aliases ->
  registry ->
  (Ast.ident * (ty * bool * string option)) list ->
  Ast.expression ->
  Ast.argument list ->
  ty ->
  ty * Ast.expression

val check_arity : Ast.ident -> int -> Ast.argument list -> unit
val check_arity_count : Ast.ident -> int -> int -> unit

val check_some :
  string ->
  function_info ->
  aliases ->
  registry ->
  (Ast.ident * (ty * bool * string option)) list ->
  Ast.argument list ->
  ty * Ast.expression

val check_ok :
  string ->
  function_info ->
  aliases ->
  registry ->
  (Ast.ident * (ty * bool * string option)) list ->
  Ast.argument list ->
  ty * Ast.expression

val check_err :
  string ->
  function_info ->
  aliases ->
  registry ->
  (Ast.ident * (ty * bool * string option)) list ->
  Ast.argument list ->
  ty * Ast.expression

val check_plain_args :
  string ->
  function_info ->
  aliases ->
  registry ->
  (Ast.ident * (ty * bool * string option)) list ->
  Ast.argument list ->
  (Check_types.ty * Ast.argument) list

val scheme_var_type_constraint_args :
  function_info -> tyvar -> string -> ty list

val fresh_trait_type_args : trait_info -> Check_types.ty list

val trait_type_args_for_type :
  registry ->
  function_info ->
  trait_info ->
  string ->
  Check_types.ty ->
  Check_types.ty list

val associated_type_replacements :
  function_info ->
  registry ->
  trait_info ->
  string ->
  Check_types.ty ->
  Check_types.ty list ->
  (string * Check_types.ty) list

val check_trait_method_call :
  string ->
  function_info ->
  aliases ->
  registry ->
  (Ast.ident * (ty * bool * string option)) list ->
  Ast.ident ->
  Ast.argument list ->
  (Check_types.ty * Ast.expression) option

val check_function_call :
  string ->
  function_info ->
  aliases ->
  registry ->
  (Ast.ident * (ty * bool * string option)) list ->
  Ast.expression ->
  Ast.ident ->
  Ast.argument list ->
  ty * Ast.expression

val instantiate_function_with_replacements :
  function_info -> function_info * (int * ty) list

val instantiate_function : function_info -> function_info

val check_arguments :
  string ->
  function_info ->
  aliases ->
  registry ->
  (Ast.ident * (ty * bool * string option)) list ->
  function_info ->
  Ast.argument list ->
  Ast.argument list

val check_constructor_value :
  string -> aliases -> registry -> Ast.ident -> ty * Ast.expression

val check_constructor :
  string ->
  function_info ->
  aliases ->
  registry ->
  (Ast.ident * (ty * bool * string option)) list ->
  constructor_info ->
  Ast.argument list ->
  ty * Ast.expression

val check_exception_constructor :
  string ->
  function_info ->
  aliases ->
  registry ->
  (Ast.ident * (ty * bool * string option)) list ->
  constructor_info ->
  Ast.argument list ->
  ty * Ast.expression

val check_expected_args :
  string ->
  function_info ->
  aliases ->
  registry ->
  (Ast.ident * (ty * bool * string option)) list ->
  Check_types.ty list ->
  Ast.argument list ->
  Ast.argument list

val check_enum_constructor :
  string ->
  function_info ->
  aliases ->
  registry ->
  (Ast.ident * (ty * bool * string option)) list ->
  constructor_info ->
  Ast.argument list ->
  ty * Ast.expression

val check_named_payload :
  string ->
  function_info ->
  aliases ->
  registry ->
  (Ast.ident * (ty * bool * string option)) list ->
  enum_case_info ->
  (string * Check_types.ty) list ->
  Ast.argument list ->
  Ast.argument list

val check_record :
  string ->
  function_info ->
  aliases ->
  registry ->
  (Ast.ident * (ty * bool * string option)) list ->
  constructor_info ->
  Ast.argument list ->
  ty * Ast.expression

val check_mixed_record :
  string ->
  function_info ->
  aliases ->
  registry ->
  (Ast.ident * (ty * bool * string option)) list ->
  field_info list ->
  Ast.argument list ->
  Ast.argument list

val module_constructor_target :
  string ->
  registry ->
  (Ast.ident * (ty * bool * string option)) list ->
  Ast.expression ->
  Ast.ident ->
  Ast.ident option

val module_field_target :
  string ->
  registry ->
  (Ast.ident * (ty * bool * string option)) list ->
  Ast.expression ->
  Ast.ident ->
  Ast.ident option

val check_field :
  registry ->
  Check_types.ty ->
  Ast.expression ->
  Ast.ident ->
  ty * Ast.expression

val checked_kind_scheme_var :
  function_info -> Check_types.ty -> string -> tyvar option

val checked_kind_dispatch :
  function_info ->
  Check_types.ty ->
  string ->
  string ->
  Ast.expression list ->
  ty ->
  (ty * Ast.expression) option

val check_binary :
  string ->
  function_info ->
  aliases ->
  registry ->
  (Ast.ident * (ty * bool * string option)) list ->
  Ast.binary_op ->
  Ast.expression ->
  Ast.expression ->
  ty * Ast.expression

val check_unary :
  string ->
  function_info ->
  aliases ->
  registry ->
  (Ast.ident * (ty * bool * string option)) list ->
  Ast.unary_op ->
  Ast.expression ->
  ty * Ast.expression

val check_index :
  string ->
  function_info ->
  aliases ->
  registry ->
  (Ast.ident * (ty * bool * string option)) list ->
  Ast.expression ->
  Ast.expression ->
  ty * Ast.expression

val check_match :
  string ->
  function_info ->
  aliases ->
  registry ->
  (Ast.ident * (ty * bool * string option)) list ->
  Ast.expression ->
  Ast.case list ->
  ty * Ast.expression

val check_block :
  string ->
  function_info ->
  aliases ->
  registry ->
  (Ast.ident * (ty * bool * string option)) list ->
  Ast.statement list ->
  Check_types.ty * Ast.statement list

val checked_function_alias :
  string ->
  aliases ->
  registry ->
  (Ast.ident * (ty * bool * string option)) list ->
  Ast.expression ->
  string option

val check_statement :
  string ->
  function_info ->
  aliases ->
  registry ->
  (Ast.ident * (ty * bool * string option)) list ->
  Ast.statement ->
  Ast.statement * ty * (Ast.ident * (ty * bool * string option)) list

val check_builtin_call :
  string ->
  function_info ->
  aliases ->
  registry ->
  (Ast.ident * (ty * bool * string option)) list ->
  Ast.expression ->
  Ast.ident ->
  Ast.argument list ->
  ty * Ast.expression

val check_declassify :
  string ->
  function_info ->
  aliases ->
  registry ->
  (Ast.ident * (ty * bool * string option)) list ->
  Ast.expression ->
  Ast.argument list ->
  ty * Ast.expression

val check_builtin_call_regular :
  string ->
  function_info ->
  aliases ->
  registry ->
  (Ast.ident * (ty * bool * string option)) list ->
  Ast.expression ->
  Ast.ident ->
  Ast.argument list ->
  ty * Ast.expression

val check_module_attribute : Ast.attribute list -> unit

val check_pattern :
  string ->
  aliases ->
  registry ->
  Check_types.ty ->
  Ast.pattern ->
  (String.t * (Check_types.ty * bool * 'a option)) list * Ast.pattern

val check_pattern_one :
  string ->
  aliases ->
  registry ->
  Check_types.ty ->
  Ast.pattern ->
  (String.t * (Check_types.ty * bool * 'a option)) list * Ast.pattern

val check_named_patterns :
  string ->
  aliases ->
  registry ->
  Ast.ident ->
  Ast.ident list ->
  Check_types.ty list ->
  (Ast.ident * Ast.pattern) list ->
  (String.t * (Check_types.ty * bool * 'a option)) list * Ast.pattern list

val check_constructor_named_pattern :
  string ->
  aliases ->
  registry ->
  Check_types.ty ->
  Ast.ident ->
  (Ast.ident * Ast.pattern) list ->
  (String.t * (Check_types.ty * bool * 'a option)) list * Ast.pattern

val check_constructor_pattern :
  string ->
  aliases ->
  registry ->
  Check_types.ty ->
  Ast.ident ->
  Ast.pattern list ->
  (String.t * (Check_types.ty * bool * 'a option)) list * Ast.pattern

val vector_exhaustive :
  registry -> Check_types.ty list -> Ast.pattern list list -> bool

val check_exhaustiveness_basic :
  registry -> Check_types.ty -> Ast.case list -> unit

val check_exhaustiveness : registry -> Check_types.ty -> Ast.case list -> unit
val matching_literal : Ast.literal -> Ast.case list -> bool

val require_patterns :
  string -> (Ast.case list -> bool) -> Ast.case list -> unit

val non_exhaustive : string -> unit
val diagnostic_of_error : error -> Diagnostic.t
