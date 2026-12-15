type t =
  | Lexing
  | Parsing
  | NameResolution
  | TypeChecking
  | ModuleExposure
  | Capabilities
  | Effects
  | Trust
  | InformationFlow
  | Linearity
  | ContractGeneration
  | CodeGeneration

val name : t -> string
val all : t list
