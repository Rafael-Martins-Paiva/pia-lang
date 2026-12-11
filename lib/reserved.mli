type part =
  | ClosedModules
  | ExplicitExposure
  | CapabilityCeilings
  | CapacityAttenuation
  | ExplicitEffects
  | PureFunctions
  | OpaqueTypes
  | SecretPublicFlow
  | TrustedUntrustedFlow
  | TenantIsolation
  | SupplyChainTrust
  | Unseal
  | Migration
  | PatternMatching
  | TypeChecking
  | NameResolution
  | ContractGeneration
  | CodeGeneration

val name : part -> string
val phase : part -> Phase.t
val diagnostic : ?span:Span.t -> part -> Diagnostic.t
