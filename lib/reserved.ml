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

let name = function
  | ClosedModules -> "closed_modules"
  | ExplicitExposure -> "explicit_exposure"
  | CapabilityCeilings -> "capability_ceilings"
  | CapacityAttenuation -> "capacity_attenuation"
  | ExplicitEffects -> "explicit_effects"
  | PureFunctions -> "pure_functions"
  | OpaqueTypes -> "opaque_types"
  | SecretPublicFlow -> "secret_public_flow"
  | TrustedUntrustedFlow -> "trusted_untrusted_flow"
  | TenantIsolation -> "tenant_isolation"
  | SupplyChainTrust -> "supply_chain_trust"
  | Unseal -> "unseal"
  | Migration -> "migration"
  | PatternMatching -> "pattern_matching"
  | TypeChecking -> "type_checking"
  | NameResolution -> "name_resolution"
  | ContractGeneration -> "contract_generation"
  | CodeGeneration -> "code_generation"

let phase = function
  | ClosedModules
  | ExplicitExposure
  | NameResolution ->
      Phase.NameResolution
  | CapabilityCeilings
  | CapacityAttenuation ->
      Phase.Capabilities
  | ExplicitEffects
  | PureFunctions ->
      Phase.Effects
  | OpaqueTypes
  | TypeChecking
  | PatternMatching ->
      Phase.TypeChecking
  | SecretPublicFlow
  | TrustedUntrustedFlow
  | TenantIsolation ->
      Phase.InformationFlow
  | SupplyChainTrust -> Phase.Trust
  | Unseal
  | Migration ->
      Phase.ModuleExposure
  | ContractGeneration -> Phase.ContractGeneration
  | CodeGeneration -> Phase.CodeGeneration

let diagnostic ?span part =
  Diagnostic.error
    ~code:"E_UNIMPLEMENTED"
    ~message:("reserved for user implementation: " ^ name part)
    ~hints:[ "implement `" ^ name part ^ "`; phase: " ^ Phase.name (phase part) ]
    ?span
    ()
