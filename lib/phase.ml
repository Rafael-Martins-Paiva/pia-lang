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

let name = function
  | Lexing -> "lexing"
  | Parsing -> "parsing"
  | NameResolution -> "name_resolution"
  | TypeChecking -> "typecheck"
  | ModuleExposure -> "module_exposure"
  | Capabilities -> "capabilities"
  | Effects -> "effects"
  | Trust -> "trust"
  | InformationFlow -> "information_flow"
  | Linearity -> "linearity"
  | ContractGeneration -> "contract"
  | CodeGeneration -> "codegen"

let all =
  [
    Lexing;
    Parsing;
    NameResolution;
    TypeChecking;
    ModuleExposure;
    Capabilities;
    Effects;
    Trust;
    InformationFlow;
    Linearity;
    ContractGeneration;
    CodeGeneration;
  ]
