# Revisão arquitetural da linguagem Pia

## Veredito

**Para o perfil verificado atual, a estrutura é coerente e funciona. Para uma linguagem profissional completa, ainda não é suficiente.**

A escolha de **OCaml + Dune** é apropriada para construir lexer, parser, typechecker, diagnósticos e backend. A separação conceitual

```text
lexer → parser → AST → checker → checked output → backend C99 → runtime
```

faz sentido. Pia já tem APIs `Pia`, `Driver`, `Pia_driver`, `Contract`, `Diagnostic`, `Span`, exposure, módulos incluindo nested modules, contratos `.piai`, CLI, testes e packaging. Novas funcionalidades podem ser implementadas como **libraries Pia** no `stdlib/`, sem inflar o compiler core.

O problema principal não é usar C99. O problema é a implementação estar **concentrada em módulos grandes**, sem IR intermediário, otimização, recovery, GC, ownership ou tooling. Os testes provam correção no **perfil documentado**, não soundness formal nem escalabilidade production-scale.

---

## 1. Estrutura atual

```text
Pia source
  │
  ▼
lib/lexer.ml              tokens, escapes, f-strings, indentação, attributes
  │
  ▼
lib/parser.ml             recursive-descent parser + AST construction
  │
  ▼
lib/ast.ml / ast.mli      syntax + checked expressions + modules + patterns
  │
  ▼
lib/check_driver.ml       registration, modules, exposure, scheme checking
  │
  ▼
lib/check.ml              typechecker + inference + patterns + builtins + calls
  │
  ├──────────────┐
  │              ▼
  │       lib/security_checks.ml   caps + effects + called-function inference
  │       lib/trust_checks.ml      trust checks
  │
  ▼
checked AST + registry
  │
  ├──────────────► lib/contract.ml   deterministic `.piai` JSON
  │
  ▼
lib/cgen.ml               checked AST → C99
  │
  ▼
lib/c_runtime.ml          embedded tagged `PValue` runtime + checked operations
  │
  ▼
cc -std=c99 ...           native executable
```

Orquestração e API:

```text
lib/driver.ml
lib/pia_driver.ml         source loading, dependencies, module registration
lib/pia.ml                check_source / contract_source / build_source
bin/main.ml               check / contract / build / run / version / help
```

Shipped libraries, separadas do core:

```text
stdlib/std_list.pia
stdlib/std_string.pia
stdlib/std_math.pia
stdlib/std_option.pia
stdlib/std_result.pia
```

Packaging:

```text
dune-project
pia.opam
bin/dune
stdlib/dune                 installed shared Pia libraries
dune install
PIA_STDLIB
```

Features básicas de documentação + verificação:

```text
docs/PROFILE.md             perfil realmente implementado vs reservado
docs/                       referência ampla + docs específicos
examples/                   programas executáveis
test/test_pia.ml            regression suite
```

---

## 2. Tamanho atual observado

Medições da revisão:

```text
lib/check.ml       1.841 linhas
lib/check_driver     640 linhas
lib/cgen             915 linhas
lib/parser           916 linhas
lib/c_runtime        705 linhas
test/test_pia      1.358 linhas

total observado   9.232 linhas em lib + lib.mli + bin + test
```

Contagem verificada no checkpoint da revisão. O total não deve ser usado como métrica de qualidade; ele demonstra concentração. Módulos devem ser divididos por responsabilidade, não por tamanho arbitrário.

### Progresso nesta execução

Primeiro incremento estrutural sem mudança semântica:

- `lib/check_error.ml`: `Check_error`, `error`, `current_span`, `fail`, preservando constructor + named args + span + notes + hints.
- `lib/check_types.ml`: `ty`, `tyvar`, constructors `TUnit`, `TBool`, `TInt`, `TFloat`, `TStr`, `TBytes`, `TList`, `TTuple`, `TOption`, `TResult`, `TNamed`, `TFun`, `TVar`, `TError`, `fresh_var`, `fresh_named_var`, `prune`, `occurs`, `unify`, `type_mismatch`, `type_name`.
- `lib/check.ml`: type reexports + aliases preservando `Check.*`, incluindo `Check.Check_error`, `Check.fail`, `Check.TVar`, `Check.TList`, `Check.TFun`, `Check.unify`, `Check.prune`, `Check.type_name`, `Check.fresh_var`, `Check.render_integer_literal` paths restantes.
- No generated-C + contract + checker semantic change; generated C + `.piai` snapshots byte-identical + output igual; exceptions + diagnósticos preservados.
- Regression tests novos para `Check_types`, incluindo inference isolated + interleaved + occurs + rendering + rejected recursive type + public constructors.
- Checks **133 → 138**, failures **0**. Não reivindicar checker reentrant; `Check_types` inference independente testada, global checker spans + unseal + registry permanecem.
- Tamanho atual observado neste incremento: `check.ml` **1.760**, `check_types.ml` **102**, `check_error.ml` **15**, `check_driver.ml` **640**, `cgen.ml` **915**, `parser.ml` **916**. Split parcial, não remoção de responsabilidades.

### Incrementos estruturais adicionais sem mudança semântica

- `lib/check_attributes.ml`: attributes + caps + effects + trust + policy + confirmation + derive + `trust_clause`; reexports `Check.*`.
- `lib/check_literal.ml`: literal validation + integer/float rendering + checked literal conversion; `Check.render_integer_literal` + outros `Check.*` paths preservados.
- `lib/check_patterns.ml`: complete pattern checking + exhaustiveness; `Check_patterns.Make` recebe constructor/type lookup + exposure + type args injetados; reexports `Check.*`.
- `lib/check_pattern_util.ml`: expansion de or-patterns + `cartesian` + `list_to_or` + conversões de list pattern + pattern roots + constructor naming + arity.
- `lib/check_types.ml`: `substitute_type` + `replacements` + `instantiate` + `fresh_type_args`.
- `lib/check_driver_pure.ml`: `collect_defined_names` + `render_type` + `checked_type_name` + `checked_type_to_ast`.
- `lib/check_modules.ml`: recursive nested-module expansion + nested name qualification + own/nested item partitioning; `Check_driver.expand_nested_modules` reexported; checking orchestration permanecem `Check_driver`.
- `lib/check_registration.ml`: `register_module_shell` + `register_type_shells` + `register_functions` + `register_values`; shared scheme + constraint + attribute + exposure helpers; `Check_driver.*` reexports.
- `lib/check_exposure.ml`: `verify_exposed` + `check_exposed_signature` (+ `verify_exposed_signature` alias) + `verify_exposed_types` + `verify_release`; `Check_driver.*` re-exports + APIs.
- `lib/check_function.ml`: `check_function`, `has_return`, `checked_function`; parameter defaults + scan-order + checked block + return inference + scheme-var checks + registry updates; `Check_driver.*` re-exports.
- `lib/check_imports.ml`: `register_import`; target/alias resolution + name existence + exposure + unseal/legacy + diagnostic + `aliases.Check.names` + `aliases.Check.type_names`; `Check_driver.register_import` re-export.
- `lib/check_values.ml`: `checked_value`, `register_values`, `check_value`, `check_values`, `dummy_function`; value expression checking + type unification + `Check.prune` + registry replacement + source filtering; `Check_driver.*` re-exports.
- `lib/cgen_names.ml`: identifier mangling + generated names + C string/byte escaping + number cleanup + constructor keys; emission permanece `Cgen`.
- `lib/cgen_literals.ml`: `literal_string` + `gen_literal`, unit + bool + integer + float + string + bytes rendering; injected `temp` + `emit`; `Cgen` re-exports; literal order + generated C unchanged.
- `lib/cgen_patterns.ml`: complete recursive `emit_pattern`; literal/constructor/record/enum/exception/list/rest/tuple/or + nested matching + generated bindings + guard callbacks; injected `temp` + `emit` + `literal_string`; `Cgen.emit_pattern` re-export; output + evaluation + diagnostic behavior unchanged.
- `lib/parser_attributes.ml`: attribute name + payload splitting; parsing permanece `Parser`.
- `lib/parser_types.ml`: recursive type parsing + type args + type params + constraints + `where` + trait type params; injected token/state ops; `Parser` re-exports + aliases; expression-default `parse_params` permanece `Parser`.
- Checks **466**, failures **0**; generated C + `.piai` + output igual; generated C + contract snapshots byte-identical nos checkpoints automatizados + checks de reproducibility.
- Verificação deste incremento: `dune build` + `dune test --force`; comparações `cmp` byte-for-byte de generated C + contract para `examples/hello.pia`, `examples/nested_modules.pia`, `examples/generic.pia`, `examples/matching.pia`, `examples/mutation.pia`; `pia run examples/hello.pia`.
- ASan + UBSan para `examples/hello.pia`, `examples/nested_modules.pia`, `examples/generic.pia`, `examples/matching.pia`, `examples/mutation.pia` com `detect_leaks=0`: sem diagnósticos runtime. Não reivindicar leak checking.
- `cc -std=c99 -Wall -Wextra -Werror -pedantic` para generated C de `examples/hello.pia` **não** passa: warnings pré-existentes `P_DICTIONARY`, unused generated dispatch params + runtime helpers; permanece gap §4.5, não marcar verificado.
- Não reivindicar conclusão de Typed HIR/MIR + optimization + runtime extraction + GC/ownership + test matrix + packaging; permanecem recomendações §4 + §6 + §7.

---

## 3. O que está correto

### 3.1. Arquitetura mínima sólida

- Camadas fundamentais estão separadas.
- AST pública possui interface `.mli`.
- `Diagnostic`, `Span`, `Source_file`, `Result_ext`, `Phase`, `Pipeline` são independentes.
- `Lexer`, `Parser`, `Check`, `Cgen`, `Contract`, `Driver` têm responsabilidades nomeadas.
- Checking separa sintaxe de verificação.
- Backend recebe checked output, não source bruto.
- Contract é independente do backend.
- Pia pode evoluir sem dependências externas OCaml.
- Backend C99 reduz complexidade de LLVM/Wasm e facilita inspeção de generated C.
- Gerado C pode ser compilado por `cc`.
- Runtime `PValue` type-erased suporta records, enums, exceptions, tuples, lists, closures, generic functions e type-erased dispatch.
- Shared `PValue *` cells suportam closure mutation + nested + returned closures.
- Memory-size checks, checked allocation, checked construction, checked matching, checked integer arithmetic, checked conversion, checked bounds foram implementados.
- Strings + bytes preservam comprimento + NUL; sem truncation.
- Modules closed-by-default, `#[expose]`, constructor/type exposure, imports + aliases, nested modules, `.piai`, trust/cap/effect scans estão testados no perfil atual.

### 3.2. Features verificadas

- conditional expression
- lists, tuples, records, enums, `option`, `result`, bytes
- recursive patterns + named payload + shared or-patterns + guards + exhaustiveness
- match arm value + return + raise + `try`
- `let`, `let mut`, shadowing, mutation
- field, nested field, list-index assignment
- `while`, `for`, `if/elif/else`, `match`
- first-class checked top-level functions + `fn` closures
- nested + returned closures + independent environments + shared mutation
- match/loop/try captures + shadowing + conditional + higher-order calls
- user-defined **generic functions** `def id[T]...`, per-call type vars, recursion, nested type usage, exposure, contract `type_params`
- user-defined **generic records + enums** `record Box[T]`, `enum Choice[T]`, inference + construction + matching + fields + shared OR + exhaustiveness + recursive payloads + contract + generated-C + exposure
- transparent type aliases + opaque nominal types
- nested modules + namespaced type/function/constructor/value + `Inner.Deep`
- `try/case`, exception payloads + rethrow + nested + shared or-patterns + `return`
- `panic`, `assert`, checked `raise` distinctions documented
- caps + effects + trust + minimal IFC + `declassify`
- source snippets + `^`, notes + hints + stable `E_*`
- pure shipped library functions in `stdlib`
- `.piai` deterministic JSON + reproducibility + exposure filtering + origin + SHA-256 + type deps

### 3.3. Verificação registrada

```text
dune test --force
CHECKS=466
FAILURES=0
all tests passed
```

Verificação adicional registrada no perfil atual + incremento atual:

```text
AddressSanitizer + UndefinedBehaviorSanitizer  → no reported diagnostics
contract_reproducible=true                     → byte-for-byte `cmp`
contract_json_valid=true
pia check examples/hello.pia                   → ok
pia run examples/hello.pia                     → hello, pia
pia run examples/nested_modules.pia            → checked output
pia version                                    → 0.1.0
artifacts=clean
comment-policy=ok
```

Limitações para sanitizers: `detect_leaks=0`, porque memória permanece até process exit; isso não prova reclamation. ASan/UBSan testam memory errors + UB, não todas invalid semantics. Não há claim de valgrind, fuzzing exaustivo, sanitizer certification ou prova formal.

### 3.4. Documentação

`docs/PROFILE.md` distingue implementado vs reservado. `docs/FEATURES`, `docs/GRAMMAR`, `docs/COMPILER`, `docs/EXAMPLES`, `docs/MODULES`, `docs/SECURITY`, `docs/CONTRACT`, `docs/CHECKING`, `docs/LANGUAGE` contêm referências amplas. Em conflito, **`docs/PROFILE.md` + testes + exemplos** descrevem comportamento verificado.

Política de comments preservada: comments explicam **por quê**, nunca **o quê**; código legível; Pia comments `#`; generated C não contém comments; nenhum comment OCaml adicionado.

---

## 4. Problemas + lacunas

### 4.1. `lib/check.ml` é grande demais

Um único módulo contém, em conjunto com `check_driver`, responsabilidades que merecem separação:

- registration de tipos/funções/valores/módulos;
- name resolution + ancestor lookup + aliases;
- type inference + unification;
- type scheme instantiation;
- builtins;
- call argument ordering + named/default args;
- records + enum construction;
- pattern checking + reordering + exhaustiveness;
- match arm typechecking;
- closures;
- exceptions;
- `try`;
- field + index target checking;
- exposed checks;
- module call rewriting.

Separação recomendada:

```text
types.ml
type_infer.ml
name_resolve.ml
patterns.ml
exhaustiveness.ml
modules.ml
effects.ml
trust.ml
builtins.ml
closures.ml
diagnostic_render.ml
```

`check_driver` deve registrar e orquestrar, não repetir responsabilidades. `check` deve permanecer typechecking, não ser central registry + generated rewriting + module logic + policy logic sem limites.

### 4.2. Checked AST → C sem HIR/MIR

Checked AST → C é aceitável para bootstrap, mas limita evolução. Falta:

```text
Typed HIR
  → desugaring
  → evaluation-order normalization
  → closure conversion
  → monomorphization ou type erasure checked
  → MIR / SSA
  → optimization
  → backend
```

Sem camada intermediária, recursos como matching, evaluation order, shared cells, exception restoration, generated C correctness e generated OR expansion são distribuídos entre checker + `Cgen` + runtime. Novo backend exigiria reimplementar traversal + checks + emission. Otimização + diagnósticos source-level + source maps são mais difíceis.

### 4.3. Runtime C dentro de string OCaml + runtime por executável

Atualmente `C_runtime.source` emite runtime + programa em cada generated `.exe.c`. Melhor:

```text
runtime/pia_runtime.c
runtime/pia_runtime.h
```

Benefícios:

- versionar runtime C separadamente;
- testar runtime C independentemente;
- emitir só `pia_init_*`, `pia_fn_*`, `pia_ctor_*`, `main`;
- instalar runtime no package;
- debug source maps;
- reduzir generated C + rebuild time;
- testes C99 puros + sanitizers separados;
- mais fácil Windows/macOS/Linux testing.

### 4.4. Memory + lifetime

Seguro no perfil checked, mas não memory safe global.

```text
no GC
no free
allocations remain valid until process exit
captured cells retained
returned closures retain cells
long-running programs can leak
no implicit resource reclamation
`errdefer` does not reclaim resources
`finally` does not reclaim memory
```

Em comparação com Go, OCaml, Rust, Java, Koka e outros runtimes, falta reclamation + resource management. Professional runtime precisaria **GC ou ownership/arena + explicit scope**, independente de exception restoration.

**Checked** atualmente inclui checked arithmetic + checked allocation + checked size + checked bound + checked cast + checked tag + checked construction; isso não equivale a leak-free. Sanitizer `detect_leaks=0` não testa leak checking.

### 4.5. C portability + rigor

Verificado no target atual com generated C99. Para production:

- compile generated C com `-Wall -Wextra -Werror -pedantic`, não só `cc -std=c99 -O2`;
- run sanitizer matrix ASan + UBSan + `-fno-sanitize-recover`;
- fuzz lexer/parser/checker + generated-C inputs;
- test Linux/macOS/Windows + C compilers GCC/Clang/MSVC/MinGW;
- verify `long long >= 64` + `size_t` + `ptrdiff_t`, `snprintf`, `strtoll`, `isfinite`, `setjmp`, `errno`, `SIZE_MAX`;
- verify `long long` + `int64_t` + runtime integer type alignment;
- test locale independence + `\0` + invalid UTF-8;
- test `LONG_MIN`, `LLONG_MIN`, `LLONG_MAX`, overflow/underflow;
- test allocation failure injection;
- test generated identifier mangling + keyword escaping + Unicode names if added;
- verify generated C reproducibility + no uninitialized reads + aliasing;
- test optimized + debug + sanitizer + release modes;
- document C99 extension vs strict conformance.

### 4.6. Soundness + typechecker details

Não há prova formal. Conhecidas fronteiras:

- user-defined generic records + enums + exception + opaque + transparent alias implementados no perfil verificado; constructor syntax separada `Constructor[T](...)` ausente;
- generic `def` suporta constraints mínimas `T: Ordered`, `T: Eq`, `T: Num`, `T: Show`, `T: Clone`; syntax inline `[T: Kind]` + `where T: Kind, U: Kind`, `where X: Trait[int]`, `where X: Trait[T]`; `where` + checked type args implementado + propagation + inference + conflicts + generated-C + contract; records + enums + opaque + transparent alias + exception permanecem unconstrained; **checked-kind runtime dictionaries** `Ordered`, `Eq`, `Num`, `Show`, `Clone`, `PiaDict` + `P_DICTIONARY` + shared `PiaDict` per type param + trait + checked kind + concrete type keys + rendered type args + matching keys + generated checked-kind type-param dispatch + generated concrete checked-kind dispatch entries + caller forwarding + alias + shadowing + per-call dictionary inference + generated-C + contract + reproducibility; **checked user-defined traits** `trait`, `trait Container[T]`, `impl`, `impl Container[int] for list[int]`, `Self`, métodos + `where T: Trait`, registration + checked type args + type arity + conflicts + method resolution + checked impls + dispatch generated-C + contract; **partial checked associated types** `type Item`, `Self::Item`, `X::Item`, `type Item = ...` in impls, projection type checking + impl matching + per-call inference + generated-C rewriting + contract + reproducibility; shared `PiaDict` per type param + trait + checked kind + per-method concrete dispatch targets + caller forwarding + first-class aliases `let f = typed_arg; f(...)` + alias chains + shadowing + per-call dictionary inference + type-param inference para `X: Container[T]`, `X: Container[U]`, `X: Container[int]`, `X: Container[str]`, `X::Item`; no `Self` type args + associated-type GATs + associated type defaults + associated-type constraints + generic methods + defaults + supertraits + implications + constraint alternatives + custom checked kinds + full typeclass + full trait type-arg inference + full typeclass runtime dictionaries + coherence + specialization;
- variance, higher-kinded types, generic constructors, specialization ausentes;
- match exhaustiveness em padrões complexos permanece conservadora; lista recursiva `[]` + Cons + rest + nested OR + payloads + later-column + exact lengths implementada;
- pattern scope + output type details exigem auditoria contínua;
- inference usa type variables mutáveis + `prune` + `unify`; esquemas genéricos exigem verificação de variáveis constrained;
- spans podem apontar item, não subexpressão;
- diagnostic output não é multi-error recovery;
- suggestions + autofix + LSP-grade rendering ausentes;
- checker `fresh_var`, `current_span`, `unseal_modules` e outros estados mutáveis podem impedir reentrancy + thread safety;
- checker output + type inference devem ter regression suites separados por componente;
- no separate compilation + stable interface output for `.piai`, além contract, independente `.cmi` equivalent.

### 4.7. Exceptions + resource safety

Implementado `try/case`, `finally`, payloads + nested + shared patterns + `return` + `raise` + rethrow + nested try + shared cells + generated-C + sanitizer. `finally` runs on normal + `raise` + rethrow + `return` + nested; return/raise inside `finally` replace pending control flow. Limitações:

- C `setjmp` + `longjmp`, não C++ exception + RAII;
- `errdefer` implemented but no resource reclamation;
- no implicit resource cleanup; `finally` only runs generated finalizer blocks;
- only Pia `raise`; `panic`, assertion, runtime checks, allocation failure + uncaught `raise` abortam;
- no `try` catching runtime checks;
- no `fail` handler for runtime checks;
- no exception type checking + handler exhaustiveness beyond implemented;
- no async exceptions;
- no `exception` payload names + named matching details beyond implemented;
- aliasing + shallow-copy `PValue` + nested mutation require semantic audit;
- no safe suspension/resumption.

### 4.8. Tooling

`pia check --json` implementado: diagnostic JSON `Diagnostic.render_json`, success `[]`, checker + parser + lexer + `E_IO` + `E_USAGE`, reproducible ordering + escaping; no multi-error recovery. `pia test [file-or-directory]` implementado para test programs; discovery `*_test.pia`, `*.test.pia`, `test_*.pia`, generated artifact cleanup. No test_* function discovery. `pia test --snapshot` + `pia test --update-snapshots` verify + update exact-output `.snap` snapshots.

Implemented minimal tooling:

```text
pia fmt                 safe whitespace formatting; `--check`, `--write`
pia doc                 checked contract rendered as Markdown
pia repl                simple checked expression REPL
pia new                 `main.pia` scaffold
pia clean               generated Pia artifact removal
pia watch               `check` / `build` / `run` / `test`; `--once`
pia explain             registered diagnostic-code explanations
```

Ainda ausente/ainda básico:

```text
pia fmt full pretty-printer + re-indent + syntax reformatting
pia doc comments + rich HTML/LSP + schema version
pia repl persistent bindings + multi-line + imports + async
pia new packaging scaffold + registry
pia watch recursive directory watch + incremental rebuild
LSP
incremental build
cache
debugger
source maps
pia explain autofix + full diagnostic recovery
```

Tests atualmente são checks em `test_pia.ml` + custom `check`, não suíte modular:

```text
unit/
integration/
generated_c/
sanitizer/
snapshot/
property/
contract/
modules/
diagnostics/
cli/
release/
```

### 4.9. Security

Caps + effects + trust + conservative minimal IFC, não full professional security.

Ausente:

```text
full secret/trusted/untrusted/tenant IFC
SafeHtml
TrustedSqlString
UrlTrusted
ShellCommand
FilePathSafe
Key
AuthorizationProof
TenantScoped
cryptographic signature verification
real package signing + trust roots + revocation + rotation
real allowlist/source checks
require hash full verification
no_public_secret + no_tenant_leak + explicit_declassify completos
explicit_unsafe + explicit_migration proof obligations completos
runtime capability grants + attenuation
RootCapability derivation
no_ambient_capabilities hard enforcement em todos profiles
```
Full security boundary requires auditing not just checker syntax but generated runtime + imports + FFI + memory + concurrency + effects.

### 4.10. Async + concurrency

- async/spawn runtime ausente;
- `#[effect: async/spawn]` não implica runtime handlers;
- no concurrency in generated runtime;
- compiler itself not designed reentrant/thread-safe;
- no cancellation + structured concurrency + channels + actors + `async fn` + await;
- no atomic + lock + scheduling semantics.

### 4.11. Package + portability + release

Existem `pia.opam`, `dune install`, shipped libraries, `PIA_STDLIB`, `find_stdlib_module`, local precedence, packaging build. Ausente:

```text
registry
versioned package name
lockfile
semver checks
vendoring
package cache
offline mode
release signing
trust verification
API breaking change checks
stable ABI
stable generated-C runtime version
schema migration
cross-platform packaging
Windows/macOS install
PIA_HOME + PIA_PATH robust discovery
PIA_STDLIB + repo + exe + system testing matrix
```

### 4.12. Nested modules details

Implementados namespaces + recursive nested + exposure + imports + generated-C + contract. Limitações:

- no `pub`, `pub(crate)`, `pub(super)`, `pub(root)`, `sealed`, `friend`;
- no `reexport` completo;
- no `from Outer.Inner import *` completo;
- no `module` alias `from Outer.Inner as M`, além imported member aliases;
- no `open`/`use`;
- no nested module contract recursive output no root `.piai`, além checked nested contracts;
- attribute placement precisa disciplina; `#[expose]` inside `module`, ou before non-module item, não combinar `expose` duplicado;
- generated name mangling não revalidar para toda evolução de nomes;
- nested scope ancestor lookup + shadowing testado no perfil atual.

### 4.13. Scaffolds + dead architecture

`Reserved`, `Phase`, `Pipeline`, `Result_ext`, `Phase.all`, scaffold infrastructure existem. Para production, remover ou integrar reservados, não manter duas arquiteturas. `Pipeline` simples não deve ser confundido com compiler pipeline real. `Reserved` não deve implicar features verificadas. `docs/` amplo não deve ser lido como implementação; `docs/PROFILE` é autoridade.

---

## 5. Comparação com outras linguagens

| Linguagem | Ponto de comparação | Diferença relevante |
|---|---|---|
| **OCaml** | Frontend em OCaml, recursive-descent, checked AST, pattern matching, modules, inference, shipped libraries, Dune | OCaml separa typedtree/lambda/Cmm + GC + robust separate compilation + `.cmi/.cmo`; módulos + functors + `Result`, `Set`, `Map`, `Seq`; Pia é menor + checked subset + C backend + retained memory |
| **Go** | Linguagem simples + generated native + packages + runtime + tooling | Go usa SSA + optimizing backend + GC + `go test`, `go fmt`, `go vet`, `go doc`, package loader; Pia no optimization + registry + GC |
| **Rust** | Checked runtime + typecheck + first-class + match + safe construction + no raw pointers in checked Pia | Rust usa HIR/MIR + LLVM + monomorphization + traits + borrow check + `rustfmt`, `clippy`, `rustdoc`, Cargo; Pia no ownership + full traits + reclamation + optimizer; minimal checked traits |
| **Zig** | C backend + checked arithmetic + checked allocation + explicit `raise` + `try`, no hidden runtime allocation in Pia | Zig usa `comptime`, error unions + `errdefer`, test in language, allocator model + multi backend + optimization; Pia `errdefer`, no `comptime`, GC but allocations retained |
| **Haskell/GHC** | Type inference + ADT + pattern + closures + immutable shared cells for Pia `let`, generic functions | Haskell typeclass constraints + full HM + Core + optimizer + GC + laziness; Pia checked `Ordered` `Eq` `Num` `Show` `Clone` + minimal user-defined traits + strict + no full polymorphism |
| **Elm** | Small checked language + diagnostic + immutable + ADT + matching + closures + inference | Elm generated JS + enforced architecture + pure no runtime exceptions; Pia caps/effects + exceptions + generated C + mutable cells |
| **Gleam** | Type inference + ADT + pattern + modules + shipped libs + `gleam test`, `gleam fmt`, `gleam docs`, packages direction | Gleam BEAM + JS + OTP + trait-free inference + generated docs; Pia only native C + conservative memory |
| **Koka** | Explicit caps/effects + exceptions + closures + generated native direction | Koka effect handlers + effect inference + `fip`, async + linear + optimized backend; Pia conservative checks + `errdefer` + no handler runtime + no resource reclamation |
| **Roc** | Checked functional + inference + ADT + pattern + platform + generated native + type erasure pieces | Roc abilities + platform separation + runtime memory + optimizer + package; Pia no full abilities + no platform separation |
| **Lean** | Checker + pattern matching + namespaces + recursion + modules | Lean dependent types + proofs + macros + `elab` + generated code; Pia much smaller |
| F* | Caps + IFC + trust + verification direction | F* dependent refinement + SMT + ST + proof; Pia explicitly conservative checked profile |
| **Carp** | Ownership-oriented Lisp + C output + generated runtime direction | Carp memory management + C emission + Lisp macros; Pia typechecked syntax + no macros + no ownership |
| **Cyclone/Rust safe C alternatives** | Checked memory + C interoperability direction | Pia checked safe subset + no raw pointers in checked Pia + retained memory, not checked arbitrary C |

**Conclusão comparativa:** Pia não copia nenhuma linguagem. Ele se parece mais com compiladores pequenos **OCaml/Zig/Gleam** em estrutura, mas runtime + profile atual é mais simples. Em robustez, está atrás de OCaml/Rust/Go/Haskell/Gleam/Zig para produção; em minimalidade + verificação explícita + contract + caps + IFC conservador + generated-C inspection, tem pontos próprios.

---

## 6. Arquitetura recomendada

Manter a direção, reorganizar antes de acrescentar mais syntax.

```text
pia/
├── compiler/
│   ├── frontend/
│   │   ├── lexer/
│   │   ├── parser/
│   │   ├── ast/
│   │   └── diagnostic/
│   ├── semantic/
│   │   ├── resolve/
│   │   ├── types/
│   │   ├── infer/
│   │   ├── patterns/
│   │   ├── modules/
│   │   ├── exposure/
│   │   ├── effects/
│   │   └── trust/
│   ├── middle/
│   │   ├── hir/
│   │   ├── closure/
│   │   ├── mir/
│   │   ├── passes/
│   │   └── optimize/
│   ├── backends/
│   │   ├── c99/
│   │   ├── llvm/        # opcional
│   │   └── wasm/        # opcional
│   └── contract/
├── runtime/
│   ├── pia_runtime.c
│   ├── pia_runtime.h
│   ├── gc.c             # se aplicável
│   └── tests/
├── stdlib/
├── tests/
│   ├── unit/
│   ├── integration/
│   ├── generated_c/
│   ├── sanitizer/
│   ├── snapshot/
│   ├── property/
│   ├── contract/
│   ├── modules/
│   ├── diagnostics/
│   └── cli/
├── docs/
├── examples/
└── packaging/
```

Repo atual pode migrar incrementalmente, preservando `Pia`, `Driver`, `Contract`, `.piai`, generated C + testes. Splitting modules pode ocorrer primeiro sem mudança semântica. HIR/MIR + runtime extraction devem ser changes com snapshot tests + sanitizer.

---

## 7. Prioridades

### Curto prazo

1. **Estabilizar soundness + testes**; rodar checker tests + match + modules + closures + generics + effects + numeric + runtime.
2. **Snapshot** contract `.piai`, generated C, diagnostic, output; reproducibility.
3. **Compile warnings `-Wall -Wextra -Werror`** + sanitizers + fuzz minimal.
4. **Modular in-repo test suites + snapshots**, preserving `pia test`.
5. **Formatter `pia fmt` + stable human diagnostic rendering**, preserving `check --json`; currently safe whitespace formatting only.
6. **Consolidar documentação `PROFILE`** contra testes automaticamente.

### Arquitetura média prazo

1. Split `Check`, `Check_driver`, `Cgen`, `Parser`.
2. Mover `C_runtime.source` para runtime C real + header.
3. **Typed HIR** + evaluation order + desugaring + closure conversion.
4. **MIR** + optimization + source maps.
5. **GC ou ownership/arena + resource reclamation.** `errdefer` implemented.
6. **Resource reclamation + further exception-safe resource handling.**

### Linguagem

1. **Generic records/enums + transparent aliases + opaque + minimal `Ordered`, `Eq`, `Num`, `Show`, `Clone`; full type constraints.**
2. **Opaque + alias + nested module export refinements.**
3. **Full match patterns** + full recursive exhaustiveness. Named record + exception + enum matching + list rest `[a, ...rest]` + nested shared OR supported.
4. **Richer function types + optional indirect dispatch**. Named `fn` args + mixed + reorder + checks + first-class constructors/builtins + partial + optional `fn` params + evaluation order + `let rec` implemented; named + optional *indirect* separate remain.
5. **Full secret/trusted/untrusted/tenant IFC + `SafeHtml`, `TrustedSqlString`, `UrlTrusted`, `ShellCommand`, `FilePathSafe`.**
6. **Cryptographic trust + package signing + allowlist + trust roots + revocation.**
7. **Async/spawn + concurrency**, somente com effects + ownership decisions.
8. **Full `unsafe`, `migration`, `legacy`, `release` proof obligations.**
9. **FFI** safe boundary + C interop + checked serialization + ABI.

### Packaging + tooling

1. **Package registry + lock + vendor + semver.**
2. **Versioned `.piai`, contract diff + schema migration.**
3. **LSP + formatter + docs + REPL**, preserving `pia test`.
4. **Incremental build + cache.**
5. **Releases + signing + binaries + multi-platform packaging.**
6. **Cross-platform test matrix.**

### O que não recomendar agora

- pular direto para LLVM/Wasm sem HIR/MIR;
- remover C99 sem substituto verificado;
- pular ownership se GC/arena não for decisão;
- chamar reserved features “implemented”;
- reescrever tudo em outra linguagem sem snapshot + sanitizer + contract reproducibility;
- implementar mais syntax antes de split checker + test matrix;
- interpretar no comments `(*` output as proof no C comments inside generated runtime unless separately checked.

---

## 8. Resposta direta

A estrutura **faz sentido**. Não é arquitetura arbitrária nem scaffold vazio. A evolução atual demonstra que checker + generated-C + runtime + contracts + modules + closures + generic functions podem conviver no perfil verificado.

Mas a resposta honesta é **“correto para Pia verificada, não ainda pronto para production-scale”**. A melhoria mais importante agora não é adicionar mais recursos de sintaxe; é:

```text
refatorar Check
introduzir IR
separar runtime
consolidar testes
hardening + reproducibility
packaging + diagnostic + memory
```

Preserve os checks atuais + contract snapshots + sanitizer + examples como rede de segurança. Compare com OCaml, Rust, Go, Gleam, Zig, Koka e Haskell, mas escolha metas por **requisitos Pia**, não por imitar outra linguagem.

---

## 9. Estado autoritativo

- `docs/PROFILE.md`: implementado vs reservado
- testes + examples: comportamento verificado
- `docs/ARCHITECTURE_REVIEW.md`: esta revisão arquitetural
- `README.md`: guia do perfil atual
- `docs/COMPILER.md`, `docs/CHECKING.md`, `docs/FEATURES`, `docs/GRAMMAR`, `docs/EXAMPLES`: referência ampla, nem tudo implementado

**Nenhuma feature reservada deve ser tratada como implementada por existir keyword, constructor AST, attribute registration ou documentação aspiration.**
