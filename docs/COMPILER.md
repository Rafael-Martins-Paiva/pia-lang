# Pia — Esqueleto de compilador em OCaml

> Implementação ativa em OCaml/Dune.  
> Perfil verificado + C99 + runtime: [`PROFILE.md`](PROFILE.md); itens avançados abaixo permanecem referência.

---

## 1. Escopo

Pia é uma linguagem-alvo chamada **Pia**; o compilador é escrito em **OCaml**. Este documento descreve a arquitetura recomendada. O perfil verificado + C99 + runtime implementado está em [`PROFILE.md`](PROFILE.md).

Objetivos iniciais:

```text
frontend → AST → verificação estática → código C
```

Sem otimização, macros, IDE, LSP, formatter, docgen, generics amplos, incremental build, LLVM ou Wasm no início.

---

## 2. Pipeline

```text
texto
  → Lexer
  → tokens
  → Parser
  → AST
  → name resolution
  → Typecheck
  → TAST
  → linearity check
  → capability check
  → effect check
  → trust check
  → IFC check
  → codegen C
  → runtime C
  → executável
```

Nem todos os checks precisam ser passos separados no início. Podem viver dentro de `typecheck`, mas as **fronteiras conceituais** devem ficar claras. Cada passe pode ser testado isoladamente.

Ordem sugerida:

1. `span`, `diagnostics`;
2. `lexer`;
3. `ast`, `parser`;
4. `name_resolution`;
5. `typecheck` básico;
6. `tast`;
7. `capabilities`;
8. `effects`;
9. `trust`;
10. `ifc`;
11. `linearity`;
12. `contract`;
13. `codegen_c`;
14. `driver`.

Linearidade pode vir antes ou depois de typecheck, mas precisa rodar sobre árvore tipada ou parcialmente tipada. Capacidades, efeitos, trust e IFC precisam saber tipos e nomes resolvidos. Verificação de `#[expose]` pode ocorrer na construção do `module_env`.

---

## 3. Estrutura inicial recomendada

```text
pia/
├── dune-project
├── README.md
├── bin/
│   └── main.ml                 # entrada da CLI; chama Driver
├── compiler/
│   ├── pia.ml                  # API pública do compilador
│   ├── pia.mli
│   ├── span.ml                 # arquivo, linha, coluna, offsets, trecho
│   ├── diagnostics.ml          # erros/warnings, renderização, sugestões
│   ├── token.ml                # tokens
│   ├── lexer.ml                # scanner
│   ├── lexer.mli
│   ├── ast.ml                  # árvore sintática
│   ├── parser.ml               # parser
│   ├── parser.mli
│   ├── name_resolution.ml      # ambiente interno/exposed, escopos
│   ├── typecheck.ml            # checador de tipos
│   ├── typecheck.mli
│   ├── tast.ml                 # árvore tipada
│   ├── linearity.ml            # disciplina linear/capacidades consumíveis
│   ├── capabilities.ml         # #[cap], envelope, caller `with`, atenuação
│   ├── effects.ml              # #[effect], pure/io/net/fs/rng...
│   ├── trust.ml                # #[trust], signed/hash/allowlist/require
│   ├── ifc.ml                  # #[data], secret/public, trusted/untrusted, tenant
│   ├── modules.ml              # módulos, #[expose], contratos
│   ├── contract.ml             # contrato público .piai / .mli
│   ├── codegen_c.ml            # geração C
│   └── driver.ml               # orquestração pipeline
├── test/
│   ├── lexer_tests.ml
│   ├── parser_tests.ml
│   ├── typecheck_tests.ml
│   ├── capability_tests.ml
│   ├── effect_tests.ml
│   ├── trust_tests.ml
│   ├── ifc_tests.ml
│   ├── linearity_tests.ml
│   └── codegen_tests.ml
├── examples/
│   └── *.pia
└── docs/
```

A estrutura acima descreve o destino recomendado. O layout atual (ADR 0001) é `compiler/frontend/` (`Ast`, `Span`, `Source_file`, `Diagnostic`, `Lexer`, `Parser`), `compiler/semantic/` (`Checker` + `Check_*`), `compiler/middle/` (`Hir`, `Mir_*`), `compiler/backends/c99/` (`Cgen_*`), `compiler/contract/`, `Driver`/`Loader` em `compiler/`, a fachada pública `Pia` e a CLI em `bin/main.ml` + `bin/cli_<comando>.ml`. Os antigos `Result_ext`/`Pipeline`/`Phase`/`Reserved` foram removidos (ver `docs/adr/0001-incremental-restructure.md`).

---

## 4. OCaml `.ml/.mli`

- `.ml` implementação;
- `.mli` interface;
- cada arquivo `.ml` pode ser um módulo OCaml;
- `.mli` limita exposição do módulo OCaml que implementa o compilador;
- `module` e `module type` podem modelar namespaces;
- `Functor`, `Map`, `Set`, `Hashtbl` podem apoiar escopos;
- `Result`, `Option`, `Format`, `Printexc` úteis;
- `ocamllex` ou lexer próprio;
- `menhir`, `ocamlyacc` ou parser próprio;
- `ppx` só quando justificado.

Pia em si pode reusar o mecanismo OCaml `.mli` como inspiração; seu `#[expose]` é mais centralizado e carrega metadados extras.

---

## 5. Responsabilidade por arquivo

### `span.ml`

```ocaml
type pos = { line : int; column : int; offset : int }
type t = { file : string; start_pos : pos; end_pos : pos }
```
- arquivo;
- linha/coluna;
- offsets;
- trecho;
- combinação de spans;
- renderização com contexto.

### `diagnostics.ml`

```ocaml
type severity = Error | Warning
type diagnostic = {
  severity : severity;
  code : string;
  span : Span.t option;
  message : string;
  notes : string list;
  hints : string list;
}
```
- erros e warnings;
- códigos estáveis;
- multi-span;
- colorização opcional;
- sugestões;
- renderização humana;
- formato machine-readable.

### `token.ml`

Tokens:

```text
ident
int
float
string
bytes
keyword
attribute #[...]
punctuation
EOF
```

Exemplos de keywords:

```text
def record enum match case if else while for return
from import as with raise try exception module
pure secret public unsafe let mut type
```

Atributos `#[expose]`, `#[cap]`, `#[effect]`, `#[trust]`, `#[data]`, `#[policy]`, `#[confirm]`, `#[derive]` podem ser tokens próprios ou atributos parseados no parser.

### `lexer.ml`

- UTF-8;
- comentários `#`;
- strings, f-strings, bytes;
- números;
- identificadores `_nome`;
- keywords;
- attributes;
- posições;
- escaping;
- EOF;
- erros léxicos com span.

### `ast.ml`

```ocaml
type module_ = {
  name : string;
  expose : expose list;
  cap : capability list option;
  effects : effect list;
  trust : trust option;
  policy : policy list;
  items : item list;
}

and item =
  | Function of function_
  | Record of record_decl
  | Enum of enum_decl
  | Module of module_
  | Value of value_decl
  ...
```

Incluir:

```text
functions
records
enums
opaque types
exceptions
submodules
imports/exports
attributes
patterns
expressions
types
capability with-blocks
match/case
trust/cap/effect metadata
```

### `parser.ml` / `parser.mli`

- construir AST;
- reportar erros com spans;
- preservar atributos `#[...]`;
- exigir `#[expose]` no topo se gramática final;
- preservar `_nome` como identificador, não privacidade;
- preservar `#[expose(all)]`, `#[confirm(dev_only)]`;
- preservar `from X import Y as Z`;
- preservar `with fs: Fs`;
- preservar `match/case`, guards, exhaustive patterns.

### `name_resolution.ml`

```ocaml
type visibility = Internal | Exposed

type scope = {
  internal : item Symbol_table.t;
  exposed  : item Symbol_table.t;
  parent : scope option;
  current_module : string;
}
```

- scoping;
- sombreamento;
- imports;
- aliases `as`;
- reexports explícitos;
- resolução inside vs outside;
- verificação `Y ∈ X.#[expose]`;
- `unseal`, `legacy`, `migration`, `dev_only`, release checks;
- sugerir rename `_sign` vs `sign`, remover da lista, usar wrapper.

### `typecheck.ml` / `typecheck.mli`

- tipos básicos;
- records;
- enums;
- constructors;
- pattern matching + exhaustiveness;
- functions;
- effects provisional;
- trust propagation provisional;
- module contracts;
- `#[expose]` name checking;
- type dependencies in exposed signatures;
- `secret` / `public`, `trusted` / `untrusted`;
- error recovery.

### `tast.ml`

Árvore tipada; cada expressão tem tipo; efeitos e requisitos anexados; spans preservados. TAST alimenta verificações e codegen.

### `capabilities.ml`

```text
module_cap_ceiling
function_required_caps
caller_caps
cap_subset
cap_inherit
cap_attenuation
with_requirements
root_capability
```

Checks:

```text
função_requested ⊆ module_ceiling
função_requested ⊆ caller_caps
função_omitted herda module_ceiling
função_exposta contrato = requested real + teto
caller `with` cobre required
no_ambient_capabilities
no_dynamic_eval
unsafe policy
```

### `effects.ml`

```text
Pure | Io | Fs | Net | Rng | Env | Stdio | Time | Fail | Async | Spawn | Unsafe
```
- inferência ou verificação contra anotação;
- propagação transitiva;
- `pure`;
- `io`, `fs`, `net`, `rng`, `env`, `stdio`, `time`, `fail`, `async`, `spawn`, `unsafe`;
- encapsulamento `SafeQuery`;
- exposição no contrato.

### `trust.ml`

```text
TrustUnsigned
TrustSigned key
TrustSignedHash key hash
TrustHash hash
TrustRequireSigned key?
TrustRequireSignedBy key
TrustRoot key
TrustAllow pattern
```
- `#[trust(signed ...)]`;
- `#[trust(hash ...)]`;
- `#[trust(require signed by ...)]`;
- verificação de assinatura;
- verificação de hash;
- trust roots;
- allowlists;
- propagação module→exposed;
- caller policy;
- cache key.

### `ifc.ml`

```text
Secret | Public
Trusted | Untrusted
TenantScoped tenant
AuthorizationProof
SinkPublic | SinkSecure | SinkTenant
```
- classificação;
- propagação por operações;
- sink checking;
- `print`, `secure_log`;
- `declassify`, `release`, `audit_release`;
- `Untrusted→Trusted` só por validação;
- separação por tenant;
- integração com `secret`, `SafeHtml`, `TrustedSqlString`, `UrlTrusted`, `ShellCommand`, `FilePathSafe`.

### `linearity.ml`

- valores lineares;
- capacidades não duplicáveis;
- ownership/reference capabilities;
- move/borrow;
- consume;
- atenuação;
- `RootCapability`;
- `unsafe` restrições;
- data races prevenção conforme modelo concorrência.

### `modules.ml`

```ocaml
type module_env = {
  name : string;
  internal : item Symbol_table.t;
  exposed  : item Symbol_table.t;
  cap_ceiling : capability list;
  effects : effect list;
  trust : trust option;
  policy : policy list;
}
```

### `contract.ml`

Gera:

```text
.piai contract
OCaml .mli
JSON contract para consumidores
SBOM
trust report
capability report
effect report
unsafe report
unseal report
secret-flow report
```

Conteúdo:

```text
exposed items
types
constructors/fields
effects
capabilities
trust
data labels
policy
origin
hash
signature
dependencies
```

### `codegen_c.ml`

Backend inicial C:

- emitir C;
- runtime helpers;
- checked allocation;
- checked bounds;
- strings/bytes com tamanho;
- calls;
- records/enums;
- pattern matching;
- `match/case`;
- `option` / `result`;
- linear resources;
- C ABI conservador;
- não assumir que `unsafe` em Pia vira `unsafe` impossível em C; codegen precisa preservar invariantes verificadas.

Alternativas futuras: OCaml, LLVM, Cranelift, Wasm Component Model.

### `driver.ml`

CLI:

```text
pia check file.pia
pia build file.pia
pia run file.pia
pia contract file.pia
pia test
pia fmt [--check|--write] <file.pia>
pia doc <file.pia>
pia repl
pia new <directory>
pia clean [directory]
pia watch [file.pia] [check|build|run|test] [--once]
pia explain <diagnostic-code>
pia lsp
pia migrate --expose-from-imports src/    # reserved; not implemented
```

Flags:

```text
--release
--unseal=module
--unseal=*
--legacy-visibility
--emit-contract
--emit-ocaml-mli
--audit-unsafe
--audit-expose
--audit-cap
--audit-trust
--no-expose-all
--policy=no_expose_all
```

Regras:

- `#[expose(all)]` exige `#[confirm(dev_only)]`;
- `#[confirm(dev_only)]` rejeitado em `--release`;
- `--unseal` só dev;
- `--unseal=*` warning;
- `no_expose_all` bane `all`;
- `require_trusted_imports`;
- `no_ambient_capabilities`;
- `no_dynamic_eval`;
- cache key inclui modo, policy, trust, unseal, expose, confirm, release.

---

## 6. Projeto OCaml futuro

```toml
# dune-project (futuro; não criado aqui)
(lang dune 3.0)
```
```text
# compiler/dune
(library
  (name pia))
```
```text
# bin/dune (futuro; não criado aqui)
(executable
  (name main)
  (libraries pia))
```
```text
# tests/dune
(test
  (name pia_tests)
  (libraries pia))
```

O scaffold atual roda `dune build` e `dune test` com Dune 3.14 + OCaml. Novas features devem entrar por passe pequeno, interface `.mli`, testes e contrato documentado.

---

## 7. Testes por passe

### Lexer

- tokens;
- attributes;
- strings/f-strings/bytes;
- comments;
- identifiers `_nome`;
- spans;
- erros.

### Parser

- módulo com `#[expose]`, `#[cap]`, `#[effect]`, `#[trust]`;
- functions;
- records;
- enums;
- `match/case`;
- `with`;
- imports `as`;
- invalid syntax;
- round trip quando formatter existir.

### Name resolution

- inside sees internal + exposed;
- outside sees exposed only;
- `_nome` não conta como exposto;
- `#[expose]` nome inexistente erro;
- imports só expostos;
- aliases;
- nested modules;
- `unseal`, `legacy`, `migration`, `dev_only`.

### Typecheck

- tipos básicos;
- records;
- enums;
- constructors;
- pattern exhaustiveness;
- exposed type dependencies;
- function calls;
- `pure` mismatch;
- `secret` mismatch.

### Capacidades

- função omitted herda módulo;
- função explícita subset;
- função acima teto erro;
- caller `with` insuficiente erro;
- caller `with` suficiente ok;
- no ambient;
- atenuação;
- `RootCapability`.

### Efeitos

- pure sem efeitos;
- pure chamando io erro;
- io/net/fs/rng;
- propagação;
- `SafeQuery` encapsulamento;
- contrato exposto.

### Trust

- signed;
- hash;
- require signed;
- require signed by;
- allowlist;
- root;
- unsigned error;
- propagação;
- cache isolation dev/release/unseal;
- `no_expose_all`, `dev_only`, `release`, `migration`, `legacy`.

### IFC

- secret→public erro;
- secret→secure ok;
- `declassify`;
- trusted/untrusted;
- `SafeHtml`, `TrustedSqlString`, `UrlTrusted`, `ShellCommand`, `FilePathSafe`;
- tenant leak erro;
- `len`, `hash`, `encrypt`, `clone`, `format`, `send`, `write` política.

### Linearity

- uso duplicado erro;
- move;
- borrow;
- consume;
- capacidade não forjável;
- capacidade não duplicável;
- atenuação;
- transferência.

### Codegen

- função pura;
- call;
- record;
- enum;
- match;
- `option`;
- `result`;
- `raise`;
- runtime checks;
- C compila e teste de execução.

---

## 8. O que não colocar no início

- otimizações;
- inlining;
- DCE;
- constant folding;
- escape analysis;
- query system / incremental compilation;
- macros / procedural macros;
- sistema de traits completo; checked-kind runtime dictionary dispatch `Ordered`, `Eq`, `Num`, `Show`, `Clone`; traits checked mínimos + `trait Container[T]`, `impl Container[int]`, `where Container[int]`, generated-C dispatch implementados; partial checked associated types `Self::Item`, `X::Item`, `type Item`, `type Item = ...` in impls; hidden runtime dictionary keys + concrete dispatch + caller forwarding + first-class aliases + alias chains + shadowing `X: Container[T]`, `X: Container[U]`, `X: Container[int]`, `X: Container[str]`;
- generics amplos;
- higher-kinded types;
- type classes full; traits checked mínimos + type args + partial associated types implementados;
- effect handlers completos;
- IFC completo em toda biblioteca;
- verificação formal;
- LLVM;
- Wasm;
- LSP;
- formatter;
- docgen;
- pretty printers avançados;
- linters independentes;
- SBOM avançado;
- sandbox runtime;
- plugins;
- REPL;
- JIT;
- debugger;
- package manager;
- registry;
- release pipeline.

Regra prática: **cada camada nova só entra quando a anterior funciona e está testada.**

---

## 9. Comparação com compiladores conhecidos

### OCaml

```text
ocamllex / menhir
lexer.ml parser.ml ast.ml tast.ml typecheck.ml
.ml/.mli
```
- `.mli` esconde o que não é exposto;
- Pia adiciona `#[expose]`, `#[cap]`, `#[effect]`, `#[trust]`, `#[data]`, `#[policy]`;
- Pia gera `.mli`, em vez de exigir sincronização manual.

### Austral

```text
lexer.rs parser.rs ast.rs tast.rs type_checker.rs
linearity_checker.rs modules.rs codegen/c.rs error.rs
```
- `.aei` interface + `.aeb` body;
- linearity checker;
- codegen C;
- módulos explícitos;
- Pia é comparação direta, com trust/effects/IFC expandidos.

### Rust / rustc

```text
rustc_lexer
rustc_parse
rustc_ast
rustc_hir
rustc_middle
rustc_mir_build
rustc_borrowck
rustc_codegen_llvm
rustc_resolve
```
- HIR/MIR;
- borrow checker;
- `pub`, `pub(crate)`, reexports;
- traits full; traits checked mínimos + partial checked associated types implementados;
- macros;
- query system;
- `unsafe`;
- diagnostics ricos;
- monomorfização/generics;
- não necessário para skeleton.

### GHC

```text
Cmm
Core
STG
Haskell
```
- IRs intermediárias;
- otimização;
- type classes full; traits checked mínimos + type args + partial associated types implementados;
- lazy evaluation;
- sistema de módulos `.hsi`;
- não necessário para Pia inicial.

### Swift

- access control `public`, `internal`, `private`, `fileprivate`, `open`;
- type checker;
- ownership evoluindo;
- diagnostics;
- runtime;
- inspiração de ergonomia e exposição.

### Wasm Component Model

- fronteira explícita;
- WIT contracts;
- capabilities;
- sandbox;
- supply chain;
- inspiração de contrato público.

---

## 10. Crescimento natural

```text
lib/lexer.ml            → lexer/token.ml lexer/scanner.ml lexer/unicode.ml
lib/parser.ml           → parser/expr.ml parser/module.ml parser/recovery.ml
lib/typecheck.ml        → typecheck/env.ml typecheck/infer.ml typecheck/unify.ml typecheck/suggest.ml
lib/codegen_c.ml        → codegen/c/emit.ml codegen/c/runtime.ml codegen/c/abi.ml
lib/capabilities.ml     → capabilities/... + proofs + attenuation
lib/ifc.ml              → ifc/labels.ml ifc/flow.ml ifc/sinks.ml
lib/trust.ml            → trust/keys.ml trust/signature.ml trust/cache.ml trust/policy.ml
```

Fase inicial válida:

> Um pipeline completo entre representações, pequeno e testado, é melhor que arquitetura grande não funcionando.

---

## 11. Definição de pronto para o esqueleto

- [ ] projeto `pia` criado;
- [ ] `dune-project`, `bin`, `lib`, `test`, `docs`, `examples` quando implementação começar;
- [ ] lexer testado;
- [ ] parser testado;
- [ ] AST/TAST definidos;
- [ ] name resolution inside/outside implementado;
- [ ] `#[expose]`, `#[cap]`, `#[effect]`, `#[trust]`, `#[data]`, `#[policy]`, `#[confirm]` parseados;
- [ ] verificação de `#[expose]` nomes;
- [ ] `#[cap]` envelope + herança + subset + caller `with`;
- [ ] `#[effect(pure)]` + propagação;
- [ ] trust propagação + `require signed`;
- [ ] IFC `secret/public` + sink checking;
- [ ] linearity mínima para capacidades;
- [ ] contrato `.piai` / `.mli` gerado;
- [ ] codegen C para subset;
- [ ] testes positivos e negativos;
- [ ] modo dev `unseal`, `dev_only`, `legacy`, `migration`, `no_expose_all`, `release`;
- [ ] diagnostic renderer com dicas;
- [ ] nenhuma feature avançada antes da correção básica.

---

## 12. Estado atual deste repositório

Existem `dune-project`, `bin/main.ml`, `compiler/**.ml`, `compiler/**.mli`, `tests/test_pia.ml`, `tests/test_golden.ml`, `docs/`, `examples/`, `.gitignore`. O perfil implementado inclui lexer, parser, AST, typechecker, `#[expose]`, `#[cap]`, `#[effect]`, `#[trust]`, `#[data]` no perfil verificado, `.piai`, backend C99 + runtime, CLI `check`/`contract`/`build`/`run`, testes. **Não** existem `.mli` gerado a partir de Pia, backend Wasm/LLVM, pacote publicado, macros, generics amplos, concorrência, ownership/linearidade completa, IFC completo nem verificação criptográfica de trust; `[advanced]`/`[planned]` em `FEATURES.md`. Ver [`PROFILE.md`](PROFILE.md) + [`ARCHITECTURE_REVIEW.md`](ARCHITECTURE_REVIEW.md).
