# Pia — Lista de características da linguagem

> Documento separado, somente lista.  
> Estado: **perfil verificado implementado**; itens `[advanced]`/`[planned]` e limitações restantes estão em [`PROFILE.md`](PROFILE.md).

---

## Legenda

```text
[core]      núcleo mínimo recomendado para implementar primeiro
[advanced]  extensão depois que núcleo estiver correto
[tooling]   ferramenta complementar
[non-goal]  não faz parte da garantia inicial
[planned]   documentado como objetivo, não implementado
```

Itens `[core]` indicam núcleo; verificar `PROFILE.md` para saber o que está implementado. `[advanced]`, `[planned]`, `[non-goal]` não devem ser assumidos disponíveis.

---

# 1. Núcleo inicial `[core]`

## 1.1 Módulos como cofres

- Módulos são **fechados por padrão**.
- Nada atravessa fronteira sem `#[expose(...)]`.
- `#[expose]` aparece uma vez, no topo do módulo.
- `#[expose]` lista funções, tipos, valores, construtores, reexports e submódulos quando permitido.
- Superfície pública é exatamente `#[expose]`, salvo `unseal`, `dev`, `legacy`, `migration`, policy explícita.
- Privacidade estrutural; `_nome` não concede nem remove privacidade.
- `_internal_pad`, `_raw_read`, `_format`, `_sanitize` invisíveis fora.
- Funções internas são visíveis dentro do módulo.
- Funções internas compartilham envelope `#[cap]`, `#[effect]`, trust, escopo, tipos.
- Público internamente ≠ público externamente.
- Nomes listados precisam existir.
- Nomes duplicados são erro.
- Tipo exposto não expõe campos/construtores/métodos automaticamente.
- Tipo abstrato pode atravessar sem expor construção.
- Tipo em assinatura exposta precisa ser nomeável no contrato.
- Tipos auxiliares em assinatura pública são incluídos transitivamente ou convertidos em abstratos.
- Submódulos têm fronteira própria.
- Wrappers expostos atenuam autoridade.
- Padrão porta estreita: `public_read` sai; `_raw_read` fica.
- `public_read` só permite `public/`.
- `public_read` aplica policy antes de chamar `_raw_read`.
- Exposição parcial é verificada, não recomendação.

## 1.2 Capacidades `#[cap]`

- `#[cap(...)]` no módulo define **teto absoluto** `CapMod(m)`.
- `#[cap(...)]` em função declara `CapFun(f)`, quando explícito.
- `CapFun(f)`, se explícito, precisa ser subset `CapFun(f) ⊆ CapMod(m)`.
- Função com `#[cap]` omitido tem `CapReq(f)` inferida/verificada.
- `CapReq(f) ⊆ CapMod(m)`.
- Caller `with` fornece `CapCaller(caller)`.
- `CapReq(f) ⊆ CapCaller(caller)`.
- `#[cap(fs)]` em função exige `fs ⊆ CapMod(m)`.
- Chamador `with fs: Fs` precisa cobrir `fs`.
- Função com `CapReq(f) = ∅` não exige capacidade.
- Função exposta carrega `required_cap`, `module_cap_ceiling`, `caller_required_cap`.
- Função interna não adiciona superfície externa, mas precisa estar dentro do envelope.
- Sem capacidade ambiente em perfil estrito.
- `#[policy(no_ambient_capabilities)]`.
- Capacidades são **não forjáveis**.
- Capacidades são **lineares** em perfil estrito.
- Capacidades podem ser transferidas, consumidas, emprestadas ou atenuadas conforme regra.
- Capacidades não podem ser duplicadas.
- Capacidades não podem ser ampliadas por consumidor.
- `RootCapability` entregue ao `main`.
- `main` distribui autoridade conforme menor privilégio.
- Plugins não recebem `Fs`, `Net`, `Db`, `Rng`, `Env`, `Unsafe`, `Process` salvo concessão explícita.
- Dependência maliciosa só age dentro das capacidades concedidas.
- `Fs` pode virar `PublicReadFs`, `TempDirFs`, `TenantDirFs`.
- `Fs` pode virar `PublicReadFs`.
- `PublicReadFs::read_public` só lê `public/`.
- `Net` pode virar `HostAllowlistNet`, `ReadOnlyNet`, `TenantNet`.
- `Db` pode virar `ReadOnlyDb`, `TenantDb`, `QueryOnlyDb`.
- `Rng` pode ser encapsulado por wrapper restrito, nunca ampliado.
- `with fs: Fs, net: Net, rng: Rng`.
- `with` + `#[cap]` + caller checks substituem autoridade ambiente.

### Capacidades iniciais

```text
Fs             arquivos
Net            rede
Db             banco
Rng            aleatoriedade
Env            ambiente
Stdio          entrada/saída padrão
Time           relógio/tempo
Process        processos
Plugin         plugins
Crypto         criptografia
RootCapability raiz de autoridade
Unsafe         escape hatch inseguro
```

### Checagem

- Verificar nomes `#[cap]`.
- Verificar tipo da capacidade.
- Verificar subconjunto.
- Verificar envelope.
- Verificar caller `with`.
- Verificar linearidade.
- Verificar não forja.
- Verificar não duplicação.
- Verificar não ampliação.
- Erro `E_CAP_OUTSIDE_MODULE`.
- Erro `E_CAP_MISSING_CALLER`.
- Sugestão `with fs: Fs`, `with net: Net`, `with rng: Rng`.
- Sugestão `#[cap(fs, net)]`.
- Sugestão `mova para módulo com envelope ampliado`.
- Sugestão `use wrapper atenuado`.

## 1.3 Efeitos `#[effect]`

### Mínimo `[core]`

- `#[effect(pure)]`.
- `#[effect(pure)]` significa `EffectReal(f) = ∅`.
- `pure` não combina com `rng`, `io`, `fs`, `net`, `env`, `stdio`, `time`, `fail`, `async`, `spawn`, `unsafe`.
- Não existe `#[effect(pure, rng)]`.
- `#[effect(io)]`.
- `#[effect(fs)]`, `#[effect(net)]`, `#[effect(rng)]`, etc. `[advanced]`.
- Efeito descreve o que função faz, não só o que retorna.
- `pure` proíbe I/O, rede, FS, DB, ambiente, relógio, aleatoriedade, mutação observável, saída.
- Efeitos não podem ser escondidos em chamadas internas.
- Efeitos propagam para chamadores salvo encapsulamento por biblioteca segura.
- `EffectReal(f) ⊆ EffectMod(m)`, se houver envelope.
- `EffectReal(f) ⊆ EffectCaller(caller)`, se caller verifica.
- `EffectFun(f)`, se explícito, não pode conter efeito proibido.
- `#[effect]` de função verificado contra `#[effect]` de módulo quando houver envelope.
- `#[cap]` + `#[effect]`: autoridade + consequência.
- Normalmente rede exige `#[cap(net)]` + `#[effect(net)]`.
- Efeitos aparecem no contrato público.
- Biblioteca pode expor `SafeQuery`, escondendo `UnsafeQuery`.
- Construtor interno da biblioteca segura pode conter efeito bruto; consumidor da API segura não.
- `_format`, `_parse`, `_sanitize`, `_derive_key`, `_pad`, `_unpad`, `_xor` podem ser `pure`.
- `save_config` marca `io` / `fs`.
- `get`, `post`, `http_get`, `fetch_config` marcam `net`.
- `keygen` marca `rng`.
- `load_plugin` marca `fs`, `io`, `unsafe`, trust checks conforme implementação.

### Efeitos listados `[advanced]`

```text
pure io fs net rng env stdio time fail async spawn unsafe
```

Relações a fixar antes de implementar:

```text
io includes fs/net/stdio/env/time? ou permanece envelope genérico
fs implies io?
net implies io?
stdio implies io?
pure + anything invalid
```

## 1.4 Tipos básicos

- `unit`.
- `bool`.
- `int`.
- `float`.
- `str`.
- `bytes`.
- `list[T]`.
- `option[T]`.
- `result[T,E]`.
- `map[K,V]`, `set[T]`, `array[T]` `[advanced]`.
- No `null`.
- Records.
- Constructor explícito.
- Fields checked.
- Defaults checked.
- Unknown fields rejected.
- Enums / unions.
- Constructors.
- Nested patterns.
- `match` / `case`.
- Guards.
- Exhaustiveness checking.
- Redundant/impossible case warnings.
- Pattern matching.
- F-strings `[advanced]`.
- List comprehensions `[advanced]`.
- `#[derive(eq, show)]`, `#[derive(eq)]`, `#[derive(show)]`, `#[derive(...)]` `[advanced]`.
- `#[derive(show)]` não pode vazar `secret`; `Key` opaco não deriva `show`.
- Immutability por padrão recomendada.
- `let`, `mut`, shadowing, escopo a fixar.

## 1.5 Diagnósticos

- Span com arquivo, linha, coluna, offsets, trecho.
- Códigos estáveis `E_...`.
- Erros e warnings.
- Mensagem clara.
- Esperado vs recebido.
- Exposto vs interno.
- Permitido vs pedido.
- Caller vs required.
- Trust exigido vs trust real.
- Capacidade faltando.
- Capacidade fora do envelope.
- Efeito escondido / não permitido.
- Efeito pure violado.
- `secret` / `public`.
- `trusted` / `untrusted`.
- `tenant`.
- `unsafe`.
- `unseal`.
- `release`.
- Dica acionável.
- Sugestão rename.
- Sugestão `#[expose]`, `#[cap]`, `#[effect]`, `#[trust]`, `#[confirm]`, `with`, wrapper, allowlist, assinatura.
- Catálogo inicial em `ERRORS.md`.

---

# 2. Contrato público `[core]`

## `.piai`

- `.piai` = Pia Interface.
- `.pia` + `.piai`.
- `.piai` gerado a partir de `#[expose]`, `#[cap]`, `#[effect]`, `#[trust]`, `#[data]`, `#[policy]`.
- `.piai` não inclui corpo interno.
- `.piai` não inclui `_nome`.
- `.piai` não inclui construtores/campos privados.
- `.piai` contém `kind`, `name`, `type_signature`.
- `.piai` contém `required_cap`, `module_cap_ceiling`, `caller_required_cap`.
- `.piai` contém `effects`, `effect_real`, `effect_module_ceiling`, `caller_required_effect`.
- `.piai` contém `trust`, `signed`, `hash`, `require`, `root`, `allow`, `policy`.
- `.piai` contém `secret`, `public`, `trusted`, `untrusted`, `tenant`, `origin`, `declassify` restrictions.
- `.piai` contém `origin`, `hash`, `provenance_signature`, `dependencies`.
- `.piai` tem `schema_version`, `module.version`, `module.name`.
- `.piai` output é determinístico / ordenado.
- Consumidor typechecka usando só `.piai`.
- `.mli` gerado quando backend for OCaml.
- `.mli` verifica exposição OCaml; `.piai` preserva contrato Pia.
- Caso clássico: tipo `T` em assinatura pública precisa ser exposto, abstrato ou fornecido transitivamente.

## `project.pia`

- Arquivo de projeto Pia = **`project.pia`**.
- `project.pia` contém policy, trust roots, allowlists, versão, package metadata.
- `dune-project` pertence à implementação do compilador em OCaml, não ao projeto Pia.
- Policy `no_expose_all`.
- Policy `no_expose_all_in_release`.
- Policy `require_trusted_imports`.
- Policy `no_ambient_capabilities`.
- Policy `no_dynamic_eval`.
- Policy `no_unchecked_deserialization`.
- Policy `no_public_secret`.
- Policy `no_tenant_leak`.
- Policy `explicit_declassify`.
- Policy `explicit_unsafe`.
- Policy `explicit_migration`.

---

# 3. Módulo / sintaxe `[core]`

## Módulo

- Arquivo fonte `.pia`.
- Source module name from file or explicit `module`.
- `project.pia`.
- `from X import Y`.
- `from X import Y as Z`.
- Imports só nomes expostos.
- Aliases `as`.
- Reexports explícitos.
- Nested modules `[advanced]`.
- `#[expose]`, `#[cap]`, `#[effect]`, `#[trust]`, `#[data]`, `#[policy]`, `#[confirm]`.
- `#[expose(...)]`.
- `#[expose(all)]`.
- `#[expose(*)]`.
- `#[confirm(dev_only)]`.
- `#[confirm(legacy)]`.
- `#[confirm(migration)]`.
- `#[derive(...)]`.
- Comments `--` (inline) and `*- ... *-` (multiline).
- `#[...]` attributes are unaffected by the comment syntax.
- Attributes verificados, não decoração inerte.

## Função

```python
def name(arg: Type, optional: int = 1) -> Return:
    ...
```

- Args tipados.
- Retorno tipado.
- Defaults.
- `...` em documentação/exemplos iniciais.
- `#[effect(pure)]`, `#[effect(io)]`, etc.
- `#[cap(...)]`.
- `#[trust(...)]`.
- `#[data(secret)]`, `#[data(public)]`.
- `#[confirm(...)]`.
- `raise`.
- `match`, `case`, guards.
- `with`.
- F-strings `[advanced]`.
- `secret` checks.
- Sintaxe implementada no perfil verificado; exemplos `...` podem ser placeholders de documentação.

---

# 4. Supply chain / trust `[advanced]`

## `#[trust]`

- `#[trust(signed "release-key.pub")]`.
- `#[trust(signed "release-key.pub", hash "sha256:...")]`.
- `#[trust(hash "sha256:...")]`.
- `#[trust(require signed)]`.
- `#[trust(require signed by "release-key.pub")]`.
- `#[trust(reject if unsigned)]`.
- `#[trust(root "release-key.pub")]`.
- `#[trust(allow "github.com/acme/*")]`.
- Trust no módulo propaga para item exposto.
- Consumidor vê procedência.
- Caller `#[trust(require signed by ...)]`.
- Pacote/módulo inteiro verificado, não só função.
- Hash confere conteúdo.
- Assinatura confere chave.
- Release key verificada contra trust root.
- Source URL verificada contra allowlist.
- Exceções podem ser registradas em allowlist.
- Exceções não podem vir de dados não confiáveis.
- Chave não pode ser injetada por dados.
- Revogação / rotação `[planned]`.
- Trust de pacote vs módulo `[planned]`.
- Trusted registry `[planned]`.
- `SBOM` `[tooling]`.
- Build cache não vaza autoridade entre dev/release/unseal.
- `#[trust]` não pode ser inventado por módulo sem verificação de build.
- `unsafe`, `unseal`, `legacy`, `migration`, `dev_only`, `release` entram no cache key.
- Itens não expostos não existem externamente, mas wrappers expostos precisam aplicar policy.
- Superfície de ataque = `#[expose]` + exceções explícitas.
- Contract output registra trust + hash + origem + assinatura + dependências.

---

# 5. Controle de fluxo de informação `[advanced]`

## Dados

- `#[data(secret)]`.
- `#[data(public)]`.
- Confidencialidade `secret` / `public`.
- Integridade `trusted` / `untrusted`.
- `Secret<T>`.
- `Public<T>`.
- `Untrusted<T>`.
- `Trusted<T>`.
- `UserInput`.
- `AuthorizationProof`.
- `TenantScoped<T>`.
- `TenantId`.
- `UserId`.
- `Role`.
- `Permission`.
- `print` sumidouro público.
- `secure_log` sumidouro autorizado.
- `print(API_KEY)` rejeitado.
- `print(cipher)` rejeitado se classificação exige.
- `len(API_KEY)` permanece `secret`, salvo regra.
- `len(cipher)` permanece restrito, salvo regra.
- `hash(API_KEY)`, `encrypt`, `decrypt`, `render`, `serialize`, `len`, `format`, `clone`, `send`, `write` conforme policy.
- `secret` não pode ir para sink público.
- `public` só após validação/declassify conforme policy.
- Saída `public` só após `declassify`.
- `declassify`.
- `release`.
- `audit_release`.
- Desclassificação exige autoridade, tipo, justificativa, auditoria.
- `Untrusted` precisa virar `Trusted` por validação/sanitização.
- Input de usuário não pode autorizar sem verificação.
- `Untrusted` não pode virar query SQL, shell, URL, HTML, path, `Trusted` só por cast.
- Confidencialidade e integridade são camadas distintas.
- Separação por tenant.
- `TenantScoped` só construído com prova.
- `TenantScoped` não vaza para outro tenant sem `declassify`/autorização.
- Caches por tenant / chave inclui tenant.
- `no_public_secret`.
- `no_tenant_leak`.
- `explicit_declassify`.

---

# 6. Tipos opacos de domínio `[advanced]`

- Tipos opacos.
- Construtor seguro.
- Tipo só pode ser produzido por API segura.
- Sink perigoso só aceita tipo opaco correspondente.
- `TrustedSqlString`.
- SQL só por query parametrizada.
- Concatenação crua com `TrustedSqlString` erro.
- `SafeHtml`.
- XSS impossível no domínio protegido.
- Output HTML escaped por padrão.
- `SafeHtml` considera contexto HTML body/attr/URL/JS/CSS.
- `UrlTrusted`.
- `UrlUntrusted`.
- `trust_url(url, allowlist)`.
- `UrlTrusted` exige promoção explícita.
- `UrlUntrusted` não chega a sink HTTP.
- SSRF protection.
- `http/https`.
- Host allowlist.
- Bloqueio rede interna.
- Bloqueio localhost/IP interno/link-local/metadata.
- `localhost`, `127.0.0.1`, `::1`.
- Bloqueio `file`, `gopher`, `ftp`, `dict`, `data`, `javascript`.
- Normalização URL.
- Revalidação em redirect.
- DNS/IP revalidation `[planned]`.
- `ShellCommand`.
- `ShellCommand` construído por API segura.
- Nada de eval.
- Nada de command injection por interpolação.
- `FilePathSafe`.
- Confinamento.
- Rejeita `..`, absolute path, symlink escape, NUL.
- `NonEmpty`.
- `Email`.
- `Key` opaco.
- `Key` sem `show`, `eq`, serialize salvo explicitamente seguro.
- `Secret`, `Trusted`, `Untrusted`, `TenantScoped`, `AuthorizationProof`.
- Safe deserialization.
- Tipo concreto.
- Construtores explícitos.
- Campos desconhecidos rejeitados.
- Polimorfismo arbitrário em JSON bloqueado.
- `ObjectInputStream`-style universal decode bloqueado.
- `eval`, `exec`, dynamic eval proibidos.

---

# 7. Segurança de memória `[core]`

- Linguagem compilada e estaticamente tipada.
- Sem use-after-free.
- Sem buffer overflow.
- Sem null dereference.
- `option[T]`, `result[T,E]`.
- Sem invalid aliasing em código seguro.
- Sem undefined behavior em código seguro.
- Ownership/reference capabilities ou modelo linear.
- Borrow checking ou equivalente.
- Regiões/lifetimes conforme backend.
- Bounds checking quando arrays existirem.
- Conversões checked.
- Strings e bytes com tamanho preservado.
- Alocação e lifetime seguros.
- `unsafe` confinado `[advanced]`.
- `unsafe` auditável `[advanced]`.
- `unsafe` não contorna módulo/capacidade/trust/efeito/dado restrito salvo regra.
- `unsafe` em bloco/módulo/função/capacidade explícita.
- `unsafe` com justificativa, invariantes, testes, relatório.

---

# 8. Concorrência `[advanced]`

- Sem data races.
- Modelo base Rust `Send`/`Sync`, Pony reference capabilities ou equivalente.
- Concorrência estruturada.
- Canais tipados.
- Transferência de ownership em mensagens.
- Dados compartilhados exigem sincronização.
- Mutação compartilhada não é ambiente.
- Efeitos `async`, `spawn`, `fail`, `time`, `rng`, `io`, `net`, `fs`, `unsafe`.
- `Async`, `Spawn`, `Rng`, `Net`, `Fs`, `Db`, `Unsafe` capabilities se aplicável.
- `TenantScoped`, `Secret`, `TrustedSqlString`, `SafeHtml`, `UrlTrusted`, `Key` mantêm invariantes sob concorrência.
- Thread safety em tipo, não convenção.

---

# 9. Padrões de segurança para backend web `[advanced]`

- Entradas `Untrusted`.
- Saídas `SafeHtml`, `TrustedSqlString`, `UrlTrusted`, `ShellCommand`, `FilePathSafe`.
- Separação entrada/integridade.
- Separação output secret/public.
- `AuthorizationProof`.
- `TenantScoped`.
- Sem autoridade ambiente.
- Least privilege por módulo e função.
- Wrappers atenuados.
- `public_read`.
- `SafeQuery`.
- `SafeHtml`.
- `TrustedSqlString`.
- `UrlTrusted`.
- CSRF, XSS, SQL injection, SSRF, command injection, path traversal, insecure deserialization, broken access control, privilege escalation, supply chain, secret leakage, cross-tenant leakage recebem mecanismos estruturais.
- Controles complementares: CSRF tokens, sessões seguras, criptografia correta, TLS, headers, CORS, rate limiting, sandbox, infraestrutura, testes, revisão, policy.

---

# 10. Modo dev, migração e exceções `[core]` + `[advanced]`

## Dev `[core]`

- `#[expose(all)]` só com `#[confirm(dev_only)]`.
- `#[expose(*)]` alias só se gramática final incluir; restrito.
- `#[confirm(dev_only)]` rejeitado em `build --release`.
- `#[policy(no_expose_all)]`.
- `#[policy(no_expose_all_in_release)]`.
- `build --release`.
- `build --unseal=storage`.
- `build --unseal=*`.
- `--unseal=storage`.
- `--unseal=*` com warning.
- `--unseal` não muda fonte.
- `--unseal` só dev.
- `--unseal` não conta trust extra.
- `--unseal` não reutiliza cache dev em release.
- `build --unseal=*` warning.

## Migration `[advanced]`

- `#[expose(*)] #[confirm(legacy)]`.
- `#[expose(*)] #[confirm(migration)]`.
- `#[confirm(legacy)]`.
- `#[confirm(migration)]`.
- `pia migrate --expose-from-imports src/`.
- Ferramenta escaneia `from X import Y`.
- Ferramenta adiciona `Y` ao `#[expose]` de `X`.
- Ferramenta roda typechecker.
- Ferramenta detecta `getattr`, `eval`, import dinâmico, reflexão.
- Ferramenta sugere wrappers atenuados.
- Ferramenta marca não verificável.
- `no_expose_all` bane `all`.
- `require_trusted_imports`.
- Escape hatches são explícitos, confinados, temporários, auditáveis.
- `unsafe`, `unseal`, `legacy`, `migration`, `dev_only`, `declassify` revisados por humano.

---

# 11. Compilador previsto em OCaml `[core]`

## Frontend

- Implementação prevista em OCaml.
- Projeto implementação `dune-project`.
- `bin/`, `lib/`, `test/`, `docs/`, `examples/`.
- `dune`.
- `ocamllex` ou lexer próprio.
- `menhir`, `ocamlyacc` ou parser próprio.
- `.ml` + `.mli`.
- `ppx` só quando justificado.
- `span.ml`.
- `diagnostics.ml`.
- `token.ml`.
- `lexer.ml`, `lexer.mli`.
- `ast.ml`.
- `parser.ml`, `parser.mli`.
- `name_resolution.ml`.
- `modules.ml`.

## Middle-end

- `typecheck.ml`, `typecheck.mli`.
- `tast.ml`.
- `linearity.ml`.
- `capabilities.ml`.
- `effects.ml`.
- `trust.ml`.
- `ifc.ml`.
- `contract.ml`.
- `policy.ml`.
- `semantic checks`.
- `internal + exposed` environments.
- `module_env`.
- `scope`.
- `type env`, `cap env`, `effect env`, `trust env`, `data env`.
- Contrato `.piai`.
- `.mli` generated for OCaml backend.

## Backend

- `codegen_c.ml`.
- Codegen C.
- Runtime C.
- Codegen OCaml `[advanced]`.
- LLVM `[non-goal]`.
- Wasm `[non-goal]`.
- Wasm Component Model `[advanced]`.
- Codegen output correto antes de otimizar.

## CLI

- `pia check`.
- `pia build`.
- `pia test`.
- `pia run`.
- `pia contract`.
- `pia migrate`.
- `pia fmt` `[tooling]`.
- `pia doc` `[tooling]`.
- `pia lsp` `[tooling]`.

---

# 12. Ferramentas `[tooling]`

- `pia build`.
- `pia check`.
- `pia test`.
- `pia run`.
- `pia migrate`.
- `pia contract`.
- `pia audit-unsafe`.
- `pia audit-expose`.
- `pia audit-cap`.
- `pia audit-trust`.
- `pia audit-effect`.
- `pia audit-secret`.
- `pia audit-tenant`.
- `pia fmt`.
- `pia doc`.
- `pia lsp`.
- Diagnósticos estáveis.
- SBOM verificável.
- Relatório de capacidades por módulo.
- Relatório de efeitos.
- Relatório de trust.
- Relatório de `unsafe`.
- Relatório de `unseal`.
- Relatório de `secret` flow.
- Relatório de superfície pública.
- Relatório `.piai`.
- Relatório de migração.
- Formatter.
- Docgen.
- IDE/LSP.
- Incremental compilation.
- Query system.

---

# 13. O que não faz parte da garantia inicial `[non-goal]`

## Não no compilador inicial

- Compilador completo.
- Otimizações.
- Inlining, DCE, constant folding, escape analysis.
- Macros / metaprogramação ampla.
- Procedural macros.
- Generics amplos.
- Traits/interfaces completos. Traits checked mínimos + `trait Container[T]`, `impl Container[int]`, `Self`, métodos + `where X: Container[int]` implementados; checked-kind runtime dictionaries `Ordered`, `Eq`, `Num`, `Show`, `Clone`; partial checked associated types `type Item`, `Self::Item`, `X::Item`, `type Item = ...` in impls; generated-C runtime dictionary dispatch + first-class alias + inference `X: Container[T]`, `X: Container[U]`, `X: Container[int]`, `X: Container[str]`; full typeclass reservado.
- Type classes full; traits checked mínimos + type args + partial associated types implementados.
- Higher-kinded types.
- Tipos dependentes completos.
- Effect handlers completos.
- Incremental compilation.
- Query system.
- LSP / IDE.
- Formatter.
- Docgen.
- Backend LLVM.
- Backend Wasm.
- Codegen OCaml.
- Concorrência async completa.
- IFC completo em todas as operações.
- Proof checking formal.
- Sandbox runtime.
- Package manager.
- Registry.
- Plugins.
- JIT.
- REPL.
- Debugger.

## O que linguagem não prova

- Correção da regra de negócio.
- Autorização semanticamente correta.
- Regra `admin pode tudo` correta.
- Política de tenant correta.
- Query correta além das restrições verificadas.
- Criptografia bem escolhida.
- Key management.
- Rotação de chaves.
- Segredos já expostos.
- Configuração insegura.
- Infraestrutura insegura.
- CI/CD inseguro.
- Dependência não verificada.
- Validação de invariante de domínio ausente.
- Review humano de `unsafe`, `unseal`, `legacy`, `migration`, `dev_only`, `declassify`.
- CSRF sem proteção de framework.
- TLS incorreto.
- Headers ausentes.
- CORS inseguro.
- Rate limiting ausente.
- Autenticação fraca.
- Senha hashing errado.

---

# 14. Comparação com linguagens existentes

- **OCaml:** default histórico tudo público; `.mli` separado pode ser esquecido/divergir; `.mli` só exposição OCaml. Pia inverte default; `#[expose]` no módulo; `.mli` + `.piai` gerados.
- **Rust:** privado por padrão; `pub` item a item; `pub(crate)`, `pub(super)`, reexports; borrow checker; `unsafe`; traits. Pia lista saída no topo; adds cap/effect/trust/IFC.
- **Python:** tudo público; `_` convenção; `__all__` não bloqueia imports; runtime injeção. Pia usa verificação estrutural.
- **Swift:** `internal`, `public`, `private`, `fileprivate`, `open`; exposure por item. Pia centraliza `#[expose]`.
- **Wasm Component Model:** component boundary; WIT; sandbox; explicit grants; contract. Pia adds trust/effects/data.
- **Austral:** `.aei` + `.aeb`; linear capabilities; explicit module interface. Pia propõe `.piai` + `.pia`; extras trust/effects/IFC.
- **Capa:** capabilities + SBOM. Pia combina com cofre + contrato + trust.
- **Ur/Web / SafeCoding:** injection safety. Pia usa `SafeHtml`, `TrustedSqlString`, opaque types.
- **Jif / Paragon:** IFC. Pia usa `secret/public`, `trusted/untrusted`, `TenantScoped`, `declassify`.
- **Wyvern:** effects + capabilities. Pia combina com exposure + trust.

---

# 15. Resumo contra vulnerabilidades

- **Memory safety:** no use-after-free, overflow, null, data races.
- **Injection:** `TrustedSqlString`, `SafeHtml`, `ShellCommand`, `UrlTrusted`, `FilePathSafe`, no eval.
- **XSS:** `SafeHtml`, escaping, output classification, contextual escaping.
- **SSRF:** `UrlTrusted`, allowlist, validação, no arbitrary network.
- **SQL injection:** query parametrizada, `TrustedSqlString`.
- **Path traversal:** `FilePathSafe`, confinamento.
- **Insecure deserialization:** concrete type, checked constructors, no universal eval.
- **Broken access control:** `AuthorizationProof`, `TenantScoped`, explicit checks.
- **Privilege escalation:** linear caps, least privilege, attenuation, no ambient authority.
- **Supply chain:** `#[trust]`, signed packages, hashes, allowlists, minimal `#[expose]`, no untrusted injection.
- **Secret leakage:** `secret`, `public`, `declassify`, sink checks.
- **Cross-tenant leakage:** `TenantScoped`, tenant checks, query restrictions.
- **Unsafe escape:** explicit `unsafe`, confinement, audit.
- **Dev accidental exposure:** `#[expose(all)]`, `dev_only`, `no_expose_all`, `unseal`, release checks.
- **Module accidental exposure:** closed default; only `#[expose]`; private type checking; no `_` reliance.

---

# Regra final

```text
Dentro do módulo:    tudo que o módulo define pode ser usado internamente,
                     dentro do envelope permitido.

Fora do módulo:      só o que estiver em #[expose].

O que sai:           carrega #[cap], #[effect], #[trust], #[data],
                     assinatura, origem e contrato verificável.

Capacidades:         CapReq(f) ⊆ CapMod(m)
                     CapReq(f) ⊆ CapCaller(caller)

Efeitos:             EffectReal(f) ⊆ EffectMod(m), se houver envelope
                     EffectReal(f) ⊆ EffectCaller(caller)
                     pure = nenhum efeito; não combina com outros efeitos

Trust:               trust do módulo propaga
                     require signed verifica procedência
                     não exposto não pode ser atacado diretamente

O default:           fechado, explícito, verificado, auditável, seguro.
```
