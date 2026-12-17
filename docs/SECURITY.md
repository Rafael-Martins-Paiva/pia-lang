# Pia — Segurança: capacidades, efeitos, trust e arquitetura

> Camadas de segurança da linguagem. Perfil verificado e gaps explícitos: [`PROFILE.md`](PROFILE.md).

---

## 1. Objetivo

Pia quer tornar **estruturalmente impossíveis ou verificáveis em compilação** classes estruturais de vulnerabilidades, sem exigir disciplina perfeita de programadores.

Prioridades:

1. **Cofre fechado por padrão.**
2. **Capacidades explícitas.**
3. **Efeitos verificáveis.**
4. **Trust e supply chain rastreáveis.**
5. **Fluxo de informação.**
6. **Tipos opacos.**
7. **Segurança de memória.**
8. **Concorrência sem data races.**
9. **Caminhos inseguros explícitos.**
10. **Limitações honestas.**

---

## 2. Camada 0 — memória e concorrência

Sem base sólida, outras garantias são frágeis. Em código seguro Pia não permite:

```text
use-after-free
buffer overflow
null dereference
data races
invalid aliasing
undefined behavior
```

Modelos candidatos:

- ownership/borrowing, como Rust;
- reference capabilities, como Pony;
- sistema linear/capacidades, como Austral;
- regiões/lifetimes;
- gerenciamento runtime só em perfil explicitamente não estrito, nunca em código `unsafe` escondido.

Concorrência:

- canais tipados;
- concorrência estruturada;
- `Send` / `Sync`, reference capabilities ou equivalente;
- mutação compartilhada só com sincronização;
- transferência de ownership em mensagens;
- efeitos `async`, `spawn`, `fail`, `time`, etc. visíveis.

O que memory safety **não** resolve sozinho:

```text
SQL injection
XSS
CSRF
SSRF
broken access control
privilege escalation
secret leakage
insecure business logic
supply chain compromise
```

---

## 3. Camada 1 — capacidades lineares

### Princípio

Capacidade é valor de autoridade. Não existe autoridade ambiente por padrão.

```python
with fs: Fs, net: Net, rng: Rng:
    ...
```

A linguagem trata `Fs`, `Net`, `Db`, `Rng`, `Env`, `Stdio`, `Plugin`, `Crypto`, `Unsafe`, `Process`, `Time`, `RootCapability` como valores **não forjáveis**. Em perfil estrito, são **lineares**: não podem ser duplicados; podem ser consumidos, transferidos, emprestados ou atenuados conforme regras.

### `RootCapability`

```python
def main(root: RootCapability) -> unit:
    fs = root.fs("...")          # conceder sub-capacidade
    net = root.net(["api..."])   # conceder sub-capacidade restrita
    ...
```

Se `main` recebe `RootCapability`, só `main`/inicializador pode derivar autoridade. Módulo que não recebe `NetCap`, por exemplo, não consegue abrir conexão mesmo que queira.

### Menor privilégio

- `main` recebe autoridade raiz.
- Cada módulo recebe só capacidades necessárias.
- Cada função pede subconjunto do módulo.
- Consumidor fornece só o exigido.
- Plugin de terceiros não recebe `Fs`, `Net`, `Db`, `Rng`, `Env`, `Unsafe`, salvo concessão.
- Dependência maliciosa só pode agir dentro das capacidades que recebeu.
- Capacidade pode ser atenuada, não ampliada.

### Atenuação

Exemplos:

```text
Fs → PublicReadFs
Fs → TempDirFs
Fs → TenantDirFs
Net → HostAllowlistNet
Net → ReadOnlyNet
Net → TenantNet
Db → ReadOnlyDb
Db → TenantDb
Db → QueryOnlyDb
Rng → wrapper que não revela bytes arbitrários? (restringir wrapper, não promover)
```

`public_read` demonstra atenuação lógica mesmo quando internamente possui `Fs`: consumidor recebe operação restrita, não `Fs`.

---

## 4. Camada 2 — tipos de domínio opacos

Strings cruas, bytes crus, ints e URLs não devem chegar a sinks perigosos.

### `TrustedSqlString`

```text
sink DB aceita TrustedSqlString, não string crua
TrustedSqlString só é produzido por query parametrizada
concatenação de string crua com TrustedSqlString é erro
```

Previne SQL injection por construção. Referência histórica da prática `SafeCoding` / `TrustedSqlString`. Implementado como builder parametrizado (`std_sql.prepare`: template validado + parâmetros separados em `SqlQuery`); ainda não há executor de DB na stdlib.

### `SafeHtml`

```text
sink HTML aceita SafeHtml
SafeHtml só é produzido por escaping/sanitização segura
output HTML é escaped por padrão
```

Previne XSS em domínio protegido. Referência: SafeHtml. Implementado para contexto de corpo HTML (`std_html.escape_html` + sink `std_io.print_html`, concatenação só entre `SafeHtml`); contextos attr/URL/JS/CSS ainda não são distinguidos nos tipos.

### `UrlTrusted` / `UrlUntrusted`

```python
u0 = UrlUntrusted.from_user(input)
u1 = trust_url(u0, allowlist)   # promoção explícita
http_get(u1)
```

Regras conceituais contra SSRF:

- `UrlUntrusted` não chega a sink HTTP;
- `UrlTrusted` exige `trust_url(url, allowlist)`;
- `trust_url` valida protocolo `http/https`;
- host allowlist;
- bloqueio rede interna;
- bloqueio `localhost`, `127.0.0.1`, `::1`, link-local, metadata endpoints;
- validação DNS/IP e revalidação em redirect;
- bloqueio `file`, `gopher`, `ftp`, `dict`, `data`, `javascript`;
- normalização de URL antes de verificar host;
- allowlist exata de host/path quando aplicável;
- sem scanner só regex.

### `ShellCommand`

```text
sink shell aceita ShellCommand construído por API segura
nada de eval
nada de interpolação crua
```

### `FilePathSafe`

```text
path é confinado a raiz permitida
rejeita .., absolute path, symlink escape, NUL
verifica path após normalização
```

### `Secret`, `Public`, `TenantScoped`, `AuthorizationProof`

- `Secret<T>`, `Public<T>`.
- `TenantScoped<T>`.
- `AuthorizationProof`.
- `Role`, `Permission`.
- `UserId`, `TenantId`.
- `NonEmpty`, `Email`, `Key`.

---

## 5. Camada 3 — efeitos

### `pure`

Função `pure` não pode:

```text
ler/escrever arquivo
abrir rede
acessar DB
ler ambiente
ler relógio
usar aleatoriedade
emitir output
mutar estado observável
chamar função com efeito
```

### Efeitos perigosos abstraídos

Uma biblioteca pode expor `SafeQuery`, por exemplo, escondendo `UnsafeQuery` internamente.

```text
biblioteca interna: UnsafeQuery
API pública:       SafeQuery
consumidor:        não vê UnsafeQuery, não precisa do efeito bruto
```

Mas o functor/módulo interno que constrói a biblioteca precisa ser auditado. O que é `#[expose]` é exatamente a base de auditoria.

### Efeito + capacidade

Para rede, por exemplo, duas checagens diferentes:

```text
#[cap(net)]      há autoridade?
#[effect(net)]   há consequência?
with net: Net    caller forneceu autoridade?
```

---

## 6. Camada 4 — controle de fluxo de informação

### Confidencialidade

```python
#[data(secret)]
API_KEY = Env.get("API_KEY")
```

Dados `secret` não podem fluir para:

```text
print
log público
resposta pública
HTML pública
rede não autorizada
tenant errado
plugin não autorizado
arquivo público
SBOM/log de build sem redação
```

Saídas derivadas permanecem restritas salvo regra. `len`, `format`, `clone`, `hash`, `encrypt`, `decrypt`, `serialize`, `render`, `send`, `write` são analisados conforme política. Não se assume que `hash(secret)` ou `len(secret)` é público automaticamente.

### Integridade

```text
Untrusted<T> → sanitizar/validar → Trusted<T>
UserInput    → autorizar/validar → AuthorizationProof
```

Input do usuário não pode ser usado diretamente em:

```text
autorização
query sensível
comando shell
HTML seguro
URL confiável
caminho confiável
deserialização universal
decisão crítica
```

### Sumidouros autorizados

```python
print(...)       # público; aceita public
secure_log(...)  # autorizado; aceita secret se policy permitir
```

`print(API_KEY)` erro. `secure_log(API_KEY)` só compila se `secure_log` for sumidouro `secret` autorizado.

### Desclassificação

```python
declassify(value, reason="...", authority=...)
release(value, policy=...)
audit_release(value, ...)
```

Regras:

- explícita;
- tipada;
- autorizada;
- auditável;
- com justificativa;
- não pode ser injetada por dados não confiáveis.

---

## 7. Separação por tenant

Modelo conceitual para Broken Access Control:

```text
TenantScoped<T>
TenantId
UserId
Role
Permission
AuthorizationProof
```

Regras conceituais:

- dados de um tenant não podem fluir para resposta, log restrito, cache ou query de outro tenant sem `declassify`/autorização;
- `TenantScoped<T>` só pode ser construído com prova de tenant atual;
- query sensível exige `Db` atenuada por tenant;
- `tenant_id` não pode ser omitido quando tipo exige;
- autorização é verificada no backend;
- output `tenant=A` exige dado classificado como `A`, salvo policy;
- caches são separados por tenant ou chave inclui tenant.

---

## 8. Trust e supply chain

### Trust propaga com exposição

```python
#[trust(signed "release-key.pub", hash "sha256:...")]
#[expose(encrypt)]
def encrypt(...): ...
```

Consumidor vê `encrypt` vindo de `crypto`, assinado por `release-key.pub`, com hash. Trust não é atributo só de função; pacote/módulo inteiro precisa ser verificado.

### Trust exigido

```python
#[trust(require signed by "release-key.pub")]
def login(...): ...
```

Checks:

```text
assinatura válida
chave confiável
hash confere
source allowlisted
trust root configurado
policy satisfeita
exception registrada
```

### Superfície de ataque

```text
superfície pública = #[expose]
superfície interna não exposta = invisível
superfície insegura = unsafe / unseal / legacy / migration / dev_only + exceções
superfície supply chain = pacote + módulos + exposed contract + trust roots + allowlist
```

Itens não expostos não podem ser chamados externamente, mas ainda podem ser atacados indiretamente se um wrapper exposto permitir. Por isso policy checks inspecionam **calls internos**, não só imports externos. `public_read` precisa aplicar restrição antes de chamar `_raw_read`.

---

## 9. Runtime seguro e `unsafe`

### Sem eval

Produção não precisa de `eval`. Se `eval` existir, deve ser efeito separado com capacidade própria, sandbox e `unsafe`/`dynamic` explícito. Pia recomenda `#[policy(no_dynamic_eval)]`.

### Serialização segura

Nada de `ObjectInputStream` genérico, `pickle`, `marshal`, `eval`, polimorfismo arbitrário em JSON, `any`, `unknown` decodificado sem checagem.

Regras:

- tipo concreto;
- construtor explícito;
- validação de campos;
- campos desconhecidos rejeitados por padrão;
- tamanhos limitados;
- profundidade limitada;
- schema versionado;
- `result[T, DecodeError]`, não exception silenciosa;
- `secret`, `trusted`, `tenant`, `unsafe` não são forjáveis por dados serializados.

### `unsafe`

> **Fatia implementada:** `extern def nome(params) -> ret` (símbolo C
> igual ao nome ou `#[extern(simbolo)]`, ABI `PValue`, sem corpo e
> sem type params) só pode ser declarado em módulo com
> `#[privileges(ffi.native)]` no nível do módulo (camada FFI isolada,
> ex. `module UnsafeFFI:`); fora dela, `E_FFI`. Dentro da camada,
> chamável apenas diretamente dentro de `with unsafe: Unsafe:`; fora
> do bloco ou como valor first-class, `E_UNSAFE`. Não há tipo ponteiro
> cru na linguagem: memória externa fica atrás de handles `opaque`
> (valores só via retorno extern/wrappers da camada, não forjáveis
> fora dela). Contratos carregam `extern` + `ffi.native` por função e
> `module_privileges` do módulo. Serialização de valores obtidos via
> FFI/handles permanece rejeitada.

```python
#[expose(...)]
module foo_unsafe:
    ...
```

ou

```python
unsafe { ... }
```

Regras:

- `unsafe` só em módulo/função/bloco/capacidade explícita;
- bloco mínimo;
- comentário/justificativa;
- invariantes documentados;
- testes específicos;
- relatório de auditoria;
- `unsafe` não pode remover checagens de `#[expose]`, `#[cap]`, `#[effect]`, `#[trust]`, `secret`, `TenantScoped`, `Untrusted`, salvo regra explícita auditável.

---

## 10. Aplicação a vulnerabilidades web

### Classes estruturais que Pia quer atacar

```text
Memory safety
SQL injection
XSS
SSRF
command injection
path traversal
insecure deserialization
CSRF                        → token + session + origin checks em biblioteca/framework
Broken Access Control       → AuthorizationProof + TenantScoped + explicit checks
Cross-tenant leakage        → classificação + query restrictions + cache keys
Privilege escalation        → least privilege + linear caps + no ambient authority
Supply chain                → trust + signed packages + hashes + allowlists + minimal expose
Secret leakage              → IFC + sink checks + logs restrictions
Injection em templates      → SafeHtml + contextual escaping + no raw injection
Open redirect               → UrlTrusted + allowlist
Race conditions             → concurrency safety + transaction invariants onde aplicável
```

### Classes que ainda precisam camada externa

```text
CSRF sem proteção de framework
CORS inseguro
TLS incorreto
headers de segurança ausentes
rate limiting ausente
autenticação fraca
senha hashing errado
key management errado
regra de autorização errada
regra de negócio errada
infraestrutura exposta
container/CI/CD inseguro
dependency confusion não coberta por registry policy
```

---

## 11. Arquitetura mínima

```text
Camada 0  memória + concorrência seguras
Camada 1  capacidades lineares e atenuadas
Camada 2  tipos opacos de domínio
Camada 3  sistema de efeitos
Camada 4  controle de fluxo de informação
Camada 5  trust/supply chain + runtime e ecossistema seguros
```

### Por que não basta Rust

Rust resolve memory safety e data races, e dá controle fino de ownership; **não** impede SQL injection, XSS, CSRF, SSRF, broken access control, secret leakage ou supply chain por si só. Bibliotecas podem ajudar; Pia propõe mecanismos de linguagem/contrato para exigir segurança no tipo.

### Por que não basta tipos dependentes

Tipos dependentes puros aumentam precisão, mas não criam por si um modelo de autoridade, efeito, trust, privacidade de módulo e safe ecosystem. Pia quer combinar mecanismos menores e utilizáveis.

### Por que não basta IFC

IFC propaga rótulos, mas não prova que regra de negócio está correta, que query está parametrizada, que capacidade existe, que pacote está assinado, ou que memória é segura. É uma camada, não a linguagem inteira.

---

## 12. `unsafe`, `unseal`, `legacy`, `migration`, `dev_only`

Exceções não podem virar atalho silencioso.

```text
unsafe       escape hatch de memória/efeito; confinado e auditável
unseal       abre fronteira de módulo só neste build; não release
legacy       compatibilidade temporária; não produção
migration    transformação assistida; verifica typechecker; não produção
dev_only     só build dev; rejeitado em release
declassify   libera secret; explícito, autorizado, auditado
```

Policy relevante:

```python
#[policy(no_expose_all)]
#[policy(no_expose_all_in_release)]
#[policy(no_dynamic_eval)]
#[policy(no_unchecked_deserialization)]
#[policy(no_ambient_capabilities)]
#[policy(explicit_unsafe)]
#[policy(explicit_declassify)]
#[policy(require_trusted_imports)]
#[policy(no_public_secret)]
#[policy(no_tenant_leak)]
```

---

## 13. Limitações

Pia, mesmo em projeto completo, não substitui:

```text
correção da regra de negócio
regra de autorização semanticamente correta
política de tenant correta
escolha criptográfica correta
rotação de chaves
configuração insegura
infraestrutura insegura
CI/CD inseguro
dependência não verificada
review de unsafe/unseal/declassify
tests
```

A linguagem reduz classes estruturais; não prova que o programa certo foi escrito.
