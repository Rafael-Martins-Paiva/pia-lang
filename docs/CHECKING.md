# Pia — Regras formais de checagem

> Especificação inicial dos invariantes que o typechecker/verificadores devem impor.  
> O perfil verificado implementado está em [`PROFILE.md`](PROFILE.md); regras avançadas aqui permanecem contrato-alvo.  
> Este documento serve como referência para testes positivos e negativos.

---

## 1. Notação

```text
m       módulo
f       função
c       caller / módulo ou função chamadora
i       item exposto
t       tipo
e       expressão

Def(m)     itens definidos em m
Expose(m)  nomes listados em #[expose] de m
Inside(m)  escopo atual dentro de m
Outside(m) escopo que importa m

CapMod(m)     #[cap] do módulo, ou ∅
CapFun(f)     #[cap] explícito da função, se houver
CapReq(f)     capacidades realmente requeridas por f
CapCaller(c)  capacidades disponíveis no caller, inclusive `with`

EffectMod(m)     option<set>; None=sem envelope,
                 Some(∅)=pure, Some(S)=efeitos permitidos pelo módulo
EffectFun(f)     #[effect] explícito da função, se houver
EffectReal(f)    efeitos realmente produzidos por f
EffectCaller(c)  efeitos permitidos no caller, se verificados

TrustMod(m)   #[trust] do módulo
Require(c)    política #[trust: require ...] no caller
Source(i)     procedência verificada de i

Label(e)      classificação secret/public + trusted/untrusted + tenant + origem
Sink(e→s)     sumidouro para o qual e flui
Policy(p)     política ativa de projeto/módulo
```

Conjuntos são comparados por inclusão. `A ⊆ B` significa todo elemento de `A` também pertence a `B`.

---

## 2. Fronteira de módulo

### Definição

```text
Inside(m) sees    Def(m) = Exposed(m) ∪ Internal(m)
Outside(m) sees   Exposed(m)
```

`Expose(m)` é o conjunto de nomes explicitamente listados. `Exposed(m)` contém os itens correspondentes. `Internal(m)` contém tudo o que não foi exposto.

### Condições

```text
Expose(m) ⊆ Def(m)
no duplicate names in Expose(m)
name lexicographic rules independent of leading _
private names are not importable outside unless unseal/dev/migration policy says so
```

### Resolução

```text
lookup_inside(m, name)  requires name ∈ Def(m)
lookup_outside(m, name) requires name ∈ Exposed(m)
from X import Y         requires Y ∈ Exposed(X)
from X import Y as Z    requires Y ∈ Exposed(X); binds Z to exported Y
```

### Erros

```text
E_EXPOSE_UNKNOWN       nome em #[expose] não existe
E_EXPOSE_DUPLICATE     nome repetido
E_IMPORT_UNEXPOSED     import de nome não exposto
E_TYPE_PRIVATE         tipo privado aparece ou é usado fora sem exposição
```

---

## 3. Superfície pública

### `#[expose]`

Cada item `i ∈ Exposed(m)` precisa ter contrato público:

```text
kind(i)
name(i)
type_signature(i)
required_cap(i)
module_cap_ceiling(m)
effects(i)
trust(i)
data_labels(i)
policy(i)
origin(i)
hash(i)
provenance_signature(i)
dependencies(i)
```

### Verificações

```text
all names in #[expose] resolve
all types in exposed signatures are nameable in generated contract
all constructors in exposed signatures are exposed or abstracted
all fields in exposed records are exposed only if contract says so
all type dependencies are included transitively
all effects in exposed signatures are allowed
all capabilities in exposed signatures are allowed
all trust/data requirements are recorded
```

### `#[expose: all]`

```text
#[expose: all] or #[expose: *] requires #[confirm: dev_only] or migration confirm
build_release == false
Policy(no_expose_all) == false
Policy(no_expose_all_in_release) does not block dev
warning emitted
contract generated in this build is not reused for release cache
```

Exceções restritas:

```text
#[expose: *] #[confirm: legacy]       migration temporary
#[expose: *] #[confirm: migration]   migration verified
build --unseal=m                     build-time only; source unchanged
build --unseal=*                     build-time only; warning
```

---

## 4. Capacidades

### Atributos

```text
CapMod(m) = set from #[cap] on module, or ∅
CapFun(f) = set from #[cap] on function, if explicitly present
CapReq(f) = capabilities used by body or explicitly required contract
```

### Regra estática

```text
CapReq(f) ⊆ CapMod(m)
CapFun(f), if explicit, ⊆ CapMod(m)
CapFun(f), if explicit, must match or conservatively cover CapReq(f)
```

Se `CapFun(f)` for omitido:

```text
CapReq(f) is inferred
CapReq(f) ⊆ CapMod(m)
CapReq(f) is emitted in contract
```

O ponto importante: **limite permitido** (`CapMod(m)`) não é automaticamente **requisito real** (`CapReq(f)`).

### Chamadas

Para toda chamada `f(args)` em `caller`:

```text
CapReq(f) ⊆ CapMod(m_f)
CapReq(f) ⊆ CapCaller(caller)
```

`CapCaller(caller)` inclui capacidades recebidas por parâmetro, `RootCapability`, derivações locais, `with`, e concessões explícitas. Em `no_ambient_capabilities`, não há `Fs`, `Net`, `Db`, `Rng`, `Env`, `Unsafe`, `Process`, etc. globais.

### `with`

```python
with fs: Fs, net: Net:
    ...
```

```text
CapCaller(with_block) = CapCaller(outer) ∪ {fs: Fs, net: Net}
```

No bloco `with`, chamadas que exigem `fs`, `net`, `rng`, etc. só passam se `CapCaller(with_block)` cobrir `CapReq(f)`.

### Linearidade

```text
capability values are unforgeable
capability values cannot be created from ordinary data
capability values cannot be duplicated
capability values can be moved/transferred if linear discipline allows
capability values can be borrowed only under explicit rule
capability values can be consumed
capability values can be attenuated, never widened
```

Se `no_ambient_capabilities` + linearidade estão ativos:

```text
RootCapability only enters at main / trusted runtime
Fs, Net, Db, Rng, Env, Unsafe are not ambient
plugin receives only explicitly granted capabilities
wrapper can expose narrower operation, not broader
```

### Erros

```text
E_CAP_UNKNOWN
E_CAP_OUTSIDE_MODULE
E_CAP_MISSING_CALLER
E_CAP_NOT_GRANTED
E_CAP_FORGED
E_CAP_DUPLICATED
E_CAP_WIDENED
E_CAP_NOT_SUBSET
E_CAP_NOT_AVAILABLE
E_NO_AMBIENT_CAPABILITIES
```

---

## 5. Efeitos

### `pure`

```text
EffectReal(f) = ∅
```

`#[effect: pure]` não pode aparecer junto com outro efeito. Não se usa `#[effect: pure, rng]`.

### Anotação

Se `EffectFun(f)` existe:

```text
EffectReal(f) ⊆ EffectFun(f)
EffectFun(f), if module envelope exists, ⊆ EffectMod(m)
```

Se `EffectFun(f)` for omitido:

```text
EffectReal(f) is inferred
EffectReal(f) ⊆ EffectMod(m), if module envelope exists
EffectReal(f) is emitted in contract
```

### Chamadas

Para toda chamada `f(args)` em `caller`:

```text
EffectReal(f) ⊆ EffectCaller(caller), if caller envelope checking is enabled
EffectReal(f) must not violate EffectMod(m_caller), if set
```

### Efeitos iniciais

```text
pure io fs net rng env stdio time fail async spawn unsafe
```

Relações concretas precisam ser fixadas pela implementação; opções recomendadas:

```text
io includes fs, net, stdio, env, time?   ou io permanece genérico separado
fs implies io?                           escolher uma regra
net implies io?                          escolher uma regra
stdio implies io?                        escolher uma regra
pure + anything == invalid
```

### Erros

```text
E_PURE_VIOLATION
E_EFFECT_HIDDEN
E_EFFECT_OUTSIDE_MODULE
E_EFFECT_MISSING_CALLER
E_EFFECT_NOT_SUBSET
E_EFFECT_COMBINATION_INVALID
E_UNSAFE_EFFECT
```

---

## 6. Trust

### Proveniência

```text
TrustMod(m) attaches to each item i ∈ Exposed(m)
TrustFun(i), if present, can only restrict or satisfy, never invent trust
Source(i) must verify required signature, hash, root, allowlist, revocation
```

### Formas

```text
#[trust: signed key]
#[trust: signed key, hash hash]
#[trust: hash hash]
#[trust: require signed]
#[trust: require signed by key]
#[trust: reject if unsigned]
#[trust: root key]
#[trust: allow pattern]
```

### Requisito

Para caller `c` chamando `i`:

```text
Require(c, i) implies Source(i) satisfies Require(c, i)
Require(c, i) implies trust chain for i reaches configured root
Require(c, i) implies allowlist checks pass
Require(c, i) implies policy checks pass
```

### Propagação

```text
trust_module(m) flows to exposed items
unexposed internals are not externally inspectable
trust exceptions are explicit, registered, and cannot be injected by data
```

### Erros

```text
E_TRUST_UNSIGNED
E_TRUST_BAD_HASH
E_TRUST_KEY_UNKNOWN
E_TRUST_KEY_REVOKED
E_TRUST_SOURCE
E_TRUST_ALLOWLIST
E_TRUST_REQUIRE
E_TRUST_POLICY
E_TRUST_INJECTED
```

---

## 7. Dados e fluxo de informação

### Labels

```text
confidentiality = public | secret | tenant | ...
integrity       = trusted | untrusted | ...
tenant          = TenantId | no_tenant | ...
origin          = source | sanitizer | declassifier | ...
```

### Regra

```text
Flow(e → sink) requires Label(e) permitted_by SinkPolicy(sink)
```

### Sinks

```text
print          aceita public; rejeita secret salvo policy
secure_log     sumidouro autorizado para secret se policy permitir
network        exige destino autorizado + dados permitidos
file           exige classificação e destino permitidos
response       exige tenant match + secret/public checks
query          exige TrustedSqlString / parâmetros + tenant restrictions
```

### Conversões

```text
Untrusted<T> → Trusted<T>    só por validação/sanitização segura
secret       → public        só por declassify / release / audit_release
tenant A     → tenant B      só por autorização explícita
TrustedSqlString             só por construtor query parametrizada
SafeHtml                     só por sanitização/escaping contextual
UrlTrusted                   só por trust_url(url, allowlist)
FilePathSafe                 só por validação/confinamento
```

### Erros

```text
E_SECRET_PUBLIC
E_UNTRUSTED_SINK
E_TENANT_LEAK
E_DATA_LABEL
E_DECLASSIFY
E_DECLASSIFY_AUTHORITY
E_TRUST_CONVERSION
```

---

## 8. Tipos opacos

Condições conceituais:

```text
TrustedSqlString has private constructor; only safe query builder creates it
SafeHtml has private constructor; only safe escaping/sanitizer creates it
UrlTrusted has private constructor; only trust_url / checked builder creates it
UrlUntrusted cannot flow to URL sink
ShellCommand has private constructor; no raw interpolation
FilePathSafe has private constructor; checked confinement
TenantScoped<T> cannot be constructed without tenant proof
AuthorizationProof cannot be forged from user input
Key is opaque; no show/eq/serialize unless explicitly safe
```

Contra SQL injection, XSS, SSRF, command injection, path traversal, broken access, secret leakage, insecure deserialization, verificações em tipos são necessárias mas não suficientes; runtime checks, biblioteca segura, policy, testes e revisão também são necessários.

---

## 9. Modo dev, migração e release

### `#[confirm]`

```text
#[confirm: dev_only]
#[confirm: legacy]
#[confirm: migration]
```

### `no_expose_all`

```text
Policy(no_expose_all) blocks #[expose: all] / #[expose: *] in dev and release
Policy(no_expose_all_in_release) blocks only release
```

### Release

Condições em `build --release`:

```text
no #[confirm: dev_only]
no #[expose: all] / #[expose: *] unless policy explicitly permits, which no_expose_all would forbid
no --unseal
no --unseal=*
no --legacy-visibility
no unsigned trust where policy requires trusted imports
no migration confirm for permanent contracts
no dev cache reused
```

### `unseal`

```text
build --unseal=m   opens only m for this build
build --unseal=*   opens all for this build; warning
unseal source code not changed
unseal not allowed in release
unseal cannot add trust
unseal cannot persist public contract for release
cache key includes unseal set + policy + trust roots + allowlist + expose list + confirm flags
```

### `legacy`

```text
build --legacy-visibility   warn instead of reject unexposed imports for migration
pia migrate --expose-from-imports src/
```

Migration checks `getattr`, `eval`, reflection, dynamic imports, `_name` imports, untrusted injection. Escape hatches are temporary, confinados e auditáveis.

---

## 10. Memória, concorrência, `unsafe`

Condições base:

```text
no use-after-free
no buffer overflow
no null dereference
no invalid aliasing in safe code
no undefined behavior in safe code
no data races
safe constructors
safe pattern matching
checked conversions
bounds checking
thread safety / Send / Sync / reference capabilities
tenant separation
secret preservation
```

`unsafe`, se existir:

```text
unsafe requires explicit marker
unsafe requires capability or module permission
unsafe requires justification
unsafe is minimal and auditable
unsafe cannot bypass #[expose], #[cap], #[effect], #[trust], secret, trusted, tenant, unforgeable constructors unless explicitly audited
unsafe report generated
```

---

## 11. Contrato `.piai`

O checker valida que contrato gerado contém apenas itens expostos e que não contém internos. Ele também valida que consumidores podem typecheckar usando somente `.piai`, sem ler implementação. `.mli`, quando gerado, é checked pelo OCaml, mas não verifica `#[cap]`, `#[effect]`, `#[trust]`, `#[data]`, `#[policy]`; esses campos pertencem ao `.piai` Pia.
