# Pia — Contrato público `.piai`

> Formato para o contrato público gerado.  
> Contrato JSON determinístico do perfil implementado: [`PROFILE.md`](PROFILE.md); campos avançados podem permanecer `null`/omitidos.

---

## 1. O que `.piai` é

`.piai` = **Pia Interface**.  
Extensão proposta para contrato público de módulo.

```text
storage.pia    implementação
storage.piai   contrato público gerado
```

`storage.piai` contém somente:

```text
o que pode ser importado
tipos e construtores/campos expostos
assinaturas
capacidades
efeitos
trust
data labels
policy
proveniência
hash
dependências
```

Contém nada que não esteja em `#[expose]`, salvo tipos auxiliares necessários para tornar assinaturas públicas válidas.

---

## 2. Comparações

```text
OCaml   .ml + .mli
Pia     .pia + .piai
Rust    pub / reexports + generated API metadata
C       .c + .h, mas sem capacidades verificadas
Wasm    component + WIT
```

Diferença central: `.piai` não é apenas `.mli`. Carrega **capacidades, efeitos, trust, dados, policy e procedência**.

Se backend for OCaml, Pia também pode gerar `.mli`. `.mli` verifica exposição OCaml; `.piai` preserva contrato Pia completo.

---

## 3. Exemplo renderizado

```text
module storage
  version 0.1.0
  expose Config, public_read, save_config
  cap fs
  effect io
  trust unsigned

  Config
    kind record
    fields
      host : str
      port : int
    constructors
      Config(host: str, port: int = 443)
    exposure fields according to contract

  public_read : str -> bytes
    kind function
    cap required [fs]
    cap module_ceiling [fs]
    effect [io, fs]
    trust inherited unsigned
    data public→public
    origin storage.pia
    hash sha256:...
    provenance_signature ...

  save_config : Config -> unit
    kind function
    cap required [fs]
    cap module_ceiling [fs]
    effect [io, fs]
    trust inherited unsigned
    data public→secret? no; per contract
    origin storage.pia
    hash sha256:...
```

Funções internas `_raw_read`, `_format`, `_sanitize`, `_derive_key` não aparecem. `_raw_read` não pode ser chamado externamente nem por injeção não confiável.

---

## 4. Schema conceitual

```json
{
  "schema_version": "0.1",
  "module": {
    "name": "storage",
    "version": "0.1.0",
    "origin": "storage.pia",
    "package": null,
    "hash": "sha256:...",
    "provenance_signature": null,
    "trust_root": null,
    "allowlist": [],
    "policy": {
      "no_expose_all": true,
      "require_trusted_imports": true,
      "no_ambient_capabilities": true,
      "no_dynamic_eval": true
    }
  },
  "exposed_items": [
    {
      "kind": "record",
      "name": "Config",
      "type_signature": "Config",
      "fields": [
        { "name": "host", "type": "str", "exposed": true },
        { "name": "port", "type": "int", "exposed": true }
      ],
      "constructors": [
        {
          "name": "Config",
          "params": [
            { "name": "host", "type": "str" },
            { "name": "port", "type": "int", "default": 443 }
          ],
          "exposed": true
        }
      ]
    },
    {
      "kind": "function",
      "name": "public_read",
      "type_signature": "str -> bytes",
      "required_cap": ["fs"],
      "module_cap_ceiling": ["fs"],
      "caller_required_cap": ["fs"],
      "effects": ["io", "fs"],
      "trust": { "inherited": true, "require": [] },
      "data": { "input": ["public"], "output": ["public"] },
      "origin": "storage.pia",
      "hash": "sha256:...",
      "provenance_signature": null
    }
  ],
  "dependencies": [
    { "module": "...", "hash": "...", "trust": "..." }
  ]
}
```

Este JSON é **formato conceitual**, não escolha final de sintaxe. O `.piai` renderizado pode ser texto; o cache machine-readable pode usar JSON separado.

---

## 5. Regras

```text
generated from #[expose], not from all defined items
generated from verified signatures, not source body
does not expose _nome internals
does not expose private constructors/fields
does not expose private type dependencies unless exported or abstracted
records cap_required, cap_module_ceiling, caller_required_cap
records effect_real, effect_module_ceiling, caller_required_effect
records trust source, signed key, hash, require, allowlist, policy
records secret/public, trusted/untrusted, tenant, origin, declassify restrictions
records unsafe/unseal/legacy/migration/dev_only if present
versioned schema
stable ordering
reproducible output
```

---

## 6. Consumidor

Consumidor precisa saber sem ler implementação:

```python
from storage import public_read      # ok se public_read ∈ exposed
from storage import _raw_read        # erro
```

E precisa satisfazer:

```text
caller_caps ⊇ required_cap(f)
caller_effects permite effects(f)
trust policy satisfeita
data labels compatíveis
tenant match
release policy
unsafe policy
```

---

## 7. Geração

CLI proposta:

```bash
pia contract storage.pia
pia check storage.pia
pia build --emit-contract
pia build --emit-ocaml-mli
pia migrate --expose-from-imports src/
```

Cache key precisa incluir:

```text
schema_version
source hash
dependency hashes
policy version
trust roots
allowlists
expose list
cap/effect/trust/data annotations
confirm flags
unseal set
legacy/migration/dev_only
release/dev mode
```

---

## 8. Tipos privados em assinaturas

Condições recomendadas:

```text
if exposed function returns T, T must be exposed, abstract, or provided transitively
if exposed function accepts T, T must be nameable by caller
if exposed record has private fields, fields are hidden but type can remain opaque
if private constructor, consumers can receive/use value but not construct it
if type alias refers to private type, alias cannot leak private name
```

Caso clássico OCaml:

```ocaml
val f : T.t -> unit
```

`T.t` não pode aparecer em assinatura exposta se `T` não aparece no `.mli`, mesmo que `T.t` seja abstrato, porque consumidor não consegue nomear `T`. `T` precisa aparecer no `.mli`, pelo menos como tipo abstrato. Pia `.piai` deve aplicar regra equivalente antes de emitir `.mli`.

---

## 9. Supply chain

Contrato público pode gerar:

```text
SBOM
capability report
effect report
trust report
unsafe report
exposed surface report
secret-flow report
unseal report
migration report
```

Superfície de ataque externa começa com `exposed_items`. Itens não expostos não podem ser chamados diretamente, mas só são seguros se wrappers expostos verificarem policy antes de chamar internos.
