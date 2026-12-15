# Pia — Pacotes e `pion` (especificação)

> **Status: fase 1 (local) implementada.** `pia.toml`/`pia.lock` com
> dependências `path`, checksums sha256 da árvore verificados em todo
> `check`/`build`/`run` quando um projeto é encontrado (subindo a
> partir do arquivo fonte), grants por verbo validados contra as
> capacidades inferidas das dependências (`E_LOCK_CAP_NOT_GRANTED`) e
> o grupo de comandos `pia pion init|lock|install|verify`. Fontes de
> registry/git, escopos de permissão em runtime, vendor/cache,
> assinatura e publish permanecem especificação (fases 2+ abaixo).
> O perfil implementado continua sendo [`PROFILE.md`](PROFILE.md).
> Este documento existe para que o desenho de pacotes não precise ser
> reinventado depois, e para que decisões de segurança fiquem registradas
> antes de virarem código. A fronteira core/biblioteca está em
> [`CORE.md`](CORE.md); o modelo de confiança atual, em
> [`SECURITY.md`](SECURITY.md) §8 e [`MODULES.md`](MODULES.md) §5.

---

## 1. Objetivo

`pion` é o gerenciador de pacotes do Pia, no papel de `pip`/`npm`/`cargo`:
resolve dependências, baixa fontes, verifica integridade e entrega ao
compilador uma árvore exata e auditável. O diferencial do Pia é que o
compilador consegue auditar o que outros ecossistemas não auditam:
API exposta (`.piai`), caps/efeitos inferidos e hashes — de forma
determinística.

Princípios de segurança, em ordem:

1. **Cofre fechado por padrão** — dependência nasce sem privilégio nenhum.
2. **Nada se executa na instalação** — sem install scripts, hooks de build
   ou código nativo. Pacote é fonte `.pia` + manifesto.
3. **Lock é a âncora de confiança** — versão exata + hash de tudo, verificado
   em todo `check`/`build`/`run`, não só no download.
4. **Privilégio novo é diff revisável** — update que pede capacidade nova
   exige aprovação explícita do projeto consumidor.
5. **Sem fallback silencioso** — fonte privada configurada nunca degrada
   para fonte pública sem registro no lock.

---

## 2. Arquivos

### `pia.toml` — manifesto (editado por humanos)

```toml
[package]
name = "minha-app"
version = "0.1.0"

[dependencies]
storage = { path = "../storage" }   # fase local; depois registry/git
csv = "2.3.1"                       # range; a versão exata vai para o lock

[permissions.storage]               # grants por dependência (ver §3)
fs.read  = ["data/public/**"]
fs.write = ["data/out/**"]

[permissions.csv]
fs.read = ["data/in.csv"]

[policy]
no_ambient_capabilities = true
require_trusted_imports = true
```

### `pia.lock` — resolução exata (gerado, diffável)

Para cada pacote resolvido, deterministicamente e sem paths absolutos:

| Campo | Conteúdo |
|---|---|
| `name`, `version` | identidade e versão exata (semver resolvido) |
| `source` | registry+URL, git+commit ou path — pinado, nunca implícito |
| `checksum` | sha256 da árvore de arquivos do pacote |
| `contract_sha256` | sha256 do `.piai` gerado ao checar o pacote |
| `capabilities` | caps pedidos pela lib vs. grants concedidos no projeto |
| `dependencies` | arestas da árvore resolvida |
| `publisher` / assinatura | fase posterior (ver §5) |

O nome é `pia.lock` porque quem verifica é o compilador, não só a ferramenta.

### Relacionados

- **Cache content-addressed** (`~/.cache/pion/`): pacotes endereçados pelo
  hash e reverificados a cada uso — cache envenenado não passa.
- **`pion vendor`**: copia as fontes exatas do lock para `.pion/vendor/`
  no repo (offline, auditoria, ar seco). O compilador prefere vendor
  somente se os hashes baterem com o lock.
- **Artefato de pacote**: arquivo do pacote publicado (allowlist de
  `[publish]` no manifesto) + manifesto + `.piai` de cada módulo exposto.

---

## 3. Permissões: escada de granularidade

Grants são declarados **por dependência** no `pia.toml` do projeto
consumidor. A biblioteca declara a necessidade no fonte (`#[cap(…)]`,
inferida e conferida); o projeto concede o teto. Efetivo =
pedido ∩ concedido ∩ policy do app — qualquer camada negando, nega.

A profundidade é progressiva; o usuário para no nível que quiser:

| Nível | Exemplo | Significado |
|---|---|---|
| 0 — módulo | *(sem grants)* | Só **processar** (computar em memória). Default |
| 1 — verbo+recurso | `fs.read`, `fs.write`, `net.connect`, `env.read` | Pode ler / escrever / conectar |
| 2 — escopo | `fs.write = ["data/out/**"]`, `net.connect = ["api.exemplo.com"]`, `env.read = ["APP_*"]` | Só dentro daquele escopo |
| 3 — operação fina | `fs.delete`, `fs.append`, `net.listen`, `process.exec`, `db.write` | Apagar ≠ escrever; executar programa à parte, sem shell |

Regras:

- **processar** (computação pura) nunca precisa de grant;
- **apagar** e **executar** nunca vêm embutidos em "escrever"/"ler" —
  são destrutivos e sempre explícitos;
- escopos v1 são subconjuntos decidíveis: path exato, `prefixo/**`,
  host exato, prefixo de variável de ambiente. Sem regex/glob arbitrário;
- path dinâmico é revalidado em runtime (normalização, rejeição de `..`,
  absoluto fora do escopo e escape por symlink) — permissão não é só
  compile-time;
- efeitos continuam derivados pelo compilador das operações gated;
  o usuário configura **autoridade** (caps+escopo), não efeitos;
- grant maior que o pedido da dependência aparece como over-grant
  no `pion audit`.

A sintaxe fina (`fs.read` vs. `fs_read`) e os códigos de diagnóstico
(`E_LOCK_*`, `E_CAP_NOT_GRANTED`…) serão fixados quando a linguagem
estiver completa e as primeiras operações privilegiadas existirem —
permissão sem operação gated é só rótulo (ver `CORE.md` §3, regra 3).

---

## 4. Comandos previstos (futuros)

```text
pion init | add | remove        # projeto e dependências
pion install --locked           # instala exatamente o lock, verificando hashes
pion lock                       # (re)gera pia.lock a partir de pia.toml
pion update [pacote]            # mostra diff de versão/API/permissões antes
pion vendor                     # copia fontes pinadas para o repo
pion tree | why <pacote>        # árvore de dependências e justificativas
pion audit                      # hashes, API exposta, caps pedidos/concedidos
pion verify                     # confere lock × cache/vendor × fontes
pion publish                    # fase tardia, com auditoria por contrato
```

Integração com o compilador: `pia check/build/run/test` em modo projeto
descobre `pia.toml`/`pia.lock`, verifica hashes **antes** de parsear
fontes de dependências e falha em divergência; `--release` exige lock
para dependências externas. Modo single-file atual permanece válido
para a árvore de módulos locais ao arquivo.

---

## 5. Trust e assinatura — decisão adiada, com gatilho

Hoje `#[trust(signed/hash/root/allow …)]` é conferido estruturalmente,
sem verificação criptográfica (ver `PROFILE.md`). Para o `pion`, a ordem
proposta é:

1. **Hash no lock primeiro.** O `pia.lock` versionado e revisado em PR já
   protege contra troca silenciosa de código/versão; adulteração aparece
   no diff. Custo baixo, sem cripto nova no compilador (que hoje tem zero
   dependências externas).
2. **Ed25519 antes de registry público/`publish`.** Assinatura do
   publisher sobre manifesto+contrato, keyring nomeado no projeto
   (`[trust]` no `pia.toml`: nome → fingerprint), `require signed by …`
   virando verificação real. A rota de implementação (OCaml próprio
   auditado, lib vendorizada ou ferramenta do sistema) é decisão dessa
   fase, não de agora.
3. **Yank/revogação** entram com o registry: lista assinada consultada
   em modo `--locked`; versão revogada falha o build mesmo com hash certo.

---

## 6. Fases (todas depois da linguagem completa)

1. **Projeto local**: `pia.toml`/`pia.lock`, deps `path`, cache por hash,
   `vendor`, verificação integrada ao compilador, sem rede.
2. **Fontes remotas**: git pinado por commit e/ou índice HTTP estático de
   registry; campo `source` do lock já prevê os dois. Anti
   dependency-confusion: fonte pinada por pacote, registry privado sem
   fallback, nomes possivelmente com escopo (`@dono/pacote`).
3. **Publish + assinatura** (§5), com auditoria por `.piai` no ato de
   publicar.
4. **Auditoria contínua**: `pion audit` com diff entre locks (arquivos,
   API, permissões), SBOM exportável, advisories quando houver suporte.

## 7. Ameaças cobertas e não cobertas

Cobertas pelo desenho: troca silenciosa de versão/código (hash no lock),
escalada de privilégio em update (diff + aprovação), dependência transitiva
surpresa (árvore no lock, default sem privilégio), cache envenenado
(endereçamento por hash + reverificação), confusion de fonte (pin de
`source`), código executado na instalação (inexistente por desenho).

Não cobertas sozinhas por lock/hash: typosquatting de nome, publisher
malicioso legítimo dentro dos grants concedidos, bug de parser/checker
sobre fonte não confiável (exige robustez/fuzzing do compilador), regra de
negócio errada do próprio projeto. Isso fica registrado para não vender
o `pion` como prova de segurança.
