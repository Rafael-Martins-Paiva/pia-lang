# Pia — Pacotes e `pion` (especificação)

> **Status (0.0.1): CLI removida do `pia`.** Os subcomandos
> `pia pion *` foram removidos do binário: pacote é ferramenta
> externa (tipo npm/pip), não parte da linguagem. Este documento
> fica como especificação histórica da implementação embutida
> (a camada `Pia.Project` de manifesto/lock permanece na
> biblioteca para o loader; a extração da ferramenta é trabalho
> futuro fora do `pia`). Um protótipo mínimo já foi escrito em
> Pia (`tools/pion/main.pia`): `init`/`add`/`remove`/`install`/
> `verify` para dependências `path`, gerando manifesto/lock/
> vendor que o loader consome (com teste de regressão).
>
> **Status anterior: fase 1 (local) implementada, incluindo fechamento
> transitivo.** `pia.toml`/`pia.lock` com dependências `path`
> resolvidas transitivamente (o `pia.toml` de cada dependência é
> seguido; imports transitivos resolvem pelas raízes resolvidas),
> checksums sha256 da árvore + `contract_sha256` (hash dos `.piai`
> na árvore) verificados — junto com versão exata e path — em todo
> `check`/`build`/`run` quando um projeto é encontrado (subindo a
> partir do arquivo fonte), grants por verbo validados contra as
> capacidades/privilégios inferidos das dependências diretas e
> transitivas (`E_LOCK_CAP_NOT_GRANTED`/`E_PRIVILEGE_NOT_GRANTED`),
> escopos de path declarados (`filesystem.*(paths=[...])`) conferidos
> em literais e em narrowing/grants, e o grupo de comandos
> `pia pion init|lock|install|verify` — `install` verifica o lock e
> materializa as fontes pineadas em `.pion/vendor/<nome>/`.
> Assinatura Ed25519 de `.piai` com trust roots/revogação já está
> implementada no compilador (ver §5). Fontes de registry/git,
> escopos de permissão em runtime para valores dinâmicos, cache
> content-addressed de pacotes e publish permanecem especificação
> (fases 2+ abaixo).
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
src = "src"            # opcional: raiz de import dos módulos do pacote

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

`src` é a raiz de import dos módulos do próprio pacote (nome pontilhado →
caminho sob ela); omitido, vale o diretório do manifesto. É sempre relativo
e dentro do pacote — `src = "../fora"` é rejeitado na carga do manifesto.
Dependências resolvem os próprios imports sob a raiz delas, declarada ou não.

### `pia.lock` — resolução exata (gerado, diffável)

Para cada pacote resolvido, deterministicamente e sem paths absolutos:

| Campo | Conteúdo |
|---|---|
| `name`, `version` | identidade e versão exata (semver resolvido) |
| `source` | registry+URL, git+commit ou path — pinado, nunca implícito |
| `checksum` | sha256 da árvore de arquivos do pacote (`.pia`/`.piai`) |
| `contract_sha256` | sha256 dos `.piai` presentes na árvore do pacote (ordenados por path relativo; árvore sem `.piai` → hash do vazio) |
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
  **implementado**: escopos de path declarados via
  `#[privileges(filesystem.read/write(paths=[...]))]` são conferidos
  em literais (`E_PRIVILEGE_LIMIT`), narrowing e grants do `pia.toml`
  (escopos string preenchem o parâmetro `paths` declarado);
- path dinâmico é revalidado em runtime (normalização, rejeição de `..`,
  absoluto fora do escopo e escape por symlink) — permissão não é só
  compile-time; **hoje** essa revalidação em runtime existe apenas para
  `FilePathSafe` (`std_path.confine` resolve symlinks do prefixo
  existente), não para paths de privilégios de grants dinâmicos, que
  seguem obrigação declarada do escopo receptor;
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

## 5. Trust e assinatura — estado e restante

1. **Hash no lock primeiro — feito.** O `pia.lock` versionado e
   revisado em PR protege contra troca silenciosa de código/versão;
   adulteração aparece no diff (`checksum` da árvore +
   `contract_sha256`), verificado no compilador.
2. **Ed25519 de contratos — feito no compilador.** `.piai` pode ser
   assinado (`pia contract --sign-key`, `pia keygen`) e é verificado
   contra trust roots configuradas (`--trust-root`/`PIA_TRUST_ROOTS`)
   com revogação por chave/hash; em strict mode
   (`--strict`/`--release`/`[policy] strict`) contrato sem assinatura
   verificável é rejeitado mesmo sem roots. Falta, para o registry:
   assinatura do **publisher** sobre manifesto+artefato do pacote e
   keyring nomeado no projeto (`[trust]` no `pia.toml`: nome →
   fingerprint) ligando `require signed by …` a pacotes (não só a
   contratos avulsos).
3. **Yank/revogação de pacotes** entram com o registry: lista assinada
   consultada em modo `--locked`; versão revogada falha o build mesmo
   com hash certo. (Revogação de chaves/hashes de contrato já existe.)

---

## 6. Fases

1. **Projeto local — feito**: `pia.toml`/`pia.lock`, deps `path` com
   fechamento transitivo, hash de árvore + de contrato verificados no
   compilador, grants validados (diretos e transitivos), resolução de
   imports pelas raízes transitivas, `pion install` materializando
   `.pion/vendor/`. Sem rede. Falta desta fase: cache content-addressed
   de pacotes e usar o vendor como fonte preferencial quando os hashes
   baterem.
2. **Fontes remotas**: git pinado por commit — feito:
   `nome = { git = "<url>", rev = "<sha|branch|tag>" }` no manifesto
   (ou `pia pion add nome git:<url>[@<rev>]`); clone/checkout via CLI
   `git` num cache por rev (`PIA_PION_CACHE`, senão
   `~/.cache/pion/<nome>/<rev>`), lock com `source.kind="git"` +
   url + sha resolvido (branch repina no `pion update` via fetch +
   fast-forward), checksums de árvore/contrato como nas deps `path`.
   Falta: índice HTTP estático de registry (`version`/`registry`) e
   solver de versão; campo `source` do lock já prevê os dois. Anti
   dependency-confusion: fonte pinada por pacote, registry privado sem
   fallback, nomes possivelmente com escopo (`@dono/pacote`).
3. **Publish + assinatura de pacote** (§5), com auditoria por `.piai` no
   ato de publicar.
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
