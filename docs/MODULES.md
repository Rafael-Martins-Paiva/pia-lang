# Pia — Sistema de módulos

> Contrato de fronteira, capacidades, efeitos, trust e contrato público.  
> Perfil implementado e limitações: [`PROFILE.md`](PROFILE.md).

---

## 1. Fronteira de módulo

### Regra

```text
Nada atravessa a fronteira do módulo sem um #[expose(...)] explícito.
```

### Ambiente

```ocaml
type visibility = Internal | Exposed

type module_env = {
  internal : (string, item) Hashtbl.t;  (* tudo: só visível DENTRO do módulo *)
  exposed  : (string, item) Hashtbl.t;  (* só o que está em #[expose] *)
}
```

### Resolução

```text
lookup_inside module name  → internal ∪ exposed
lookup_outside module name → exposed
lookup_module m name       → m.exposed
```

O contexto de resolução precisa saber **o módulo corrente**. Olhar de dentro não exige `#[expose]`; olhar de fora exige. `#[expose]` controla fronteira, não visibilidade local.

### Raiz de import, pastas e fachada

A identidade de um módulo é o caminho pontilhado relativo à **raiz de import** do pacote: por convenção o diretório do `pia.toml`; `[package] src = "src"` no manifesto muda a raiz (override, sempre relativo e dentro do pacote). Pasta é só namespace — `auth.users` é `auth/users.pia` sob a raiz, importável de qualquer arquivo do pacote, sem `__init__`. Ordem de resolução de um import: raiz de fonte das dependências → raiz do próprio pacote → diretório do arquivo importador (legado depreciado, `W_IMPORT_FILE_RELATIVE`, apenas quando resolve dentro do pacote próprio) → stdlib; o `.piai` irmão é fallback em cada rota. O mesmo nome lógico vindo de dois arquivos (p.ex. `auth/users.pia` e `module users:` dentro de `auth.pia`, ambos carregados) é `E_IMPORT_DUPLICATE_MODULE`.

Um arquivo irmão da pasta — `auth.pia` ao lado de `auth/` — é a fachada do pacote: ele importa dos submódulos e lista os nomes no próprio `#[expose]`, re-exportando-os (a identidade do item continua a da origem, inclusive para tipos nominais; a origem precisa expor o nome). Pacote de um arquivo só dispensa a fachada: fica só `auth.pia`.

### Erros

```text
não exposto por crypto: _internal_pad
```
```text
Erro: import não exposto
  "_raw_read" NÃO está em #[expose] de storage.pia
  storage.pia expõe: Config, public_read, save_config
```

---

## 2. `#[expose]`

Forma:

```python
#[expose(encrypt, decrypt, Key)]
#[expose(public_read, save_config, Config)]
#[expose(all)]             # só dev + #[confirm(dev_only)], policy permitindo
#[expose(*)]               # alias só se a gramática final incluir; restrito
```

Checks:

- nome existe;
- não há duplicatas;
- tipo exposto tem contrato público;
- construtores/campos/métodos listados ou implicados por regra;
- capacidades não excedem `#[cap]`;
- efeitos não excedem `#[effect]` se envelope existir;
- trust do módulo é anexado;
- trust próprio do item não pode ser inventado localmente;
- assinatura não contém tipo interno indisponível;
- dependências transitivas de tipos são satisfeitas;
- `#[expose(all)]` exige `#[confirm(dev_only)]`;
- `#[expose(all)]` é rejeitado em `--release`;
- `#[policy(no_expose_all)]` bane `all` / `*`;
- `#[expose(*)] #[confirm(legacy)]` só em migração;
- `#[expose(*)] #[confirm(migration)]` só em migração verificada.

---

## 3. `#[cap]`

### Módulo

```python
#[cap(fs)]
#[cap(fs, net, rng)]
```

- `#[cap]` do módulo é teto absoluto;
- nenhuma função interna pode pedir mais;
- funções expostas carregam requisitos reais + teto aplicável;
- módulo sem `#[cap]` equivale a envelope vazio `{}` em perfil estrito;
- capacidades são verificadas estaticamente;
- caller precisa ter capacidades disponíveis.

### Função

```python
#[cap(fs)]             # explícita; subconjunto do módulo
```

- omitido herda teto do módulo para checagem;
- não pode pedir `net` se módulo só tem `fs`;
- exposta sem necessidade não obriga caller a fornecer `fs` se contrato diz puro;
- função interna não expande superfície externa.

### Valores de capacidade

```python
with fs: Fs, net: Net:
    ...
```

- `with` fornece autoridade real;
- `#[cap]` registra requisito; `with` fornece prova;
- capacidade não pode ser forjada;
- perfil `no_ambient_capabilities` proíbe autoridade global;
- perfil linear proíbe duplicação;
- atenuação produz capacidade menor;
- `RootCapability` no `main` é a raiz explícita;
- plugins recebem só o que for passado.

---

## 4. `#[effect]`

```python
#[effect(pure)]
#[effect(io)]
#[effect(fs)]
#[effect(net)]
#[effect(rng)]
#[effect(env)]
#[effect(stdio)]
#[effect(time)]
#[effect(fail)]
#[effect(async)]
#[effect(spawn)]
#[effect(unsafe)]
```

### Regras

- `pure` = sem efeitos observáveis;
- efeito não pode ser escondido;
- efeito não pode ser inferido como ausente sem verificação;
- efeitos se propagam;
- efeitos são expostos no contrato;
- módulo pode declarar envelope;
- função pode declarar efeito próprio restrito ao envelope;
- `#[effect(pure)]` em função não pode chamar função `io`;
- `#[cap(net)]` não substitui `#[effect(net)]`; são eixos complementares.

---

## 5. `#[trust]`

### Módulo

```python
#[trust(signed "release-key.pub")]
#[trust(signed "release-key.pub", hash "sha256:...")]
#[trust(hash "sha256:...")]
```

Trust do módulo propaga para todo item exposto.

### Consumidor

```python
#[trust(require signed)]
#[trust(require signed by "release-key.pub")]
```

Checks:

- assinatura válida;
- chave de assinatura pertence a trust root;
- hash confere;
- source está em allowlist;
- pacote não foi revogado, se metadado disponível;
- trust não pode ser injetado por dados não confiáveis;
- exceção em allowlist é explícita e registrada;
- builds `unseal`, `legacy`, `dev_only`, `migration`, `release` não contaminam cache.

### Projeto

```python
#[trust(root  "release-key.pub")]
#[trust(allow "github.com/acme/*")]
```

---

## 6. `#[data]`

```python
#[data(secret)]
API_KEY = Env.get("API_KEY")

#[data(public)]
VERSION = "1.0"
```

- `secret` não pode chegar a sink público;
- `public` pode ser impresso/emitido conforme sink;
- transformações preservam classificação salvo regra;
- `declassify` / `release` exige autorização;
- logs e outputs precisam considerar `secret`, `public`, `tenant`, `trusted`, `untrusted`;
- separação `secret/public` é confidencialidade;
- separação `trusted/untrusted` é integridade.

---

## 7. Exposição parcial

### Wrapper

```python
#[expose(public_read)]
#[cap(fs)]

def public_read(path: str) -> bytes:
    if not path.startswith("public/"):
        raise PermissionError(path)
    return _raw_read(path)

def _raw_read(path: str) -> bytes:
    return fs.read(path)
```

- `public_read` é a única porta;
- `_raw_read` continua interno;
- wrapper aplica policy;
- autoridade ampla permanece dentro;
- autoridade atenuada atravessa;
- consumidor não pode importar `_raw_read`;
- testes não devem expor `_raw_read` só para facilidade.

### Capacidade atenuada

```text
Fs → PublicReadFs
Fs → TenantFs
Fs → TempDirFs
Net → HostAllowlistNet
Net → ReadOnlyNet
Db → TenantDb
Db → ReadOnlyDb
Rng → ScopedRng   (restringir uso por wrapper, nunca promover para autoridade maior)
```

---

## 8. Contrato público `.piai`

Campos conceituais:

```text
module name
version
exposed_items
exposed_types
exposed_constructors
exposed_fields
exposed_effects
module_cap_ceiling
function_required_caps
caller_required_caps
trust
trust_requirements
data_labels
policy
origin
hash
signature
dependencies
exposed_contract_version
```

### Exemplo

```text
module storage
  expose Config, public_read, save_config
  cap fs
  effect io
  trust unsigned
  public_read : str -> bytes
    cap fs
    effect io
  save_config : Config -> unit
    cap fs
    effect io
  Config
    fields exposed according to contract
    constructors exposed according to contract
```

### OCaml `.mli`

Se backend OCaml, Pia gera `.mli`. OCaml esconde tudo não listado. Pia precisa verificar antes que `.mli` resultante typechecka. Caso clássico:

```ocaml
(* val f : T.t -> unit *)
(* val make_t : unit -> T.t *)
```

`T.t` não pode aparecer em assinatura exposta se `T` não estiver exposto ou não puder ser nomeado. Opaco `T.t` pode atravessar só se `T` aparecer no `.mli`, mesmo sem expor construtores. Tipos em assinaturas privadas não podem vazar.

---

## 9. Modo dev

```bash
build --unseal=storage
build --unseal=*
build --release
```

### `--unseal`

- `--unseal=storage` libera só `storage`;
- `--unseal=*` libera tudo com warning;
- `--unseal` não muda `#[expose]` no fonte;
- `--unseal` só em dev;
- `--unseal` não pode gravar contrato público de release;
- `--unseal` não pode herdar trust extra;
- `--unseal` não pode reutilizar cache dev como cache release.

### `#[expose(all)]`

```python
#[expose(all)]
#[confirm(dev_only)]
```

- exige `#[confirm(dev_only)]`;
- `#[confirm(dev_only)]` rejeitado em release;
- `#[policy(no_expose_all)]` bane `all`;
- `#[policy(no_expose_all_in_release)]` bane só release;
- preferir lista explícita antes de subir.

### Legacy

```python
#[expose(*)]
#[confirm(legacy)]
```

ou

```python
#[expose(*)]
#[confirm(migration)]
```

- `legacy` para escape temporário;
- `migration` para migração automática verificada;
- não usar em produção;
- sempre com policy checks.

---

## 10. Migração

```bash
pia migrate --expose-from-imports src/
```

Passos:

1. escanear `from X import Y`;
2. adicionar `Y` ao `#[expose]` de `X`;
3. rodar typechecker;
4. detectar `getattr`, `eval`, import dinâmico, reflexão;
5. detectar imports de nomes `_...`;
6. sugerir wrappers atenuados;
7. reduzir lista depois;
8. rejeitar `all` em release.




---

## 11. Submódulos

```python
#[expose(read, write)]
module storage_public:
    def read(p: str) -> bytes: ...
    def write(p: str, b: bytes) -> unit: ...

def _raw(p: str) -> bytes:
    ...
```

- `storage_public` tem `#[expose]` própria;
- dentro dele, só `read`,`write` atravessam;
- módulo pai só expõe `storage_public` ou itens reexportados explicitamente;
- `_raw` no pai não fica visível porque `storage_public` foi exposto.

---

## 12. OCaml: `.mli` como mecanismo pronto

OCaml hoje separa `.ml` e `.mli`; o que não está no `.mli` não é visível. O problema real de Pia não é sintaxe; é **o compilador precisa inverter o default**.

OCaml default: sem `.mli`, ou com `.mli` incompleto, tudo relevante pode ser público. Pia regra: `#[expose]` no módulo gera `.mli`, e o resolver consulta `exposed` fora.

Caminho curto se Pia gera OCaml:

```ocaml
(* storage.ml gerado *)
let public_read ... = ...
let save_config ... = ...
let _raw_read ... = ...
```
```ocaml
(* storage.mli gerado a partir de #[expose] *)
val public_read : string -> bytes
val save_config : Config.t -> unit
```

Tudo que não está no `.mli` fica invisível. Contrato `.piai`, se existir, é a versão Pia nativa do mesmo contrato.

---

## 13. Comparação com linguagens conhecidas

### OCaml

```ocaml
(* .ml + .mli *)
```
- tudo público sem `.mli`, restrito com `.mli`;
- `.mli` separado pode divergir;
- Pia centraliza `#[expose]` no módulo e gera `.mli`.

### Rust

```rust
pub fn foo() {}
pub struct S {}
```
- privado por padrão;
- `pub` item a item;
- `pub(crate)`, `pub(super)`, reexports;
- Pia lista saída no topo.

### Swift

- `internal`, `public`, `private`, `fileprivate`, `open`;
- verboso; Pia usa lista centralizada.

### Python

- `_nome` convenção; `__name__` mangling em classes não é segurança de módulo; `__all__` só afeta `*`, não `import X.name`.
- Pia usa verificação estrutural.

### Austral

- módulos com interface `.aei` e body `.aeb`;
- interface lista exports; Pia usa `#[expose]` no topo.

### Wasm Component Model / capability languages

- fronteira explícita;
- autoridade concedida, não ambiente;
- contratos verificáveis;
- Pia combina com trust, efeitos e classes de dados.
