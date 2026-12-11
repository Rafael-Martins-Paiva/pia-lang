# Pia — Documentação da linguagem

> **Status:** referência ampla; perfil verificado e executável implementado. Ver [`PROFILE.md`](PROFILE.md).  
> **Nome do projeto:** `pia`.  
> **Implementação do compilador:** OCaml.  
> **Extensão proposta para fontes Pia:** `.pia`.  
> **Extensão proposta para contrato público gerado:** `.piai`.

---

## 1. Visão geral

**Pia** é uma linguagem estaticamente tipada, orientada a segurança estrutural, capacidades explícitas, efeitos verificáveis, privacidade de módulo e procedência confiável. Seu módulo não é um namespace aberto: é um **cofre fechado por padrão**.

Objetivos:

- nada sai de um módulo sem declaração explícita;
- capacidades de acesso a recursos não são ambientais por padrão;
- efeitos perigosos são visíveis no tipo e no contrato público;
- procedência e confiança podem ser exigidas por módulo e por chamada;
- dados sensíveis não podem fluir silenciosamente para sumidouros públicos;
- segurança de memória e concorrência são parte da base da linguagem;
- caminhos inseguros, quando existirem, são explícitos, confinados e auditáveis;
- o contrato público pode ser gerado sem expor código interno.

Pia toma como referências modelos de segurança de Rust, Swift, Wasm Component Model, Austral, Capa e sistemas de efeitos e controle de fluxo de informação. Ao mesmo tempo, corrige o default aberto de OCaml e Python: **nada é público por acidente**.

---

## 2. A regra única de módulo

### 2.1 Fronteira fechada

No topo de um módulo, a lista `#[expose: ...]` declara tudo que pode ser visto por quem importa o módulo:

```python
# crypto.pia

#[expose: encrypt, decrypt, Key]
#[cap:    rng]
#[effect: pure]
#[trust:  signed "release-key.pub"]

def encrypt(msg: bytes, key: Key) -> bytes:
    ...

def decrypt(msg: bytes, key: Key) -> bytes:
    ...

def _internal_pad(x: bytes) -> bytes:
    ...
```

Consequências:

- `encrypt`, `decrypt` e `Key` são visíveis fora;
- `_internal_pad` não existe do ponto de vista externo;
- toda função e valor interno permanece invisível fora do módulo;
- privacidade é **estrutural**, não convenção de nome;
- `_nome` pode ser usado por clareza, mas `_` não concede nem remove exposição;
- a lista `#[expose]` é centralizada, declarativa e verificável;
- funções internas não precisam ser publicadas só para testes; testes internos ou portas atenuadas são preferíveis.

### 2.2 Regra única

```text
Nada atravessa a fronteira do módulo sem um #[expose: ...] explícito.
```

Em termos de resolução de nomes:

```ocaml
type visibility = Internal | Exposed

type module_env = {
  internal : (string, item) Hashtbl.t;
  exposed  : (string, item) Hashtbl.t;
}
```

Regra:

```text
Dentro do módulo:    internal ∪ exposed
Fora do módulo:      só exposed
```

Ao cruzar a fronteira, o resolver consulta `exposed`, não `internal`. A regra aplica-se a funções, tipos, valores, construtores, exceções e submódulos que o contrato não incluir.

### 2.3 O que atravessa carrega compromissos

Cada item exposto carrega, no contrato público:

- seu nome e tipo;
- as capacidades que pode exigir, `#[cap: ...]`;
- o teto herdado ou explícito do módulo;
- seus efeitos, `#[effect: ...]`;
- o `#[trust: ...]` do módulo e restrições próprias do item, quando existirem;
- precondições, pós-condições e políticas verificáveis, quando especificadas;
- origem e procedência verificável do pacote/módulo.

O que não está em `#[expose]` não faz parte da superfície de ataque externa: **não pode ser importado, chamado, forjado ou inspecionado** pelo consumidor.

---

## 3. Exposição

### 3.1 Forma

A declaração aparece uma vez, no topo do módulo:

```python
#[expose: public_read, save_config, Config]
#[cap:    fs]
#[effect: io]

...
```

### 3.2 Regras estáticas

1. Cada nome listado em `#[expose]` precisa existir no módulo.
2. Um nome inexistente é erro de compilação.
3. Um nome interno não pode ser importado externamente apenas por convenção.
4. A superfície pública é exatamente a lista `#[expose]`, salvo modo dev/build `unseal` explicitamente permitido.
5. Um item exposto não pode exigir mais capacidades do que o envelope do módulo permite.
6. Um item exposto não pode expor tipo interno sem também expor ou fornecer esse tipo no contrato público.
7. Construtores, campos e métodos não atravessam automaticamente só porque o tipo foi exposto; precisam entrar no contrato declarado.
8. `#[expose: ...]`, `#[cap: ...]`, `#[effect: ...]` e `#[trust: ...]` são verificados, não decoração inerte.

### 3.3 Exposição parcial: wrappers como porta estreita

Para expor uma versão mais restrita de uma operação interna mais poderosa, exponha apenas um wrapper:

```python
# storage.pia

#[cap: fs]
#[effect: io]
#[expose: public_read]

def public_read(path: str) -> bytes:
    if not path.startswith("public/"):
        raise PermissionError(path)
    return _raw_read(path)

def _raw_read(path: str) -> bytes:
    return fs.read(path)
```

Fora do módulo:

```python
from storage import public_read      # ok
from storage import _raw_read        # erro: não exposto
```

`public_read` é a única porta. `_raw_read`, internamente, pode ler qualquer caminho; `public_read`, na fronteira, aplica a política. É o padrão de **capacidade atenuada**: autoridade ampla permanece dentro; autoridade restrita atravessa.

### 3.4 Submódulos

Um submódulo tem sua própria fronteira e sua própria lista `#[expose]`. O módulo pai expõe o submódulo ou itens selecionados conforme o contrato; nada dentro do submódulo vaza porque o pai foi exposto.

### 3.5 `#[expose: all]`

`#[expose: all]` **não** é o default e não deve ser escrito em produção.

Regras:

```python
#[expose: all]
#[confirm: dev_only]
module storage_tests:
    ...
```

- `#[expose: all]` só é aceito com `#[confirm: dev_only]`;
- `#[confirm: dev_only]` é rejeitado em `build --release`;
- projetos podem banir `all` globalmente com `#[policy: no_expose_all]`;
- `#[expose: *]` / `#[expose: all]` não substitui migração verificada;
- se permitido por build `--unseal`, é liberação operacional temporária, não mudança permanente de código.

### 3.6 Modo dev: liberar tudo sem virar hábito

Diretivas de build podem abrir um cofre só naquele build:

```bash
build --unseal=storage      # libera storage só neste build
build --unseal=*            # libera tudo; emite warning
build --release             # rejeita #[confirm: dev_only], se aplicável
```

Regras:

- `--unseal` não altera o código-fonte;
- `--unseal` não pode fluir para cache de trust de builds de release;
- `--unseal` emite warnings explícitos;
- `--unseal=*` é permitido só em dev, se o projeto não banir;
- projetos seguros podem rejeitar `--unseal=*`;
- builds de release rejeitam `#[expose: all]`, `#[confirm: dev_only]`, `--unseal`, `--legacy-visibility`, quando proibidos pela política.

---

## 4. Capacidades

### 4.1 Duas camadas

Pia separa **permissão estática de pedido** de **autoridade em tempo de execução**.

#### Nível módulo

```python
#[cap: fs]             # teto absoluto: nada neste módulo pede mais que fs
#[cap: fs, net]        # teto maior
```

O `#[cap]` do módulo é o envelope. Nenhuma função interna pode pedir capacidade fora desse teto.

#### Nível função

```python
#[cap: fs]             # explícita, precisa ser subconjunto do módulo
```

- função com `#[cap]` omitido usa o teto do módulo como **limite permitido**, não necessariamente como requisito real; o contrato registra `cap_requerida` inferida ou verificada;
- função com `#[cap: fs]` só pode usar `fs`, desde que `fs ⊆ cap_módulo`;
- função exposta carrega no contrato sua necessidade real ou o teto aplicável;
- função pura não precisa receber capacidades;
- chamador precisa ter, no `with`, as capacidades exigidas pela função chamada.

#### Capacidades como valores

Além do atributo `#[cap]`, Pia trata capacidades como valores **não forjáveis**. Em perfil estrito, `no_ambient_capabilities`, não existe autoridade global: `fs`, `net`, `rng`, `db`, `env`, `stdio` só funcionam se uma capacidade adequada tiver sido passada.

```python
with fs: Fs, net: Net, rng: Rng:
    ...
```

Uma capacidade linear:

- não pode ser criada “do nada”;
- não pode ser duplicada;
- pode ser transferida, consumida ou prestada dentro da regra linear;
- pode ser atenuada, nunca ampliada por quem recebeu autoridade restrita;
- pode ser encapsulada dentro de um wrapper que expõe operação mais segura;
- só chega a plugins ou módulos se o chamador tiver recebido e decidido repassá-la.

O `main` recebe a autoridade raiz e a distribui explicitamente, conforme o princípio do menor privilégio.

### 4.2 Capacidades iniciais

Nomes iniciais propostos:

```text
Fs       RootCapability   Net       Db
Rng      Env              Stdio     Time
Plugin   Crypto           Process   Unsafe
```

Exemplos conceituais:

```text
Fs::read(path), Fs::write(path, bytes)
Net::request(method, url, body?)
Db::query(TrustedSqlString)
Rng::bytes(n)
Env::get(name)
Stdio::write(stderr, msg)
```

### 4.3 Checagem

```text
Módulo    #[cap: fs]        cap_módulo = {fs}
Função    omitido            limite permitido = cap_módulo;
                            cap_requerida(f) é inferida/verificada
Função    #[cap: fs]        cap_requerida(f) = {fs};
                            cap_requerida(f) ⊆ cap_módulo
Chamador  with fs: Fs        cap_chamador = {fs};
                            cap_requerida(f) ⊆ cap_chamador
```

Regras precisas:

```text
cap_requerida(f) ⊆ cap_módulo(m)
cap_declarada(f), se explícita, ⊆ cap_módulo(m)
cap_requerida(f) ⊆ cap_chamador(caller)
```

### 4.4 Erro exemplo

```text
Erro: capacidade fora do envelope
  storage.pia, linha 8 — função "sync"

  envelope do módulo: #[cap: fs]
  função pede:        #[cap: net]   ← excede o teto

  dica: mova "sync" para um módulo com #[cap: fs, net],
        ou remova "net" desta função.
```

```text
Erro: capacidade faltando
  main.pia:22 — chamada a net.get em fetch_config

    raw = http_get(url)
          ^^^^^^^^ requer "net"

  chamado de main.pia:33 (dentro de `with fs: Fs`)

  dica: `with fs: Fs, net: Net:` resolve.
```

### 4.5 Capacidade atenuada

Uma capacidade `Fs` pode ser transformada em `PublicReadFs`, por exemplo:

- `PublicReadFs::read_public(path)` só lê `public/`;
- `Fs` original permanece dentro do módulo autorizado;
- consumidor recebe `PublicReadFs`, não `Fs`;
- consumidor não pode promover `PublicReadFs` para `Fs`.

---

## 5. Efeitos

### 5.1 Princípio

Um tipo de retorno diz **o que** volta. Um sistema de efeitos diz **o que mais a função faz no mundo**. Todo efeito relevante deve ser conhecido pelo compilador e pelo chamador.

```python
#[effect: pure]
def _parse(raw: bytes) -> Config:
    ...

#[effect: io]
def save_config(cfg: Config) -> unit:
    ...

#[effect: net]
def get(url: UrlTrusted, timeout: int = 30) -> bytes:
    ...
```

### 5.2 Classes de efeito

Conjunto inicial:

```text
pure       sem efeitos observáveis
io         I/O genérica
fs         acesso a arquivos
net        rede
rng        aleatoriedade
env        ambiente/variáveis
stdio      entrada/saída padrão
time       relógio/tempo
fail       falha/exceção verificada
async      assincronia
spawn      concorrência
unsafe     escape hatch inseguro
```

### 5.3 Regras

- `pure` significa `effect_real(f) = ∅`; não pode ser combinado com `rng`, `io`, `net`, `fs`, `env`, `time`, etc.;
- `pure` proíbe leitura/escrita de arquivo, rede, banco, ambiente, relógio, aleatoriedade, mutação observável e saída;
- efeitos não podem ser “escondidos” em chamadas internas;
- efeitos fluem para chamadores, salvo encapsulamento por biblioteca segura;
- efeitos perigosos podem ser abstraídos: uma biblioteca pode expor `SafeQuery`, escondendo `UnsafeQuery` internamente;
- quem constrói a biblioteca segura pode precisar do efeito bruto; consumidores da API segura não o carregam;
- `#[effect: ...]` do módulo, quando usado, define envelope; função pode declarar efeitos próprios se permitido, sempre restrito ao envelope;
- checks principais:

```text
effect_real(f) ⊆ effect_módulo(m), se houver envelope
effect_real(f) ⊆ effect_chamador(caller)
effect_declarado(f), se explícito, não pode conter efeito proibido
#[effect: pure] é equivalente a effect_real(f) = ∅
```
- `#[cap]` exige autoridade; `#[effect]` registra consequência. Normalmente rede exige **ambos**: `#[cap: net]` e `#[effect: net]`;
- efeitos aparecem no contrato `.piai` / `.mli` gerado.

---

## 6. Trust e supply chain

### 6.1 Princípio

O que atravessa a fronteira carrega procedência. Um módulo não pode simplesmente afirmar confiança no próprio código; o build verifica assinaturas, hashes, origem, allowlists e políticas.

```python
# crypto.pia

#[trust:  signed "release-key.pub", hash "sha256:abc…"]
#[expose: encrypt, Key]
def encrypt(msg: bytes, key: Key) -> bytes:
    ...
```

Chamador:

```python
from crypto import encrypt

#[trust: require signed by "release-key.pub"]
def login(user: User) -> Token:
    return encrypt(user.password, key)
```

### 6.2 Formas

```python
#[trust: signed "release-key.pub"]
#[trust: signed "release-key.pub", hash "sha256:abc…"]
#[trust: hash "sha256:abc…"]
#[trust: require signed]
#[trust: require signed by "release-key.pub"]
#[trust: reject if unsigned]
```

Projeto:

```python
#[trust: root   "release-key.pub"]
#[trust: allow  "github.com/acme/*"]
#[policy: require_trusted_imports]
```

### 6.3 Propagação

- `#[trust]` do módulo viaja junto com cada item exposto;
- consumidor vê a procedência no contrato público;
- caller `#[trust: require ...]` exige que a origem do item satisfaça a política;
- `_internal_pad`, `_raw_read`, `_format` não carregam trust nenhum externamente porque nem existem fora;
- a superfície examinável para supply chain é exatamente `#[expose]`;
- exceções podem ser adicionadas a allowlist, por módulo/pacote, com registro;
- exceções não podem ser injetadas por dados não confiáveis.

### 6.4 Exemplo de erro

```text
Erro: dependência não confiável
  app.pia:5 — login
  encrypt vem de crypto (não assinado)
  política: #[trust: require signed]
  dica: adicione "crypto" à lista de exceções, ou assine o pacote.
```

---

## 7. Fluxo de informação e dados sensíveis

### 7.1 Confidencialidade

Dados podem carregar rótulo:

```python
#[data: secret]
API_KEY = Env.get("API_KEY")

#[data: public]
VERSION = "1.0"
```

Regras:

- `#[data: secret]` não pode fluir para `print`, logs públicos, rede não autorizada, páginas públicas ou relatórios públicos;
- `print` é sumidouro público e aceita só dados `public`, salvo regra explícita;
- `secure_log` pode ser um sumidouro autorizado para `secret`, se a política permitir;
- saídas derivadas de `secret`, como `len(API_KEY)`, permanecem `secret`, salvo regra de desclassificação específica;
- `hash(API_KEY)`, `encrypt(API_KEY)`, `len(cipher)` não viram `public` automaticamente;
- qualquer **desclassificação** (`declassify`, `release`, `audit_release`) é explícita, tipada, justificada e auditável;
- remoção de segredo deve ocorrer por transformação projetada, não por acidente.

### 7.2 Integridade

Dados podem ter integridade:

```text
Untrusted<T>      veio de fora; não pode ser usado em decisão sensível
Trusted<T>        foi validado/sanitizado por construtor seguro
UserInput         baixa integridade
Authorized        prova/token de autorização
TenantScoped<T>   dado marcado com tenant + prova de acesso
```

Input do usuário nasce `Untrusted`. Para uso em autorização, query, comando, URL, HTML, caminho, template ou decisão crítica, precisa passar por validação/sanitização que produza o tipo adequado.

### 7.3 Separação por tenant

Modelo conceitual:

```text
TenantScoped<T>
TenantId
UserId
Role
Permission
AuthorizationProof
```

Regras conceituais:

- dados de um tenant não podem fluir para resposta, log restrito, cache ou query de outro tenant sem `declassify`/autorização explícita;
- `TenantScoped<T>` só pode ser construído com prova de que o tenant atual corresponde ao tenant do dado;
- filtros por `tenant_id` não são opcionais quando o tipo exige isolamento;
- queries sensíveis exigem capacidade `Db` atenuada por tenant;
- autorização é verificada no backend, não apenas na UI.

---

## 8. Tipos

### 8.1 Tipos básicos

```text
unit
bool
int
float
str
bytes
char
list[T]
array[T]?          (somente se semântica de memória for definida)
option[T]
result[T, E]
map[K, V]?
set[T]?
```

### 8.2 Records

```python
#[derive: eq, show]
record Config:
    host: str
    port: int = 443
```

Regras iniciais:

- campos são internos até o contrato dizer o contrário;
- `#[derive: eq, show]` gera igualdade/exibição quando permitido;
- `show` não pode imprimir `secret` em sink público;
- construtores e campos seguem exposição explícita;
- valores imutáveis são preferidos; mutação exige regra linear/ownership e efeito visível.

### 8.3 Enums / unions

```python
match cfg.port:
    case 443: print("modo seguro")
    case 80:  print("tráfego em claro")
    case _:   print(f"porta custom: {cfg.port}")
```

Conjunto inicial:

```text
enum
match / case
pattern matching
guards
exhaustiveness checking
constructors explícitos
```

### 8.4 Tipos opacos

Tipos opacos impedem que `string`, `bytes`, `int` ou `Url` cru sejam usados em sinks perigosos.

Exemplos:

```text
TrustedSqlString   só produzido por API parametrizada; concatenação crua proibida
SafeHtml           só produzido por escaping/sanitização segura
UrlTrusted         URL validada contra allowlist/protocolo/destino
UrlUntrusted       URL construída a partir de input não validado
ShellCommand       só produzido por construção segura, sem interpolação crua
FilePathSafe       caminho confinado/validado
Secret<T>          dado classificado como secret
Public<T>          dado liberado
TenantScoped<T>    dado marcado com tenant + prova
NonEmpty<T>
Email
UserId
Key                chave criptográfica opaca
```

### 8.5 Prevenção por construção

Objetivos:

```text
SQL injection       → sink aceita TrustedSqlString, não string crua
XSS                 → sink aceita SafeHtml; output é escaped por padrão
SSRF                → URL requer UrlTrusted / allowlist; UrlUntrusted não pode chegar ao sink
command injection   → shell exige ShellCommand seguro; nada de eval
path traversal      → caminhos são confinados e validados
deserialização      → tipo concreto; campos desconhecidos rejeitados; sem eval/universal decode
secret leakage      → IFC bloqueia secret → public
broken access       → TenantScoped / AuthorizationProof exigem prova
```

---

## 9. Segurança de memória e concorrência

Pia não tenta adicionar segurança só no nível web. A base da linguagem exige:

- no use-after-free;
- no buffer overflow;
- no null dereference; `option[T]` ou `result[T,E]` no lugar de `null`;
- no data races;
- no invalid aliasing inseguro em código seguro;
- no undefined behavior em código seguro;
- ownership/reference capabilities ou modelo linear;
- regiões/lifetimes ou gestão segura conforme backend;
- concorrência estruturada;
- canais tipados;
- transferência de ownership em mensagens;
- dados compartilhados só com sincronização ou capacidade adequada;
- ausência de mutação global ambiente por padrão.

### `unsafe`

Se existir `unsafe`, não pode ser ambiente comum:

- só dentro de módulos `unsafe`, funções `unsafe`, blocos `unsafe` ou capacidade `Unsafe`;
- `unsafe` exige justificativa;
- relatório do compilador lista tudo que depende de `unsafe`;
- base `unsafe` é pequena e auditável;
- `unsafe` não pode ser usado para contornar `#[expose]`, `#[cap]`, `#[trust]`, `#[effect]`, `secret`, `TenantScoped` ou `Untrusted`, salvo regra explícita e auditável;
- `unsafe` não pode ser injetado por dados não confiáveis.

---

## 10. Sintaxe proposta

A sintaxe inicial é inspirada em exemplos de Python com atributos `#[...]`, mas Pia não é Python e não herda seus defaults.

### Comentários

```python
# comentário até fim de linha
```

### Funções

```python
def name(arg: Type, optional: int = 1) -> Return:
    ...
```

### Imports

```python
from crypto  import encrypt, keygen, Key
from storage import public_read, save_config, Config
from net     import get as http_get
from plugin  import load as load_plugin, UntrustedPlugin
```

Import só funciona se o nome estiver em `#[expose]` do módulo de origem, salvo `unseal`, `dev_only`, `legacy`, migração ou policy explícita.

### F-strings e coleções

```python
print(f"porta custom: {cfg.port}")
hosts = [c.host for c in [cfg] if c.port == 443]
```

Regras de segurança ainda precisam decidir interpolação `secret`, escaping contextual, HTML, SQL e shell; `f-string` crua nunca deve produzir `SafeHtml`, `TrustedSqlString`, `ShellCommand` ou `UrlTrusted`.

### `with`

```python
with fs: Fs, net: Net, rng: Rng:
    ...
```

Capacidades são explicitamente fornecidas; nada é ambiente por padrão em perfil estrito.

### Pattern matching

```python
match value:
    case Constructor(x): ...
    case Constructor(x, y) if x > 0: ...
    case _: ...
```

---

## 11. Contrato público gerado

Para cada módulo, o compilador pode gerar um contrato público a partir de:

```text
#[expose]
#[cap]
#[effect]
#[trust]
#[data]
#[policy]
assinaturas de tipos expostos
procedência verificada
hash de pacote/módulo
versão de policy
```

### Na implementação em OCaml

Se Pia compila para OCaml, o contrato `.pia` pode gerar `.mli`. O OCaml só torna invisível o que não está no `.mli`; Pia gera esse `.mli` automaticamente a partir de `#[expose]`.

Exemplo gerado conceitual:

```ocaml
(* storage.mli — GERADO *)
val public_read : string -> bytes
val save_config : Config.t -> unit
(* _raw_read, _sanitize, _format: ausentes → invisíveis *)
```

### Tipos privados em assinaturas

Caso clássico OCaml: não se pode expor `f : T.t -> unit` escondendo `T`, se `T` não aparece no `.mli`. Pia deve verificar **tipos que aparecem apenas em assinaturas privadas**. Se uma função exposta precisa de `T`, `T` deve ser exposto, abstrato, encapsulado, ou a função não pode ser exposta com esse tipo. O contrato gerado precisa incluir dependências transitivas necessárias.

### Cache, dev e release

Builds `--unseal`, `--legacy-visibility`, `--release`, `dev_only`, trust roots, allowlists e policy `no_expose_all` não podem vazar autoridade ou contrato inseguro de um cache dev para um build release. Chave de cache precisa incluir:

```text
modo dev/release
flag --unseal
lista de módulos liberados
#[expose] original
#[confirm: dev_only]
#[policy: no_expose_all]
versão de trust roots
versão de allowlist
hash de dependências
hash de assinaturas
```

---

## 12. Políticas de projeto

```python
#[policy: no_expose_all]
#[policy: require_trusted_imports]
#[policy: no_ambient_capabilities]
#[policy: no_dynamic_eval]
#[policy: no_unchecked_deserialization]
#[policy: no_public_secret]
#[policy: no_tenant_leak]
#[policy: explicit_declassify]
#[policy: explicit_unsafe]
#[policy: explicit_migration]
#[policy: no_expose_all_in_release]
```

Policies são definidas no arquivo de projeto Pia **`project.pia`**. O `dune-project`, quando existir, pertence à implementação do compilador em OCaml, não ao projeto escrito em Pia.

---

## 13. Migração

Inverter o default quebra código que assume tudo público. Estratégias:

### Ferramenta automática

```bash
pia migrate --expose-from-imports src/
```

A ferramenta:

1. encontra `from X import Y`;
2. adiciona `Y` ao `#[expose]` de `X`;
3. roda o typechecker;
4. marca falhas não verificáveis (`getattr`, import dinâmico, reflexão, acesso interno);
5. usa `#[expose: *] #[confirm: migration]` só como etapa explícita;
6. rejeita `#[expose: *]` em `--release` se `no_expose_all`.

### Compatibilidade temporária

```bash
build --legacy-visibility
```

Warnings:

```text
warning: "Y" não exposto por "X"
  main.pia:3
  modo --legacy-visibility ativo; remova até v2.0
```

### Escape hatch explícito

```python
#[expose: *]
#[confirm: legacy]
module old_stuff:
    ...
```

Requer `#[confirm]`, não é produção, e pode ser rejeitado por policy.

---

## 14. Mensagens de erro

Pia trata diagnósticos como parte da linguagem. Erros precisam ter:

- código de erro estável;
- arquivo e linha/coluna;
- span do item relevante;
- causa raiz;
- nomes expostos vs internos;
- capacidades pedidas vs permitidas;
- efeitos pedidos vs permitidos;
- trust exigido vs trust real;
- classificação `secret/public`, `trusted/untrusted`, `tenant`, quando aplicável;
- dica acionável;
- sugestão de rename, wrapper, `with`, `#[expose]`, `#[cap]`, `#[trust]`, `#[confirm]`, `unseal`, allowlist, assinatura.

### `#[expose]` inválido

```text
Erro: exposição inválida
  crypto.pia:2
  #[expose: encrypt, decrypt, sign]
                     ^^^^^^ não existe "sign" neste módulo

  dica: funções internas são `def _sign`? renomeie ou remova da lista.
```

### Import não exposto

```text
Erro: import não exposto
  main.pia:9 — from storage import _raw_read

  "_raw_read" NÃO está em #[expose] de storage.pia
  storage.pia expõe: Config, public_read, save_config

  dica: use `public_read`, versão atenuada restrita a "public/".
```

### `secret` vazando

```text
Erro: dado secreto vazando em sumidouro
  main.pia:60 — print

    print(API_KEY)
          ^^^^^^^ tem classificação [data: secret]

  `print` é sumidouro público (aceita apenas [data: public])

  dica: use `secure_log(API_KEY)` se o sumidouro for autorizado,
        ou remova #[data: secret] (não recomendado).
```

---

## 15. Princípios de design

### Faça

- `#[expose: ...]` uma vez, no topo do módulo;
- lista de saída centralizada;
- verificar nomes expostos;
- verificar capacidades e efeitos;
- verificar trust e procedência;
- herdar `#[cap]` salvo restrição explícita;
- restringir função exposta ao envelope;
- usar wrapper exposto para atenuar autoridade;
- usar tipos opacos para domínio e sinks perigosos;
- separar `secret` / `public`, `trusted` / `untrusted`;
- usar `with` para capacidades;
- usar `#[expose: all]` só com `#[confirm: dev_only]` em dev;
- tratar `unsafe`, `unseal`, `legacy`, `migration`, `dev_only` como exceções auditáveis.

### Evite

- `def foo` esperando visibilidade global;
- `from X import Y` sem `Y ∈ X.#[expose]`;
- `_nome` como segurança por convenção;
- expor `_raw_read` só para testar;
- expor `_format` só para conveniência;
- `#[expose: all]` em produção;
- `#[expose: all]` sem `#[confirm: dev_only]`;
- capacidades soltas sem teto;
- autoridade ambiente;
- `print(secret)`;
- `eval`, `exec`, deserialização universal;
- validação apenas no frontend;
- confiança apenas por assinatura de uma função; o pacote inteiro precisa ser verificado.

---

## 16. O que Pia não resolve

Pia não substitui:

- correção da regra de negócio;
- autorização semanticamente correta;
- verificação de quem deve poder fazer o quê;
- políticas de tenant erradas;
- criptografia mal usada;
- segredos já expostos em logs, backups, imagens ou infraestrutura;
- configuração insegura de servidor, TLS, IAM, rede, container, CI/CD;
- dependências maliciosas não verificadas;
- validação de invariantes de domínio ausente;
- revisão humana de `unsafe`, `unseal`, `legacy`, `declassify` e exceções.

A linguagem reduz classes estruturais de vulnerabilidade; ela não prova que o programa correto foi escrito.
