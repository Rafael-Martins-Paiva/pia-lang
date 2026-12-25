# Pia — Projeto exemplo

> Exemplos propostos + exemplos executáveis em [`../examples/`](../examples/).  
> Programa/profile verificado implementado: [`PROFILE.md`](PROFILE.md); exemplos avançados podem exigir recursos reservados.

---

## Estrutura

```text
projeto/
├── project.pia          ← políticas do projeto
├── crypto.pia           ← cofre fechado + trust assinado
├── storage.pia          ← envelope fs + atenuação
├── net.pia              ← envelope net + hash
├── plugin.pia           ← rejeita plugin não assinado
├── main.pia             ← aplicação
├── storage_tests.pia    ← #[expose(all)] restrito a dev
└── errors.txt           ← saída hipotética do compilador
```

---

## `project.pia`

```python
# project.pia
#
# Configuração do projeto. Declarativa, sem código executável.

#[policy(no_expose_all)]
#[policy(require_trusted_imports)]
#[policy(no_ambient_capabilities)]
#[policy(no_dynamic_eval)]
#[policy(explicit_declassify)]
#[policy(explicit_unsafe)]

#[trust(root  "release-key.pub")]
#[trust(allow "github.com/acme/*")]
```

---

## `crypto.pia`

```python
# crypto.pia
#
# Criptografia. keygen:rng; encrypt/decrypt:pure; envelope #[cap(rng)].
# Só o que está em #[expose] atravessa a fronteira.

#[trust(signed "release-key.pub", hash "sha256:9f2a…")]
#[cap(rng)]
#[expose(Key, keygen, encrypt, decrypt)]

record Key:
    stream: bytes
    scheme: str = "aes256"

#[effect(rng)]
def keygen() -> Key:
    seed = Rng.bytes(32)
    return _derive_key(seed)

#[effect(pure)]
def encrypt(msg: bytes, key: Key) -> bytes:
    return _xor(_pad(msg), key.stream)

#[effect(pure)]
def decrypt(ct: bytes, key: Key) -> bytes:
    return _unpad(_xor(ct, key.stream))

# ─── interno: invisível fora de crypto.pia ───
#[effect(pure)]
def _derive_key(seed: bytes) -> Key:  ...

#[effect(pure)]
def _pad(msg: bytes)        -> bytes: ...

#[effect(pure)]
def _unpad(p: bytes)        -> bytes: ...

#[effect(pure)]
def _xor(a: bytes, b: bytes) -> bytes: ...
```

Contrato gerado conceitual:

```ocaml
(* crypto.mli — GERADO *)
val keygen  : unit -> Key
val encrypt : bytes -> Key -> bytes
val decrypt : bytes -> Key -> bytes
(* _derive_key, _pad, _unpad, _xor: ausentes → invisíveis *)
```

Contrato Pia:

```text
module crypto
  expose Key, keygen, encrypt, decrypt
  cap rng
  effect keygen:rng encrypt:pure decrypt:pure
  trust signed release-key.pub sha256:9f2a…
```

---

## `storage.pia`

```python
# storage.pia
#
# O envelope é #[cap(fs)], mas a única porta de leitura exposta
# (public_read) atenua a autoridade: só "public/".

#[cap(fs)]
#[effect(io)]
#[expose(Config, public_read, save_config)]

#[derive(eq, show)]
record Config:
    host: str
    port: int = 443

def public_read(path: str) -> bytes:
    if not path.startswith("public/"):
        raise PermissionError(f"acesso negado: {path}")
    return _raw_read(path)

def save_config(cfg: Config) -> unit:
    fs.write("cfg.toml", _format(cfg))

# ─── interno ───
def _raw_read(path: str) -> bytes:
    return fs.read(path)

def _format(c: Config) -> str:
    return f"host={c.host}\nport={c.port}\n"
```

---

## `net.pia`

```python
# net.pia

#[trust(signed "release-key.pub", hash "sha256:3b7c…")]
#[cap(net)]
#[effect(net)]
#[expose(get, post)]

def get(url: UrlTrusted, timeout: int = 30) -> bytes:
    return Net.request("GET", url, timeout=timeout)

def post(url: UrlTrusted, body: bytes) -> bytes:
    return Net.request("POST", url, body, timeout=30)
```

Se `get` e `post` recebem `UrlTrusted`, o caller precisa converter `UrlUntrusted` com `trust_url(url, allowlist)` antes. String crua não deve chegar ao sink.

---

## `plugin.pia`

```python
# plugin.pia
#
# Carrega plugins, mas só se a assinatura bater.

#[cap(fs)]
#[effect(io, unsafe)]
#[expose(load, UntrustedPlugin)]

#[derive(show)]
record UntrustedPlugin(message: str): ...

def load(path: FilePathSafe) -> Plugin:
    raw = fs.read(path)
    if not Trust.verify(raw, signed_by="release-key.pub"):
        raise UntrustedPlugin(f"assinatura inválida: {path}")
    return Plugin.decode(raw)   # decodificação concreta; nada de eval/universal decode
```

Regras conceituais:

- `fs.read` requer `Fs`;
- `FilePathSafe` evita path traversal;
- `Trust.verify` verifica assinatura;
- `Plugin.decode` aceita tipo concreto;
- plugin não recebe `Fs`, `Net`, `Db`, `Rng`, `Env`, `Unsafe`, salvo concessão;
- `#[trust(require signed)]` no caller pode exigir origem assinada;
- plugin não assinado é rejeitado em runtime e/ou compile-time, conforme distribuição.

---

## `main.pia`

```python
# main.pia

#[trust(require signed by "release-key.pub")]
#[cap(fs, net, rng, env, stdio)]
#[effect(io, fs, net, rng, env, stdio)]

from crypto  import encrypt, keygen, Key
from storage import public_read, save_config, Config
from net     import get as http_get
from plugin  import load as load_plugin, UntrustedPlugin

#[cap(net)]
#[effect(net)]
def fetch_config(url: UrlTrusted) -> Config:
    raw = http_get(url)
    return _parse(raw)

#[effect(pure)]
def _parse(raw: bytes) -> Config:
    return Config(host="api.example.com", port=443)

#[cap(stdio)]
#[effect(stdio)]
def secure_log(msg: str) -> unit:
    Stdio.write(Stdio.stderr, f"[seguro] {msg}\n")

def main(argv: list[str]) -> unit:
    with fs: Fs, net: Net, rng: Rng, env: Env, stdio: Stdio:

        api_key = Env.get("API_KEY")   # classificação inferida/declarada: secret

        cfg = fetch_config(trust_url(
            "https://cfg.example.com/app",
            allowlist=["cfg.example.com"],
        ))
        save_config(cfg)

        key = keygen()
        cipher = encrypt(api_key.encode(), key)

        plugin_path = FilePathSafe.under_root("plugins", "analytics.plg")

        match load_plugin(plugin_path):
            case Plugin() as p:
                secure_log(f"plugin ok: {p.name}")
            case UntrustedPlugin(m):
                secure_log(f"plugin rejeitado: {m}")

        hosts = [c.host for c in [cfg] if c.port == 443]

        match cfg.port:
            case 443:
                print("modo seguro")
            case 80:
                print("tráfego em claro")
            case _:
                print(f"porta custom: {cfg.port}")

        # print(api_key)   # erro: secret → sink público
        # print(cipher)    # erro se classificação proibir

        print(f"ok, cipher_len={len(cipher)}, hosts={hosts}")

# runtime chama `main`, passando argv; nenhuma capacidade é ambiente.
```

Anotação no exemplo `print(f"ok, cipher_len={len(cipher)}, hosts={hosts}")`: `len(cipher)` só deve ser público se a política provar que revelar tamanho não vaza informação. O exemplo da linguagem permite imprimir; um perfil `secret` mais conservador rejeitaria `cipher_len`.

---

## `storage_tests.pia`

```python
# storage_tests.pia
#
# Testes que precisam de função interna. Só compila em dev.

#[expose(all)]
#[confirm(dev_only)]
#[cap(fs)]
#[effect(io)]

from storage import _raw_read

def test_raw_read_any_path() -> unit:
    assert _raw_read("tmp/x.bin") == b""
```

Tentar compilar com release:

```text
$ pia build --release
Erro: #[confirm(dev_only)] rejeitado em build --release
  storage_tests.pia:4
  dica: remova storage_tests.pia do build de produção.
```

Projeto com `#[policy(no_expose_all)]` rejeita `#[expose(all)]` mesmo em dev; alternativa é expor só `_raw_read` num módulo de testes com `#[expose(_raw_read)]`, sem `all`, ainda com `#[confirm(dev_only)]`, ou testar através de API pública.

---

## `errors.txt`

```text
═══ Erro 1: capacidade faltando ═══

main.pia:22 — chamada a net.get em fetch_config

    raw = http_get(url)
          ^^^^^^^^ requer "net"

  chamado de main.pia:33 (dentro de `with fs: Fs`)

  dica: `with fs: Fs, net: Net:` resolve.

═══ Erro 2: dado secreto vazando em sumidouro ═══

main.pia:60 — print

    print(API_KEY)
          ^^^^^^^ tem classificação [data(secret)]

  `print` é sumidouro público (aceita apenas [data(public)])

  dica: use `secure_log(API_KEY)` se o sumidouro for autorizado,
        ou remova #[data(secret)] (não recomendado).

═══ Erro 3: import não exposto ═══

main.pia:9 — from storage import _raw_read

  "_raw_read" NÃO está em #[expose] de storage.pia
  storage.pia expõe: Config, public_read, save_config

  dica: use `public_read`, versão atenuada restrita a "public/".

═══ Erro 4: trust exigido não satisfeito ═══

plugin.pia:12 — fs.read

  origem: "untrusted-mirror.com" (não assinado)
  política: #[trust(require signed by "release-key.pub")]

  dica: assine o pacote, ou adicione à allowlist em project.pia.

═══ Erro 5: capacidade fora do envelope ═══

storage.pia:8 — função "sync"

  envelope do módulo: #[cap(fs)]
  função pede:        #[cap(net)]   ← excede o teto

  dica: mova "sync" para um módulo com #[cap(fs, net)],
        ou remova "net" desta função.

═══ Aviso: #[expose(all)] em modo dev ═══

storage_tests.pia:2

  #[expose(all)]
  ^^^^^^^^^^^^^^ expõe _raw_read, _format

  permitido porque #[confirm(dev_only)] está presente e o build é dev.
  rejeitado por #[policy(no_expose_all)], se o projeto ativar policy.
  SERÁ REJEITADO em --release.
```

---

## O que este projeto demonstra

1. **Cofre fechado por padrão:** `_raw_read`, `_pad`, `_format`, `_sanitize` não aparecem fora; o contrato público só contém `#[expose]`.
2. **Envelope ≠ autoridade da função:** `storage.pia` tem `#[cap(fs)]`, mas `public_read` atenua para `public/`; a capacidade ampla fica interna.
3. **Capacidade viaja pelo `with`:** `main` só compila com `fs`, `net`, `rng`; se faltar `rng`, `keygen()` falha em compile-time.
4. **Efeitos verificados:** função `pure` não pode fazer I/O; `save_config`, `http_get`, `load_plugin` marcam efeitos.
5. **Data-flow estático:** `print(API_KEY)` falha; `secure_log` só passa se for sumidouro autorizado; `declassify` seria explícito.
6. **Supply chain rastreável:** `crypto` e `net` carregam trust + hash; `main` exige signed; `plugin` verifica assinatura; lista `#[expose]` limita ataque.
7. **Tipos opacos:** `UrlTrusted`, `TrustedSqlString`, `SafeHtml`, `ShellCommand`, `FilePathSafe`, `TenantScoped`, `Secret`, `Untrusted` são usados onde a segurança exige construção controlada.
8. **Modo dev controlado:** `#[expose(all)]` só com `#[confirm(dev_only)]`, não com `#[policy(no_expose_all)]`, e rejeitado em release.

---

## O que acontece se tentar burlar

```python
from storage import _raw_read              # erro 3
print(API_KEY)                             # erro 2
http_get("https://x")  # sem `with net`   # erro 1 + URL não confiável
load_plugin("x.plg")   # não assinado      # erro 4
eval(user_input)                           # erro: eval proibido
UNSAFE.get("https://x")                    # erro: unsafe sem capacidade/audit
```

Nenhuma dessas linhas chega a rodar. Elas são barradas antes do binário existir, quando o verificador estiver implementado.


## Perfil verificado — exemplos executáveis

- `examples/hello.pia`: mínimo.
- `examples/records.pia`: records + defaults + mutable fields + `#[derive(show, eq)]` + enum named payload.
- `examples/matching.pia`: named payload matching + shared or-patterns + guards + exhaustiveness + list rest patterns (`[first, second, ...rest]`).
- `examples/exceptions.pia`: `raise` + `try/case`/`finally` + `errdefer` + payloads + guards + shared or-patterns.
- `examples/functions.pia`: first-class functions + indirect calls + reassignment + partial application + named arguments.
- `examples/mutation.pia`: list element + field + nested field assignment.
- `examples/stdlib.pia`: libraries `std_list` (incl. `sort`/`sort_descending`/`is_sorted`), `std_math`, `std_option`, `std_result`, `std_string`, `std_set`, `std_map`.
- `examples/net_json.pia`: round-trip HTTP autossuficiente com `std_net` (servidor local em porta efêmera servindo JSON) + parse/reshape com `std_json`.
- `examples/crypto.pia`: `std_crypto` — SHA-256 hex, hash/verificação de senha PBKDF2 e encrypt/decrypt ChaCha20-Poly1305 com chave aleatória.
- `examples/security.pia`: IFC tipado (`Secret[T]` → `secure_log`, `declassify` explícito), `SafeHtml` + `print_html`, `TrustedSqlString` parametrizado, `UrlTrusted` com allowlist e `FilePathSafe` confinado.
- `examples/path.pia`: library `std_path` (lexical paths, pure Pia source).
- `examples/aliases.pia`, `examples/token.pia`: `type` aliases + `opaque` + exposure.
- `examples/collections.pia`: coleções nativas `map`/`set`/`array` (literais, `len`, indexação, `in`, `for`, `+`, `==`) + list comprehensions com filtro opcional.
- `examples/traits.pia`: `trait`/`impl` de usuário, constraints `where T: Render`, kinds checados `Show`/`Eq` e `#[derive(show, eq)]`.
- `examples/concurrency.pia`: `async def`, `spawn_value`/`await` (idempotente), `spawn_scope`, canais (`send`/`recv`/`close`/`recv_blocking`) e `select` com `default:`.
- `examples/serialization.pia`: round-trips `serialize`/`deserialize` de records, enums e `map`; entrada malformada ou incompatível vira `None`.
- `examples/ownership.pia`: `#[linear]` (move exatamente uma vez), regiões `borrow`/`borrow mut`, referências `&'a T`/`&'a mut T` e borrows tipados por lifetime (`borrow t as 'a:`).
- `examples/basics.pia`: `while`, `elif`/`else`, `not`, `!=`/`>=`, literais `1_000`, `float`/`to_float`, `bytes` (`b"..."`, `len`, índice, `==`, `+`), expressão condicional `a if c else b`, tuplas + tuple patterns.
- `examples/refs.pia`: refs como parâmetros/retorno, lifetimes elididos (`&T`, `&mut t`), bounds `'long: 'short`, lifetime fantasma em `Box['a, T]`, leitura `*r`/`**rr`, e a visibilidade real das refs (`*r = v` e escrita de campo/índice via `&mut` mudam a variável original, cuja célula a ref aliasa). Não há tipo ponteiro cru nem ref-para-campo/índice (`&'a t.field`/`&'a xs[i]` → `E_BORROW`).
- `examples/control_flow.pia`: `break`/`continue` em `while`/`for` + tail recursion constante em stack.
- `examples/bounded_channel.pia`: canal limitado (`channel_with_capacity`) com backpressure e fechamento.
- `examples/task_errors.pia`: `raise` não capturado em task falha a task, não o processo (`spawn_scope` sobrevive).
- `examples/streaming_crypto.pia`: SHA-256 e ChaCha20-Poly1305 em streaming (iguais ao one-shot) + HKDF.
- `examples/curves.pia`: Ed25519 (RFC 8032) e X25519 via `std_crypto`.
- `examples/fs_tour.pia`: `std_fs` completo (mkdir/write/append/read/read_bytes/read_chunks/stat/list_dir/rename/remove).
- `examples/unicode_text.pia`: codepoints, validação UTF-8, encode e case mapping Unicode.
- `examples/sqlite_tour.pia`: executor SQLite (`execute`/`query`) sobre SQL preparado com parâmetros.
- `examples/http_servers.pia`: servidor HTTP reutilizável (`http_serve`) exercitado pelo cliente `std_net` na mesma execução.
- `examples/cli_parse.pia`: `std_cli` + `try_parse_int` sobre `argv` (defaults quando sem argumentos).
- `examples/char_tour.pia`: tipo `char` (literais, padrões, `to_char`/`char_code`/`char_at`/`chars` e case mapping por caractere).
- `examples/cancel_finally.pia`: cancelamento estruturado passando por blocos `finally` e garantindo que catch-alls (`case _:`) não engolem cancelamentos.
- `examples/tenant_ifc.pia`: `TenantId` opaco cunhado só por `std_security` (`tenant_id`/`tenant_same`/`tenant_scoped_for`) com pareamento explícito tenant↔valor rotulado.
- `examples/thread_pool.pia`: `thread_pool(n)` + `pool_submit`/`pool_shutdown` (o `spawn` comum roda sobre o pool default).
- `examples/operators.pia`: tour de operadores — literais hex/binário/expoente, aritmética e promoção int→float, bitwise/shift/`~`, atribuição composta (variável/campo/índice/ref), `in`, condicional e propagação `?` para `option`/`result`.
- `examples/declared.pia`: envelopes declarados `#[cap]`/`#[effect]` (incl. `pure`)/`#[data]`/`#[policy]`, bloco `with fs: Fs:`, FFI isolado: `extern def` + `#[extern(...)]` só dentro do módulo `UnsafeFFI` com `#[privileges(ffi.native)]`, chamadas diretas dentro de `with unsafe: Unsafe:` na camada, wrapper seguro exposto.
- `examples/traits_advanced.pia`: tipos associados (`trait Container[T]`, `Self::Item`, `X::Item`, `type Item = int` no impl), supertraits `extends` com propagação, método de trait com corpo default, constraints `Num`/`Clone`.
- `examples/io.pia`: `std_fs` (`read_file` → `Err` determinístico), `std_env`, `std_time`, `std_rng`, `std_process` (`command`/`run`).
- `examples/args.pia`: `main(argv: list[str])`, declaração de valor top-level, pattern `[...rest]` sobre `argv`.
- `examples/privileges_tour.pia`: catálogo completo de privilégios com parâmetros (`paths=`/`names=`/`hosts=`/`max_bytes=`/`max_iterations=`/`rng.int(min,max)`/`process.exec(commands=)`), wildcard de domínio `net.*`, `#[privileges()]` vazio em helper puro, narrowing por função e verbos `stdio.read`/`net.udp`/`net.timeout`.
- `examples/data_tour.pia`: `#[data(secret|public|tenant)]` em valores e funções sob `no_public_secret`/`no_tenant_leak`/`explicit_declassify` — `secure_log` como sink autorizado, `declassify` com `reason=`/`authority=` literais, resultado tenant declarado e nunca impresso.
- `examples/policies_tour.pia`: `#[policy(...)]` verificadas num só módulo — `no_expose_all`(+`_in_release`), `no_ambient_capabilities`, `no_dynamic_eval`, `no_unchecked_deserialization` (deserialize tipado), `explicit_unsafe` com a camada FFI declarada.
- `examples/envelopes_tour.pia`: cantos de `#[cap]`/`#[effect]` — caps `plugin`/`root_capability`, efeito `io` genérico, `async`+`spawn` no envelope de `async def`, `pure`, `fail` via `panic`.
- `examples/gat_tour.pia`: tipos associados genéricos (`type Item[U]` no trait, `type Item[U] = list[U]` no impl, default `type Boxed[U] = list[U]`, projeções `Self::Item[U]`/`X::Item[str]`, métodos de trait genéricos).
- `examples/stdlib_direct.pia`: imports diretos de submódulos (`std_string_builder`, `std_json_parse`/`std_json_encode`, `std_net_url`, `std_crypto_hash`) em vez das fachadas.
- `examples/expose_all_tour.pia`: `#[expose(all)]` + `#[confirm(dev_only)]` sob `#[policy(no_expose_all_in_release)]` (dev-only; release e `no_expose_all` banem).
- `examples/trust_hash.pia`: módulo pinado por `#[trust(hash "sha256:...")]` sobre a fonte normalizada (qualquer edição invalida o pin com `E_TRUST_HASH_MISMATCH`).
- `examples/trust_tour/` (subdiretório): cadeia assinada pura — `dep.pia` com `#[trust(signed ...)]`, `main.pia` com `#[trust(require signed by ...)]` + `#[policy(require_trusted_imports, explicit_migration)]`; README com o fluxo de assinatura de contratos (`pia keygen`, `pia contract --sign-key`, `--trust-root`/revogação) e as cláusulas `root`/`allow`/`reject if unsigned`.
- `examples/separate_tour/` (subdiretório): compilação separada contra `.piai` — `pia build dep.pia --object` + contrato assinado, fonte escondida, `pia run main.pia --trust-root ...` (contrato sem assinatura é `E_TRUST_UNSIGNED_CONTRACT`); comandos no README.
- `examples/project_tour/` (subdiretório): projeto multi-arquivo via `pia new` — `pia.toml` com dependência `path` e grant `[permissions.greeter]`, `pia.lock` com checksums de árvore/contrato, namespace por pasta (`auth/users.pia`) + fachada `auth.pia`; README com o mapa.
- `examples/workspace_tour/` (subdiretório): `[workspace] members` com lock agregado na raiz e lock próprio do membro, dependência `path` entre pacotes do workspace.
- `examples/rejected/` (subdiretório): exemplos **negativos** executáveis só como diagnósticos — cada arquivo documenta o código esperado (`E_LINEAR` uso duplo/não usado/em loop, `E_SERIALIZE` em linear, `E_SECRET_PUBLIC`, `E_CAP_OUTSIDE_MODULE`, `E_PRIVILEGE_OUTSIDE_MODULE`, `E_PRIVILEGE_LIMIT`, `E_BORROW` escape por closure, `E_IMPORT_UNEXPOSED`); `pia check <arquivo>` reproduz o erro.

Run every example except library-only `token.pia`, which needs no `main`, with `pia run <file>`. `pia check examples/token.pia` verifies the opaque type + exposed wrappers. `stdlib/` contains implementações Pia independentes do compiler core; ver `stdlib/README.md`.


### `examples/generic.pia`

```pia
def id[T](value: T) -> T:
    return value

def choose[T](condition: bool, left: T, right: T) -> T:
    if condition:
        return left
    return right

def wrap[T](value: T) -> option[T]:
    return Some(value)
```

Per-call type variables são independentes; generated C usa `PValue`; contract exposed type params. O exemplo também exercita records/enums genéricos (`Box[T]`, `Choice[T]`), constraints (`[T: Ordered + Eq]`, `where T: Show`) e closures genéricas `fn[T]`.


### `examples/closures.pia`

`fn(param: T) -> Ret:` + expression `fn(param:T): expr`; shared captured cells; `let mut`; nested + returned `fn`; higher-order calls; environment equality; `let rec` para closures recursivas; parâmetros mutáveis `fn(mut n: T)` (atribuíveis, inclusive quando capturados por closures internas).


### `examples/nested_modules.pia`

Recursive `module`, namespaced types/functions/constructors + `Inner.Deep`, per-module `#[expose]`, local shadowing. `from Outer.Inner` + `from Outer.Inner.Deep`, aliases, root + nested `.piai`, existing file modules precedence documented in `PROFILE.md`.
