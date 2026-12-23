# Pia

**Pia** é uma linguagem estaticamente tipada com módulos fechados por padrão, capacidades e efeitos verificáveis quando declarados, contratos públicos `.piai`, pattern matching, registros, enums e backend C99. O compilador é implementado em **OCaml 4.14+** com **Dune 3+**; não requer dependências externas. Gerar um executável nativo requer um compilador C disponível como `cc`.

## Regra central de módulos

```text
Nada atravessa a fronteira do módulo sem um #[expose(...)] explícito.
```

Dentro de um módulo, tudo o que ele define pode ser usado. Fora, somente nomes listados em `#[expose]`. Nomes iniciados por `_` não mudam exposição. Módulos são arquivos `.pia`; imports usam `from storage import public_read`, `from storage import Config as C` e são verificados contra `#[expose]`. `#[expose(all)]` exige `#[confirm(dev_only)]`, `legacy`, ou `migration`, é rejeitado em `--release`, e pode ser bloqueado por `#[policy(no_expose_all)]`. `--unseal=module|*`, somente para builds dev, abre a fronteira para aquele build sem editar o fonte; `--release` rejeita `unseal`, `legacy`, `dev_only` quando aplicável.

Imports são resolvidos primeiro pela raiz do pacote — o diretório do `pia.toml` por convenção, ou `[package] src` como override: `from auth.users import make` procura `auth/users.pia` sob a raiz, de qualquer arquivo do projeto (pasta = namespace, sem `__init__`). Um `auth.pia` irmão de `auth/` é a fachada do pacote e re-exporta os nomes que lista em `#[expose]`. Resolver só pelo diretório do arquivo importador é legado depreciado e emite `W_IMPORT_FILE_RELATIVE` dentro do próprio pacote.

## Núcleo implementado

```text
Lexer             comentários `--` e `*- ... *-`, atributos `#[...]`, indentação, strings, bytes,
                  f-strings, escapes, inteiros, floats, keywords, spans
Parser            módulos, attrs, funções, defaults, named args, records + defaults,
                  enums + named payloads, value decls, exceptions, imports + aliases,
                  let / let mut / shadowing, assignment + field + index assignment,
                  if / elif / else,
                  while, for, with, match/case + guards + nested patterns + named payloads,
                  recursive or-patterns + shared bindings, lists, tuples,
                  option, result, raise, try/case, returns, unit,
                  arithmetic, comparison, boolean short-circuit, conditional,
                  field access, indexing, method-call sugar, f-strings
Typechecker       unit bool int float str bytes list[T] tuple option[T] result[T,E],
                  named records/enums, type aliases + opaque, constructors, field checks, return checks,
                  recursion, arity, type inference for locals/constructors,
                  pattern exhaustiveness, pattern types, pattern guards,
                  mutability, field assignment, name resolution, cross-module types + exposure,
                  match constructor exposure, diagnostic codes + item spans
Capabilities      #[cap], per-function overrides, transitive inference,
                  module envelope, caller checks, `with`, explicit subset checks;
                  verification applies when module/function/policy requires it
Effects           #[effect(pure|io|fs|net|crypto|rng|env|stdio|time|fail|async|spawn|unsafe)],
                  transitive inference, caller checks, module envelope,
                  pure verification; verification applies when declared
Privileges        #[privileges(domain.operation(param=bound), ...)] at
                  library/file, (nested) module and function levels:
                  bounded parameters (max_bytes, hosts,
                  names, commands, ranges), narrowing-only declarations,
                  transitive inference, caller + literal checks, `with`
                  domain grants, `.piai` schema 0.1, pia.toml grants;
                  verification applies when declared — always in strict mode
Trust             signed, hash, require signed [by key], reject if unsigned,
                  root, allow, require_trusted_imports; checks *declared* clauses,
                  module→exposed propagation, caller checks; `.piai` Ed25519
                  provenance signatures verified against trust roots with
                  key/hash revocation when roots are configured
                  (`pia contract --sign-key`, `pia keygen`)
Information flow  #[data(secret|public|trusted|untrusted|tenant)] attributes plus
                  typed labels Secret[T]/Untrusted[T]/TenantScoped[T]/Trusted[T]
                  (std_security) propagated through operators/containers/calls;
                  secret→public sink checking for `print`, explicit `declassify`;
                  secure sink `secure_log`; sink types SafeHtml/TrustedSqlString/
                  ShellCommand/UrlTrusted/FilePathSafe with gated builders
Contract `.piai`  deterministic JSON schema 0.1, exposed items only, type/field/
                  constructor rendering, inferred caps/effects, trust, data, policy,
                  origin, sha256 source hash, stable ordering; generated types are
                  checked against exposure rules
C backend         C99 emission + runtime, checked allocation, checked bounds, checked integer arithmetic,
                  length-preserved strings/bytes, safe constructors, records,
                  enums, recursion, match, exceptions-as-raise, control flow,
                  module initializers, native `cc` compilation, `main` / `main(argv)`
CLI               check / contract / build / run / test / fmt / doc / new / clean
                  explain / repl / watch / lsp / version / help
```

Built-in functions in this profile are core primitives only: `len`, `clone`, `to_str`, `to_int`, `to_float`, `panic`, `assert`, `declassify`. `print` and `secure_log` are **library** functions in `std_io` — import them explicitly (`from std_io import print`), as with C's `stdio.h`; underneath, `std_io` wraps the internal `__print`/`__secure_log` primitives, which only that module may call. The checker still knows `std_io.print` as the public sink for `secret` data (see [`docs/CORE.md`](docs/CORE.md)). String algorithms (`trim`, `lower`, `upper`, `starts_with`, `ends_with`, `replace`, `split`, `join`) are library functions in `std_string` — see [`docs/CORE.md`](docs/CORE.md) for the minimal-core boundary and [`docs/PACKAGES.md`](docs/PACKAGES.md) for the future `pion` package manager specification. First-class checked top-level functions + `fn` closures, shared lexical cells, nested/returned closures + indirect calls are supported. Option constructors `Some`, `None`; result constructors `Ok`, `Err`. Memory is reclaimed during execution by a conservative mark-sweep GC over all runtime allocations (module-global roots registered by generated `main`, exception-frame chain, conservative C-stack scan; an `atexit` handler frees the rest so leak checkers pass); checked code has no exposed raw pointers, unchecked indexing, or null dereference.

## Shipped Pia libraries

Features can be added without expanding compiler core. `stdlib/` contains checked **Pia source** modules:

```pia
from std_io import print
from std_list import map, range, sum
from std_math import clamp
from std_string import pad_left

def inc(value: int) -> int:
    return value + 1

def main() -> unit:
    print(sum(map(inc, range(0, 4))))
    print(clamp(99, 0, 10))
    print(pad_left("7", 3, "0"))
```

Modules include `std_io`, `std_list`, `std_string`, `std_path`, `std_math`, `std_option`, `std_result`, `std_set`, `std_map`, `std_fs`, `std_env`, `std_time`, `std_rng`, `std_json`, `std_net`, `std_crypto`, `std_security`, `std_html`, `std_sql`, `std_process`. Gated runtime primitives behind the `std_*` wrappers give checked programs file read/write (`result[str,str]`), environment lookup, wall-clock seconds, bounded random ints, TCP client/server sockets with an HTTP/1.1 client (`std_net`), JSON parse/encode (`std_json`, pure Pia), SHA-256/HMAC/PBKDF2, password hashing, ChaCha20-Poly1305 AEAD, and OS random bytes (`std_crypto`), IFC labeled types (`Secret[T]`/`Untrusted[T]`/`TenantScoped[T]` via `std_security`) and sink types (`SafeHtml`, `TrustedSqlString`, `ShellCommand`, `UrlTrusted`, `FilePathSafe` via `std_html`/`std_sql`/`std_process`/`std_net`/`std_path`), Ed25519-signed `.piai` contracts with trust roots and revocation, and stdin lines — each carrying inferred caps/effects (`fs`/`env`/`time`/`rng`/`net`/`crypto`/`process`/`stdio`) that module/function declarations can restrict. See `stdlib/README.md` and `docs/CORE.md`. Local modules shadow shipped ones; `PIA_STDLIB` overrides/adds search roots. `dune install` installs libraries under `share/pia`. **User-defined generic functions + records + enums** are implemented. `std_option`, `std_result`, most `std_list` APIs are checked generic Pia source; integer-only APIs such as `sum`, `product`, `max_value`, `min_value`, `range` remain type-specific; see `stdlib/README`.

**Checked typeclasses + traits:** `Ordered`, `Eq`, `Num`, `Show`, `Clone`; checked `where`; checked-kind runtime dictionary dispatch `Ordered`, `Eq`, `Num`, `Show`, `Clone`; checked user-defined `trait`, `trait Container[T]`, `impl`, `impl Container[int] for list[int]`, `Self`, methods + `where X: Container[int]`; partial checked associated types `type Item`, `Self::Item`, `X::Item`, `type Item = ...` in impls; generated-C + contract; runtime dictionary dispatch + inference for `X: Container[T]` type-param type args; first-class aliases + alias chains + shadowing + per-call dictionary inference. Full typeclass + `where` features remain reserved.

## Explicitly outside this profile

The long documents in [`docs/`](docs/) also describe a broader target. The following are **not implemented**, not silently approximated:

```text
full ownership/borrow proving   async effect handlers
  (minimal #[linear] move-once tracking + lexical borrow regions + typed
   lifetimes &'a/&'a mut are implemented — see examples/ownership.pia and
   examples/refs.pia — but there is no ref-to-field/index, no scope-tied
   liveness proof, no exclusivity between live references, and no raw
   pointer type; `*r = v` changes only the reference's snapshot view)
  (async/spawn runs on real threads with cancel + channels + select —
   see examples/concurrency.pia; there is no effect-handler runtime)
runtime capability grants       no-ambient-capabilities hard enforcement unless checked profile requires it
compile-time per-tenant isolation (TenantId is an opaque std_security-minted type with explicit tenant_same pairing; TenantScoped[T] remains a single label — full isolation needs TenantId-indexed labels), implicit-flow IFC beyond labeled conditions, a DB executor for TrustedSqlString (parameterized builder only), TLS in std_net, key rotation beyond revocation lists
advanced `unsafe`, `migration`, `legacy` proof obligations beyond parsing/checks listed above
contract rendering beyond the generated `.piai` JSON shown above
```

`#[cap]`, `#[effect]`, `#[trust]`, `#[data]`, `#[derive]`, `#[policy]`, and `#[confirm]` attributes are checked where supported; none is inert decoration. Unknown attributes, unknown caps/effects/policies, malformed trust clauses, and contradictory `pure` combinations are rejected.

## Build

```bash
dune build
dune test

dune exec bin/main.exe -- check example.pia
dune exec bin/main.exe -- contract example.pia
dune exec bin/main.exe -- build example.pia
dune exec bin/main.exe -- run example.pia
dune exec bin/main.exe -- version
```

`build` writes `<name>.exe`, `<name>.exe.c`, and temporary `<name>.exe.build.log` only on failure; generated C remains available for inspection. The output executable receives ordinary process arguments when `main(argv: list[str])` is used. Builds are cached by a per-module source-hash fingerprint (see `docs/PROFILE.md`): an unchanged module graph restores the artifact without re-running `cc` — use `--no-cache` or `PIA_NO_CACHE=1` to bypass, `--cache-dir`/`PIA_CACHE_DIR` to relocate, and `pia cache info|clear` to inspect or empty the cache. The REPL supports multiline entries (unbalanced brackets, open strings, trailing operators and indented blocks), and `pia lsp` provides incremental sync with cross-module completion, hover, definition and signature help.

Baseline gate for any change (build + full tests + contract reproducibility + strict C99):

```bash
./scripts/verify.sh
```

Generated C and `runtime/pia_runtime.c` must compile warning-free with `cc -std=c99 -Wall -Wextra -Werror -pedantic`. See [`CONTRIBUTING.md`](CONTRIBUTING.md) for the full checklist.

### Expor o comando `pia`

```bash
mkdir -p ~/.local/bin
ln -sf "$PWD/_build/default/bin/main.exe" ~/.local/bin/pia
# garanta que ~/.local/bin está no PATH
pia run examples/hello.pia
```

## CLI

```text
pia check [--release] [--strict] [--unseal=module|*] [--no-expose-all] [--json] <file.pia>
pia contract [--release] [--strict] [--unseal=module|*] <file.pia>
pia build [--release] [--strict] [--unseal=module|*] [--no-cache] [--cache-dir <dir>] <file.pia>
pia run [--release] [--strict] [--unseal=module|*] [--no-cache] [--cache-dir <dir>] <file.pia> [-- <program-args>...]
pia cache info|clear [--cache-dir <dir>]
pia test [file-or-directory] [--snapshot|--update-snapshots]
pia fmt [--check|--write] <file.pia>
pia doc <file.pia>
pia new <directory>
pia clean [directory]
pia explain <diagnostic-code>
pia repl
pia watch [file.pia] [check|build|run|test] [--once]
pia lsp
pia keygen <keyfile>
pia version
pia help
```

## Examples

```bash
dune exec bin/main.exe -- run examples/hello.pia
dune exec bin/main.exe -- run examples/records.pia
dune exec bin/main.exe -- run examples/matching.pia
dune exec bin/main.exe -- run examples/generic.pia
dune exec bin/main.exe -- run examples/exceptions.pia
dune exec bin/main.exe -- run examples/functions.pia
dune exec bin/main.exe -- run examples/closures.pia
dune exec bin/main.exe -- run examples/nested_modules.pia
dune exec bin/main.exe -- run examples/mutation.pia
dune exec bin/main.exe -- run examples/stdlib.pia
dune exec bin/main.exe -- run examples/net_json.pia
dune exec bin/main.exe -- run examples/crypto.pia
dune exec bin/main.exe -- run examples/security.pia
dune exec bin/main.exe -- run examples/aliases.pia
dune exec bin/main.exe -- run examples/collections.pia
dune exec bin/main.exe -- run examples/traits.pia
dune exec bin/main.exe -- run examples/concurrency.pia
dune exec bin/main.exe -- run examples/serialization.pia
dune exec bin/main.exe -- run examples/ownership.pia
dune exec bin/main.exe -- run examples/basics.pia
dune exec bin/main.exe -- run examples/refs.pia
dune exec bin/main.exe -- run examples/declared.pia
dune exec bin/main.exe -- run examples/privileges.pia
dune exec bin/main.exe -- run examples/traits_advanced.pia
dune exec bin/main.exe -- run examples/io.pia
dune exec bin/main.exe -- run examples/args.pia
```

| Example | Features |
| --- | --- |
| `hello.pia` | minimal `main` + `print` |
| `records.pia` | records, defaults, mutable fields, `#[derive(show, eq)]`, enums, named payload matching |
| `matching.pia` | recursive patterns, named payloads, shared or-patterns, guards, exhaustiveness, list rest patterns |
| `generic.pia` | generic functions/records/enums, constraints (`Ordered + Eq`, `where …: Show`), generic closures `fn[T]`, `option[T]` |
| `exceptions.pia` | `raise`, `try`/`case`/`finally`, `errdefer`, payloads, guards, nested patterns, or-patterns, rethrow paths |
| `functions.pia` | first-class checked functions, indirect calls, reassignment, shadowing, partial application, named arguments |
| `closures.pia` | `fn` closures, shared mutation, nested + returned closures, `let rec`, mutable `fn(mut n)` params, higher-order calls |
| `nested_modules.pia` | recursive `module`, `Inner.X`, `Inner.Deep`, type + constructor namespaces, per-module exposure |
| `mutation.pia` | mutable list elements, field assignment, nested record fields |
| `stdlib.pia` | shipped `std_list` (incl. `sort`), `std_math`, `std_option`, `std_result`, `std_string`, `std_set`, `std_map` |
| `net_json.pia` | self-contained `std_net` HTTP round-trip (local server on an ephemeral port) + `std_json` parse/reshape |
| `crypto.pia` | `std_crypto` SHA-256, PBKDF2 password hashing, ChaCha20-Poly1305 encrypt/decrypt |
| `security.pia` | IFC `Secret[T]`/`secure_log`, `SafeHtml` escaping + `print_html`, parameterized `TrustedSqlString`, `UrlTrusted` allowlist, confined `FilePathSafe` |
| `path.pia` | shipped `std_path` lexical path library |
| `aliases.pia` + `token.pia` | transparent type aliases, opaque nominal types, exposed abstract APIs, local-to-stdlib modules |
| `collections.pia` | native `map`/`set`/`array` literals and operations, list comprehensions |
| `traits.pia` | user-defined `trait`/`impl`, `where T: Render`, checked kinds `Show`/`Eq`, `#[derive(show, eq)]` |
| `concurrency.pia` | `async def`, `spawn_value`/`await`, `spawn_scope`, channels, `select`, `close`/`recv_blocking` |
| `serialization.pia` | `serialize`/`deserialize` round-trips (records, enums, maps), malformed input → `None` |
| `ownership.pia` | `#[linear]` values, `borrow`/`borrow mut` regions, `&'a`/`&'a mut` references, lifetime-typed borrows (`'a`) |
| `basics.pia` | `while`, `elif`/`else`, `not`, `!=`/`>=`, `float`/`to_float`, `bytes` literals, conditional expressions, tuples + tuple patterns |
| `refs.pia` | references passed/returned (`&'a T`, `&'a mut T`), elided lifetimes (`&T`, `&mut t`), lifetime bounds (`'long: 'short`), phantom lifetimes (`Box['a, T]`), deref reads (`*r`), snapshot-visibility limits of `*r = v` |
| `declared.pia` | declared `#[cap]`/`#[effect]`/`#[data]`/`#[policy]` envelopes, `with fs: Fs:` capability blocks, `extern def` FFI inside `with unsafe: Unsafe:` |
| `privileges.pia` | granular `#[privileges(...)]`: `FileSystem` library module ceiling (`filesystem.write(max_bytes=1048576)`) narrowed per-function (`max_bytes=4096`) over `std_fs` |
| `traits_advanced.pia` | associated types (`Self::Item`/`X::Item`, `trait Container[T]`), supertraits (`extends` + propagation), trait default methods, `Num`/`Clone` constraints |
| `io.pia` | `std_fs`/`std_env`/`std_time`/`std_rng`/`std_process` happy + error paths |
| `args.pia` | `main(argv: list[str])`, top-level value declarations, list rest patterns over `argv` |

```python
#[expose(main)]

from std_io import print

record Config:
    host: str
    port: int = 443

def main() -> unit:
    let config = Config(host="api.example.com")
    print(f"host={config.host} port={config.port}")
```

## Source style

- readable names; small functions; immutable `let` unless `mut` is required;
- explicit module `#[expose]`; narrow exposed wrappers over private authority;
- no `print(secret)`; explicit authorized `declassify`, not accidental flow;
- results/options instead of `null`; pattern matching with checked exhaustiveness;
- structured `Diagnostic`, stable `E_...` codes, notes and hints.

For implementation, see `compiler/frontend/lexer/lexer.ml`, `compiler/frontend/parser/parser.ml`, `compiler/semantic/infer/check.ml`, `compiler/semantic/check_session.ml`, `compiler/semantic/effects/security_checks.ml`, `compiler/semantic/trust/trust_checks.ml`, `compiler/contract/contract.ml`, `compiler/backends/c99/cgen.ml`, the C runtime units under `runtime/` (`pia_runtime.c` and siblings), and `compiler/driver.ml`.

## Code comment policy

Comments explain **why**, never **what**. Code should be readable without narration. Pia source comments are `--` (to end of line) and `*- ... *-` (multiline). See `docs/PROFILE.md` for precisely what this checked profile verifies versus what remains reserved in `docs/`.

## License

MIT — see [`LICENSE`](LICENSE). Security reports: [`SECURITY.md`](SECURITY.md). Changes: [`CHANGELOG.md`](CHANGELOG.md).
