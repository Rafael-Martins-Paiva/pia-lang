# Pia shipped libraries

These modules are ordinary checked Pia source, not compiler builtins. Local modules with the same name always take precedence.

```pia
from std_io import print
from std_list import map, range, sum
from std_string import pad_left, words
from std_math import clamp, gcd
from std_option import unwrap_or
from std_result import unwrap_or as result_unwrap

def inc(value: int) -> int:
    return value + 1

def main() -> unit:
    print(sum(map(inc, range(0, 5))))
    print(pad_left("7", 3, "0"))
    print(words("hello pia"))
    print(clamp(99, 0, 10))
    print(gcd(84, 30))
    print(unwrap_or(Some(4), 0))
    print(result_unwrap(Ok(4), 0))
```

| Module | Contents |
| --- | --- |
| `std_list` | checked generic map/filter/reverse/append/flatten/any/every/find/take/drop/zip/contains/unique/sort/sort_descending/is_sorted; `int` range/sum/product/max_value/min_value; string utilities in `std_string` are separate |
| `std_string` | repeat/pad_left/pad_right/center/truncate/slice/capitalize/lines/words/is_empty/word_count/quote/trim/lower/upper/starts_with/ends_with/replace/split/join; fallible `try_parse_int`/`try_parse_float -> option` for untrusted input (same grammar as `to_int`/`to_float`, `None` instead of aborting) |
| `std_path` | lexical paths over `std_string`: join/basename/dirname/extension/is_absolute/normalize/is_within (`normalize`/`is_within` are lexical only — no symlink/IO resolution) |
| `std_math` | abs/min/max/clamp/sign/pow/factorial/gcd/is_even/is_odd/sum_squares |
| `std_option` | checked generic `option[T]` is_some/is_none/unwrap_or/map/filter/flatten/or_else |
| `std_result` | checked generic `result[T,E]` is_ok/is_err/unwrap_or/map/map_err/flatten/ok/err |
| `std_set` | `Set[T]` over the native hash-indexed `set[T]` (insertion-ordered iteration): empty/from_list/to_list/contains/insert/remove/union/intersect/difference/is_subset/size/is_empty |
| `std_map` | `Map[K,V]` over the native hash-indexed `map[K,V]` (insertion-ordered iteration): empty/get/put/remove/contains_key/keys/values/from_pairs/size/is_empty |
| `std_fs` | `read_file`/`write_file` plus `exists`/`is_dir`/`list_dir`/`make_dir`/`remove`/`rename`/`append`/`read_bytes`/`stat` (record `FileInfo{size,is_dir,modified_unix_ms}`) over gated runtime primitives; expected failures are typed `FsError` (`fs_error_text` renders the canonical message); cap/effect `fs`; module privileges `filesystem.read`, `filesystem.write` |
| `std_env` | `get_env -> option[str]`; cap/effect `env`; module privilege `env.read` |
| `std_time` | `now_unix` (seconds), `now_monotonic_ms`/`sleep_ms` (monotonic clock + sleep), `DateTime`/`unix_to_utc`/`format_iso_utc` (proleptic Gregorian UTC conversion in pure Pia, negative timestamps included); cap/effect `time`; module privileges `time.read`, `time.sleep` |
| `std_rng` | `random_int(min, max) -> int` inclusive; cap/effect `rng`; module privilege `rng.int` |
| `std_json` | `Json` enum (`Null`/`Bool`/`Int`/`Float`/`Str`/`List`/`Object`) with `parse -> result[Json, str]`, `dumps`/`dumps_pretty`, and accessors (`is_null`, `as_bool`/`as_int`/`as_float`/`as_str`/`as_list`/`as_object`, `field`); pure Pia, nesting depth-limited |
| `std_net` | TCP/UDP client+server with timeouts and `poll_readable` readiness; HTTP/1.1 client (`http_get`/`http_post`/urls) and server (`http_serve`, `http_serve_routes` routing with exact/prefix/method match + 404); TLS client+server via dlopen libssl (`tls_connect_verified` with system CA + hostname check — no unauthenticated client is exposed — `https_*`, `https_serve`, `tls_listen`/`tls_accept`); cap/effect `net`; module privileges `net.*` with per-function narrowed declarations on every exposed wrapper (e.g. `tcp_connect` requires only `net.connect`, `https_*` only `net.tls`) |
| `std_crypto` | SHA-256 (`sha256`/`sha256_hex`), HMAC-SHA256, PBKDF2-HMAC-SHA256 (`pbkdf2_sha256`/`derive_key`), password hashing (`hash_password`/`verify_password`), ChaCha20-Poly1305 AEAD (`encrypt`/`decrypt` with random nonce, `encrypt_with_nonce`/`decrypt_with_nonce`), OS random bytes/keys (`random_bytes`/`new_key`), `secure_eq`, hex/base64 codecs; cap/effect `crypto` (`rng` for randomness) over gated runtime primitives; module privileges `crypto.*` (incl. `crypto.verify`, `crypto.key_exchange`), `rng.bytes`; per-function narrowed declarations on every exposed wrapper |
| `std_security` | IFC labeled types `secret`/`untrusted`/`tenant_scoped`/`trusted` (`Secret[T]`/`Untrusted[T]`/`TenantScoped[T]`/`Trusted[T]`, checker-propagated, erased at runtime) plus opaque `TenantId` (`tenant_id`/`tenant_same`/`tenant_scoped_for` — minting gated to this module; per-tenant compile-time separation still future); labeled sources live in the owning modules (`std_env.get_secret`, `std_fs.read_file_secret`, `std_io.read_line_untrusted`) |
| `std_html` | `escape_html(text) -> SafeHtml` (body context); sink `std_io.print_html` |
| `std_sql` | `prepare(template, params) -> SqlQuery` + SQLite executor (`execute`/`query` via dlopen libsqlite3, params bindados como TEXT) and typed params (`SqlParam` SqlText/SqlInt/SqlReal/SqlNull via `prepare_typed`/`execute_typed`/`query_typed`, binding with real storage types) |
| `std_process` | `command(program, args) -> ShellCommand` (argv, no shell) + `run(cmd) -> result[int, str]` via fork/execvp, and `run_capture(cmd) -> result[CaptureResult, str]` (`CaptureResult{status,stdout}`; stderr inherited, spawn failures are `Err`); cap/effect `process`; module privilege `process.exec` |
| `std_io` | `print`/`eprint` (stdout/stderr, same confidential-sink rules), `secure_log`, `read_line`/`read_line_untrusted`/`read_all` (stdin to EOF) over the stdio primitives; cap/effect `stdio`; module privileges `stdio.print`, `stdio.read` |
| `std_cli` | pure-Pia argv parsing over the `list[str]` a `main(argv)` receives: `flag_value` (`--k=v`/`--k v`/`-k`), `has_flag`, `positionals` (everything after `--` is positional), `help_requested` |

Stability tiers, the error model (typed per-module errors —
`FsError`, `JsonError`, `CryptoError`, `NetError`, `ProcessError`,
`PathError`, `SqlError`, `UnicodeError`, each with a
`<module>_error_text` renderer — for expected failures, `panic`
only for documented programmer preconditions), and
the module-header template are specified in
[`docs/adr/0007-stdlib-stability.md`](../docs/adr/0007-stdlib-stability.md).
`Socket`/`TlsSocket`/`TlsListener` (`std_net`) and `Sha256Ctx`/
`AeadStream` (`std_crypto`) are opaque handles minted only by the
gated runtime primitives — they cannot be forged by user code
(ADR 0007 §4).

## Committed contracts

`stdlib/contracts/<module>.piai` is the public baseline of each
module. Regenerate deliberately after an intended API change:

```bash
./scripts/check_stdlib.sh --update   # regenerate contracts
./scripts/check_stdlib.sh            # fmt + strict check + drift gate (also in scripts/verify.sh)
```

User-defined **generic functions + records + enums** are supported. `std_list`, `std_option`, `std_result` expose checked generic APIs where no typeclass constraints are required; `sum`, `product`, `max_value`, `min_value`, `range`, integer `std_math` remain type-specific. String handling is byte-length preserving but these convenience operations are not full Unicode text processing.

## Resolution

Imports check the importing directory first, then `PIA_STDLIB`, repository `stdlib`, executable-relative `stdlib`, installed `share/pia`, `share/pia/stdlib`, `/usr/local/share/pia*`, `/usr/share/pia*`. Set `PIA_STDLIB` explicitly when embedding Pia.

```bash
export PIA_STDLIB=/path/to/pia/stdlib
```

Package builds can run `dune install`; shipped libraries are installed under `share/pia`.
