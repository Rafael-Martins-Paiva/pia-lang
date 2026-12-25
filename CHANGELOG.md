# Changelog

All notable changes to Pia are documented here. The format is based on
[Keep a Changelog](https://keepachangelog.com/en/1.1.0/), and this project
adheres to [Semantic Versioning](https://semver.org/spec/v2.0.0.html).

## [Unreleased]

### Added

- Formatting gate for all sources: `scripts/check_fmt.sh` enforces
  ocamlformat 0.26.1 (`.ocamlformat`) on OCaml, clang-format
  (`.clang-format`) on the C runtime, `pia fmt --check` on every
  `.pia` source, and shellcheck on `scripts/`; wired into
  `scripts/verify.sh` and CI, with conventions in `docs/STYLE.md`.
  All OCaml and runtime C sources were reformatted (layout only —
  no generated C, contract, or output goldens change, except the
  `operators` contract hash after reindenting two comment lines).
- Stdlib professionalization (ADR 0007): `std_cli` now ships in
  `dune install`; committed `.piai` contracts for every shipped
  module under `stdlib/contracts/`, enforced by
  `scripts/check_stdlib.sh` (fmt + `check --strict` + contract drift,
  wired into `scripts/verify.sh`); uniform module headers
  (`#[cap]`/`#[effect]` ceilings) on `std_env`, `std_fs`, `std_io`,
  `std_rng`, `std_time`, `std_process`; stability tiers and the
  error model documented in `docs/adr/0007-stdlib-stability.md`;
  new `std_env`/`std_rng` tests and expanded `std_fs`/`std_io` tests.
  `std_process.CaptureResult` is now a transparent alias of
  `ProcessOutput` (one record, both names — docs previously disagreed
  on which type `run_capture` returns). Breaking: `Socket`,
  `TlsSocket`, `TlsListener`, `Sha256Ctx` and `AeadStream` are now
  opaque handles (the gated primitives were re-typed in the checker;
  forging one is `E_CONSTRUCTOR_UNEXPOSED`) — code that constructed
  them or touched `.fd`/`.handle` must use the constructors instead.
  Breaking: every public `result[T, str]` in the shipped libraries
  is now typed — `FsError`, `JsonError`, `CryptoError`, `NetError`,
  `ProcessError`, `PathError`, `SqlError`, `UnicodeError`, each with
  a `<module>_error_text` renderer (ADR 0007 §2); code that matched
  error strings or concatenated them must switch to the variants /
  renderers. Version aligned to 0.1.0 (binary, `.piai` `version`, and
  `pia.opam` previously disagreed). Contract loader synthesizes
  imports for external types referenced in contract signatures
  (e.g. `std_fs::FsError`), so contract-only checking resolves
  cross-module signature types. Stdlib documentation pages are
  generated into `docs/stdlib/` from `pia doc` (signatures plus
  source comments; every exposed item is documented) and are
  drift-checked alongside contracts by `scripts/check_stdlib.sh`.
  A stdlib hot-path benchmark (`bench/stdlib_bench.pia`) joined
  `scripts/bench.sh`. Breaking (internal): `std_net`, `std_crypto`,
  `std_string` and `std_json` are now split into `std_<lib>_<part>.pia`
  submodules behind facades (public imports unchanged; dune install
  flattens directories, so flat submodule files are used); opaque
  handle types moved accordingly (`std_net_socket::Socket`,
  `std_crypto_hash::Sha256Ctx`, `std_string_builder::StringBuilder`).
  Fixed: cross-module type-mismatch diagnostics anchored inside
  stdlib modules instead of the call site (physical span-table keys
  + unrestored current span + unregistered Expr/assert statements);
  regression test in `test_backend_cli`.


- Package-root module resolution with folder modules: imports now
  resolve from the project import root first — the manifest directory
  by convention, or `[package] src` in `pia.toml` as an override
  (validated relative and inside the package; dependencies honour
  their own `src`). Dotted names map to folder paths
  (`from auth.users import make` finds `auth/users.pia` under the
  root), so sibling domains import each other by package name and a
  folder needs no `__init__`. A sibling facade file (`auth.pia` next
  to `auth/`) re-exports the imported names it lists in `#[expose]`
  (origin identity preserved, including nominal types; the origin
  must expose them). File-relative resolution inside the importer's
  own package is deprecated (`W_IMPORT_FILE_RELATIVE`, package-root
  name suggested) and stays silent without a manifest. Module
  identity is now the anchor-relative logical path; the same logical
  module defined by two files is `E_IMPORT_DUPLICATE_MODULE`.
  `pia new` scaffolds `pia.toml` + an empty `pia.lock`.

### Security

- Supply-chain/build hardening: the C runtime and stdlib are no
  longer searched in the working directory (`cwd/runtime`,
  `cwd/stdlib` could substitute the compiler TCB from a cloned
  project); manifest dependency names/git URLs/revs are validated at
  load time before any git/curl invocation (leading-dash options and
  `ext::` transports rejected, git transports allowlisted via
  `GIT_ALLOW_PROTOCOL`, clone uses `--`); http:// registries are
  refused (HTTPS-only fetching with `--proto '=https'`, TLS ≥1.2 and a
  download size cap); the build/runtime-object caches no longer fall
  back to a project-local `.pia/cache`, cache dirs are `0700`, cached
  runtime objects are trusted only against a per-object sha256
  manifest, and cache restore writes via unique temp files.
- `#[trust(hash "…")]` pins are now verified against the module
  source (normalized form with the pin literal zeroed; mismatch is
  `E_TRUST_HASH_MISMATCH`); `#[extern(symbol)]` symbols must be plain
  C identifiers (previously emitted verbatim into generated C — a
  code-injection vector from source or `.piai` contracts).
- Runtime boundaries: `PIA_GRANTS` path scopes are lexically
  normalized on both sides before matching (`data/../secret` no
  longer satisfies a `data/*` grant); SQLite execution runs under an
  authorizer denying `ATTACH`/`DETACH`/`PRAGMA`/`load_extension`;
  `trust_url` rejects numeric IPv4 forms (`2130706433`, `0x7f.1`,
  octal, `::ffff:`-mapped) resolving to non-public addresses;
  `confine` returns the resolved absolute path instead of the
  caller's text. Breaking: `FilePathSafe` values are now canonical
  absolute paths.
- Robustness: parser and JSON nesting depth limits (512) turn
  stack-overflow crashes on hostile input into diagnostics
  (`E_PARSE_TOO_DEEP` / JSON parse errors); `pia test` is bounded by
  a default 120s timeout (`--timeout 0` disables); Ed25519 scalar
  multiplication in the compiler is constant-time (no secret-dependent
  branch or zero-limb skip); X25519 rejects all-zero shared secrets;
  ChaCha20-Poly1305 (one-shot and streaming) now runs through
  libcrypto EVP instead of the hand-rolled implementation (no
  fallback: without libcrypto these primitives report
  `LibraryUnavailable`);
  Argon2id memory and PBKDF2 iteration caps tightened; the debug
  adapter socket lives in a private `0700` directory instead of a
  predictable `$TMPDIR` path; `tcp_recv_all`/`tls_recv_all`
  accumulate chunks linearly instead of quadratic concatenation.
- `FilePathSafe` reads/writes (`read_file_safe`/`write_file_safe`)
  now open through the runtime's fd-confined walk (`openat` +
  `O_NOFOLLOW` per component, final component `O_NOFOLLOW`) instead
  of re-opening the resolved path string, so a symlink swapped in
  after `confine()` — including the final component — fails closed
  rather than escaping the confined root.
- More boundaries: `http_get_trusted` now connects via the new
  `tcp_connect_public`, which refuses non-public resolved addresses
  (loopback/private/link-local/documentation), closing DNS-rebinding
  from hostname allowlists; the HTTP server caps header blocks at
  1 MiB and rejects declared `Content-Length` bodies over 64 MiB up
  front (chunked bodies capped likewise); captured process output
  no longer waits for EOF from grandchildren holding the pipe after
  the direct child exits; attribute-secret flows are rejected at
  the `eprint`/`panic` diagnostic sinks (previously only `print`
  was checked), and attribute-secret flows are now also rejected at
  the export sinks (filesystem writes/appends, TCP/TLS/UDP sends,
  HTTP/HTTPS requests, process command builders, SQL
  prepare/execute) unless explicitly declassified; the
  unauthenticated `tls_connect` was removed from
  `std_net` entirely (breaking — only `tls_connect_verified` with
  system-CA + hostname verification remains, at the wrapper,
  checker-primitive, codegen and runtime levels); generated
  functions now check a per-thread stack bound on entry
  (`pia_stack_check`, limit from the real main/worker stack bounds),
  so unbounded call recursion fails cleanly instead of segfaulting
  (tail calls are unaffected); spawn/spawn_value/pool_submit thunks
  and channel-sent closures may not capture `let mut`/`&mut`
  variables they actually reference (`E_SPAWN_SHARED_MUT`) unless
  the module declares `#[policy(allow_spawn_shared_mut)]`, closing
  the shared-cell data race by default; CI sanitizers now compile every
  runtime unit and also exercise the crypto/security examples.

### Changed (breaking)

- Runtime hardening and dead-API removal (breaking for FFI users of
  the removed symbols): the C `pia_trim`/`pia_lower`/`pia_upper`/
  `pia_starts_with`/`pia_ends_with`/`pia_replace`/`pia_split`/
  `pia_join` functions and the legacy `pia_ref` were removed (the
  stdlib implements the string operations in Pia and the compiler
  emits `pia_ref_cell`); the never-called `__run_capture` and
  `__exec_argv_ex` primitives (and their compiler plumbing) were
  removed in favour of `__exec_argv_capture`; write-only
  trait-dictionary state (rendered type args, associated types,
  nested dictionaries) is no longer emitted or stored. Internal-only
  helpers (`pia_gc_free`, `pia_xrealloc`, `pia_fail2`, `pia_str_len`,
  `pia_map_get`, `pia_map_contains`, `pia_set_contains_indexed`,
  `pia_runtime_error`) moved from `pia_runtime.h` to
  `pia_runtime_internal.h`, and the public header now includes only
  `<stddef.h>`/`<stdint.h>`/`<setjmp.h>` (the emitter adds the
  standard headers generated code needs, plus a compile-time
  `PIA_RUNTIME_ABI_VERSION` check). Behavior fixes: GC frees are
  deferred during marking, channel tables hold stable per-channel
  objects, map/set hashing is order-insensitive and `-0.0`-safe,
  int/float equality and ordering are exact, keys are frozen on
  insertion (NaN keys rejected), TLS/SHA/AEAD handles are
  reference-counted, verified TLS requires hostname verification,
  and exec/capture paths validate cwd/env/argv before fork.
- Privilege system hardening (breaking): removed the inert
  `filesystem.max_open_files` privilege (no primitive ever produced
  or enforced it) and the unreachable single-string privilege
  parameter kind; split `crypto.sign` into `crypto.sign`,
  `crypto.verify` and `crypto.key_exchange`; added bounds to
  `net.tls`/`net.udp`. Transitive inference now propagates
  callees' declared bounds to callers (closing bound laundering
  through undeclared helpers), literal path arguments are
  normalized before scope matching (`data/../secret` no longer
  matches `data/**`, absolute literals match no relative scope),
  and malformed privilege parameters in `.piai` contracts are
  rejected instead of silently dropped. With a non-empty
  `PIA_GRANTS`, gated runtime primitives now enforce host grants
  (filesystem/env/net/process/db scopes); `std_crypto.secure_eq`
  is a constant-time runtime primitive, and `hash_password` /
  `verify_password` cap PBKDF2 iterations at 2,000,000. Internal
  stdlib primitives now also require shipped-stdlib file
  provenance (not merely a matching module name), and `std_net`
  wrappers carry per-function narrowed privileges.

- `pia pion *` subcommands removed from the `pia` binary: package
  management is an external tool (npm/pip-style), not part of the
  language/toolchain. `bin/cli_pion.ml` is deleted; the
  `Pia.Project` manifest/lock layer remains in the library for the
  loader (`pia.toml` policy and dependency roots), and
  `docs/PACKAGES.md` now records the design as the specification
  for the future standalone tool.
- Contract schema renumbered to `0.1` (was developed as `0.3`/`0.4`
  pre-release; nothing was ever shipped under those numbers). Only
  `0.1` is accepted by the loader. Tool version baseline is now
  `0.0.1` (`pia version`, scaffold template, contract module
  version).

- `print`/`secure_log` moved from compiler core builtins to the new
  `std_io` standard library, modelled on C's `stdio.h`: they now require
  an explicit `from std_io import print` (without it, `print` is an
  unknown name). Underneath, `std_io` wraps the internal
  `__print`/`__secure_log` primitives, which resolve only inside the
  `std_io` module. Preserved guarantees: `stdio` cap/effect inference
  and the `secret → std_io.print` rejection (now at the call site).
  See `docs/CORE.md` §5b. All shipped examples, stdlib tests, the
  `pia new` scaffold, and the REPL were migrated.
- Pia source comments changed from `#` to `--` (to end of line), with
  new multiline comments `*- ... *-` (same delimiter opens and closes;
  unterminated blocks raise `E_LEX_UNTERMINATED_COMMENT`). `#[...]`
  attributes are unchanged, and a bare `#` is now an invalid character.
  All shipped `.pia` sources, `pia doc` comment extraction, the REPL
  continuation scan, and LSP comment skipping were migrated.

### Fixed

- Generated C for references (`&'a x` / `&'a mut x`) is warning-free under
  strict C99 again: the phantom lifetime string argument of
  `__ref`/`__ref_mut` (ignored by `pia_ref`, which takes only the value)
  is no longer rendered, so it cannot emit an unused literal temporary
  (`pia_t*_literal = pia_str_len("'a", 2)`) failing `-Werror`. The
  strict-C regression program now exercises shared and mutable
  references, and `examples/ownership.pia` demonstrates them again.
- Generated C is now warning-free under `-Wall -Wextra -Werror -pedantic`:
  synthetic trait-dispatch stubs, closure functions, and statement-expression
  results emit `(void)` casts for otherwise unused parameters/variables.
  The 5 `tests/golden/generated_c/` goldens were regenerated accordingly
  (additions only).
- C runtime: `pia_clone_inner`, `pia_equal`, and `pia_render` now handle
  `P_DICTIONARY` explicitly instead of falling through (previously a
  `-Wswitch` warning and silent fallthrough to unit/false/empty render).
- C runtime: removed dead static helpers
  `pia_dictionary_associated_type` and `pia_dictionary_nested`.
- Checker: direct function-call callees now register a synthetic type
  (previously missing for cross-module generic calls such as the new
  `std_io::print`, which the synthetic-coverage test now verifies).
- Parser (references): `&'a t.field` and `&'a xs[i]` no longer parse
  silently as field/index access on the reference (which changed the
  resulting type from `&'a T` to the field/element type). The operand
  of `&` is now a full postfix expression and the checker rejects
  non-variable operands with `E_BORROW` ("references require a
  variable"): references to fields/elements do not exist (nor does a
  raw pointer type). Parenthesised auto-deref (`(&'a t).field`,
  `(&'a xs)[i]`) is unchanged.
- Docs: README no longer lists async/spawn and ownership/borrow as
  wholly unimplemented; the implemented minimum (real-thread
  spawn/cancel/channels/select, `#[linear]`, borrow regions, typed
  lifetimes) and its remaining limits are stated where the profile is
  described (`docs/PROFILE.md` now also documents `*r` reads and the
  snapshot visibility limits of `*r = v`).

### Added

- Granular privileges: `#[privileges(domain.operation(param=bound), ...)]`
  at library/file, (nested) module, value and function levels — e.g.
  `filesystem.write(max_bytes=1048576)`, `filesystem.max_open_files(10)`,
  `filesystem.*` domain wildcards, `env.read(names=[...])`,
  `net.connect(hosts=[...])`, `process.exec(commands=[...])`,
  `rng.int(min=..., max=...)`, `crypto.kdf(max_iterations=N)`,
  `ffi.native` (default for `extern`; legacy alias `unsafe.ffi`;
  `extern` declarations must live in a module declaring it — an
  isolated FFI layer with no raw pointers in the language and external
  memory only behind opaque handles). Declarations only narrow
  (library → module → function), transitive per-call caller checks,
  literal-size/name/range checks (`E_PRIVILEGE_LIMIT`), `with <cap>:`
  domain grants inside blocks, consistency with declared
  `#[cap]`/`#[effect]`, and `extern` defaults. Multiline `#[...]`
  attributes are now lexed across lines (formatter indents their
  continuation lines), and imports inside nested modules join
  dependency collection. Contracts bump to schema 0.3
  (`module_privileges`, per-function `privileges` /
  `caller_required_privileges` / `module_privilege_ceiling`; loader
  still accepts 0.1/0.2), all goldens regenerated, shipped `std_*`
  modules declare their module privileges, and `pia.toml`
  `[permissions.<dep>]` grants also validate required privileges
  (`E_PRIVILEGE_NOT_GRANTED`; quoted keys with `=` now parse).
  New diagnostic codes `E_PRIVILEGE_*` registered in `pia explain`;
  see `examples/privileges.pia` and `docs/PROFILE.md` §Privilégios.
- Advanced LSP (`pia lsp`): incremental document sync (ranged edits with
  UTF-16 positions, stale-version rejection, full-text changes still
  accepted) and a checker-backed symbol index shared by completion,
  hover, definition and signature help. Completion resolves
  cross-module signatures with exposure honoured, offers submodule
  members, imported enum constructors, record fields and trait-impl
  methods after `.`, and falls back to a syntactic index of the current
  file plus its imports while a document is mid-edit. Hover renders the
  resolved signature with its origin module; definition jumps across
  files; signature help tracks the active parameter.
- Incremental build cache: `pia build`/`run` (including `--object`)
  key artifacts by per-module source hashes plus options, `CC` and the
  C runtime sources, restoring generated C, source map and artifact on
  a hit without re-running `cc`. New `--no-cache` / `--cache-dir`
  flags, `PIA_CACHE_DIR` / `PIA_NO_CACHE` / `PIA_CACHE_DEBUG`, and
  `pia cache info|clear`. Entries are verified against their manifest
  hashes, written atomically, and never cached on failure.
- REPL multiline entries: unbalanced brackets, open strings, trailing
  operators/commas and indented blocks continue at the `.. ` prompt;
  statement blocks (`if`/`match`/`try`/...) execute as typed instead of
  being wrapped in `print(...)`.
- Updated examples: new runnable `collections` (native `map`/`set`/`array`
  + comprehensions), `traits` (user traits/impls, checked kinds, derive),
  `concurrency` (`async def`, spawn/futures, channels, `select`),
  `serialization` (round-trips) and `ownership` (`#[linear]`, borrows,
  lifetimes) examples; `generic`, `closures`, `functions`, `exceptions`
  (`finally`/`errdefer`), `matching` (list rest patterns), `records`
  (derive) and `stdlib` (`std_set`/`std_map`/`sort`) refreshed to the
  current profile. Golden outputs/contracts (and generated C for
  `generic`/`matching`) regenerated; README/`docs/EXAMPLES.md` listings
  updated.
- Gated I/O primitives + stdlib wrappers: `std_fs` (`read_file`/`write_file`
  returning `result`), `std_env` (`get_env`), `std_time` (`now_unix`),
  `std_rng` (`random_int`), `std_io.read_line`; internal `__*` primitives are
  callable only from their owning `std_*` module and carry inferred
  caps/effects (`fs`/`env`/`time`/`rng`/`stdio`).
- `std_net` network library: TCP client/server sockets (`tcp_connect`,
  `tcp_listen`, `tcp_accept`, `tcp_send`, `tcp_recv`, `tcp_recv_all`,
  `tcp_close`, `local_port`) over new gated `__tcp_*` runtime primitives
  (runtime-tracked descriptors, bounded connect/IO timeouts, expected
  failures as `Err(strerror)`), plus an HTTP/1.1 client (`http_request`,
  `http_get`, `http_post`, `http_get_url`, `http_post_url`; chunked and
  Content-Length bodies, `http://` only — no TLS) built in pure Pia on top.
  Inferred cap/effect: `net`. New `examples/net_json.pia`.
- `std_json` pure-Pia JSON library: recursive `Json` enum
  (`Null`/`Bool`/`Int`/`Float`/`Str`/`List`/`Object`), `parse` to
  `result[Json, str]` (full string escapes incl. `\u` surrogate pairs,
  depth limit, integer-overflow falls back to `Float`), compact/pretty
  `dumps`, and `as_*`/`field` accessors.
- `std_crypto` cryptographic library over new gated runtime primitives
  (callable only from `std_crypto`, inferred cap/effect `crypto`, `rng`
  for randomness): SHA-256, HMAC-SHA256, PBKDF2-HMAC-SHA256 with bounded
  parameters, OS random bytes/keys from `/dev/urandom` (fail-closed),
  and ChaCha20-Poly1305 AEAD (RFC 8439; `encrypt`/`decrypt` prepend a
  random nonce, `*_with_nonce` variants for interop, authentication
  failure is `Err` and releases no plaintext). Pure-Pia helpers:
  `hash_password`/`verify_password` (self-describing
  `pbkdf2-sha256$iterations$salt$dk` format), `secure_eq`, and hex/base64
  codecs. New `examples/crypto.pia`. The `crypto` effect was added to
  the known-effects list (the cap already existed).
- Typed IFC: `Secret[T]`/`Untrusted[T]`/`TenantScoped[T]`/`Trusted[T]`
  are checker types propagated through operators, containers, fields,
  patterns, calls, and labeled conditions/f-strings; `std_io.print`
  rejects confidential labels (`E_SECRET_PUBLIC`), `secure_log`
  accepts `Secret[str]`, plain parameters reject labeled values,
  generic instantiation with labeled types is rejected (`E_IFC`), and
  `declassify` is the explicit unwrap. `std_security` wraps via gated
  `__*_wrap` primitives; labeled sources in `std_env`/`std_fs`/`std_io`.
- Sink types with gated builders and minimal sinks: `SafeHtml`
  (`std_html.escape_html` + `std_io.print_html`), `TrustedSqlString`
  (`std_sql.prepare` parameterized builder, no DB executor),
  `ShellCommand` (`std_process.command`/`run` via fork/execvp, new
  `process` cap/effect), `UrlTrusted` (`std_net.trust_url` allowlist +
  local/private host blocking, `http_get_trusted`), and `FilePathSafe`
  (`std_path.confine` + `std_fs.read_file_safe`/`write_file_safe`).
  New `examples/security.pia`.
- Cryptographic `.piai` verification: pure-OCaml SHA-512 + Ed25519
  (RFC 8032), `pia contract --sign-key` writes an Ed25519
  `provenance_signature` over the rendered contract, `pia keygen`
  creates seed files (0600) and prints trust-root lines, and the
  loader verifies signatures against trust roots
  (`--trust-root`/`PIA_TRUST_ROOTS`) with key/hash revocation
  (`--trust-revoke`/`PIA_TRUST_REVOCATIONS`) when roots are configured.
- Conservative mark-sweep GC in the C runtime (ADR 0002): every allocation
  registered, module-global roots emitted in generated `main`, stack scan,
  cycles safe, `atexit` free-all so ASan `detect_leaks=1` passes in CI.
- `std_set` and `std_map` libraries (unique-list / association-list
  invariants) and `sort`/`sort_descending`/`is_sorted` in `std_list`.
- `pia fmt` canonical re-indentation from lexer token depths (comments and
  line contents preserved, idempotent, whitespace fallback for unlexable
  indentation).
- Persistent `pia repl`: imports, bindings, sequential assignments and
  `def`/`record`/etc. blocks accumulate across lines.
- `pia lsp`: minimal stdio language server (initialize/shutdown/exit,
  full-sync documents, checker-driven `publishDiagnostics` incl. warnings).
- Warnings channel end-to-end (session -> checker result -> driver ->
  CLI/JSON/LSP): unreachable-case warnings `E_MATCH_REDUNDANT_CASE` by
  sound structural pattern subsumption; guarded earlier cases never subsume.
- Multi-error recovery at function/module/dependency granularity: one run
  reports all independent type errors and dependency parse errors.
- `pia doc` per-item sections from `#` comment blocks above items, plus the
  contract JSON block.
- Bare `assert <condition>` statement syntax (desugars to the `assert`
  builtin call), as the stdlib test suites already assumed.
- LSP `textDocument/completion` (document declarations, imports, keywords,
  builtins) alongside hover.
- Runtime split by subsystem: GC/allocator (`pia_runtime_gc.c`), trait
  dictionaries (`pia_runtime_dict.c`), values/clone/arithmetic
  (`pia_runtime_values.c`) and strings/rendering/conversions
  (`pia_runtime_strings.c`) extracted from `pia_runtime.c` (now the core:
  failure helpers, gated primitives, print, raise), sharing
  `pia_runtime_internal.h`; build, `scripts/verify.sh`, CI and the strict-C
  test compile all five runtime files.
- Separate compilation linking: `pia build <file>.pia --object` emits a
  relocatable object (no `main`); building an importer links the `.o` files
  of contract-loaded dependencies (missing object is a clear `E_BUILD`).
  Shared generated infrastructure (trait dispatch, fnptr wrappers, stdlib
  bodies, module initializers, constructors) is emitted `PIA_WEAK` so
  multiple translation units link without duplicate-symbol errors.
- Consumable `.piai` contracts: when a dependency's `.pia` is absent, the
  loader reconstructs a synthetic module from the sibling `.piai`
  (functions/records/enums/opaque/values, caps and effects enforced across
  the boundary for checking; see the linking entry above for builds). Shared hand-written JSON module in the compiler
  library (`compiler/json.ml`) now backs both contract loading and `pia lsp`.
- Contract schema 0.2: exposed exceptions render as items (type
  parameters, named payloads) and reconstruct in the loader; traits
  render `associated_types` and implementations as grouped objects
  (`target`, `trait_type_args`, `associated_types`, `methods`), and the
  loader rebuilds trait declarations plus synthetic impl blocks with
  signatures specialized by substituting `Self`, trait type arguments
  and associated types in rendered types. Default expressions for
  function parameters and record fields render as a JSON tree over the
  reconstructible subset (literals, variables, constructors, calls,
  operators, field/index, conditional, f-strings; otherwise `null` with
  the primitive-synthesis fallback), so e.g. `x: int = 40 + 2` keeps its
  value across the boundary. Schema 0.1 contracts remain accepted.
  Constructors of contract-only modules are declared by prototype in
  importers (definitions stay in the linked `.o`). Contract goldens
  regenerated for schema 0.2.
- Deref reads: `*r` is now an expression (desugars to the existing
  `__deref`/`pia_deref` path; `**rr` dereferences a reference to a
  reference). Previously only `*r = v` assignment and field/index
  auto-deref existed, so a scalar reference could not be read at all.
  No raw pointer type is introduced: `*` in expression position is
  dereference, never a pointer type or address-of-general-expression.
- New examples: `basics.pia` (`while`/`elif`/`else`/`not`, `float`,
  `bytes`, conditional expressions, tuples), `refs.pia` (references
  as parameters/returns, elided lifetimes, bounds, phantom lifetimes,
  `*r` reads, snapshot visibility), `declared.pia`
  (`#[cap]`/`#[effect]`/`#[data]`/`#[policy]`, `with` capability
  blocks, `extern def` under `with unsafe:`), `traits_advanced.pia`
  (associated types, supertraits, trait default methods,
  `Num`/`Clone`), `io.pia` (`std_fs`/`std_env`/`std_time`/`std_rng`/
  `std_process`), and `args.pia` (`main(argv)`, top-level values).
  `generic.pia` and `concurrency.pia` gained `Clone`/`Num`, generic
  exceptions, compact records, `cancel`/`block_on`, and
  `select`/`await` coverage. Golden contracts/outputs added or
  regenerated for all of them.

### Changed

- GC snapshot hardening: the cycle-start worker snapshot is
  taken under the registry lock with a per-slot generation —
  workers registering after the snapshot are deterministically
  excluded from that cycle, and a reused slot is never scanned
  with the previous worker's stack range.
- Bare lifetime atoms in signature annotations infer as
  parameters (`Box['zzz, T]` in a parameter), matching the
  existing reference-head inference in def/fn/trait/impl
  signatures. Bound ends still never infer from bounds.
- Elided lifetimes and declaration inference: `&T`/`&mut T`
  annotations and `&x`/`&mut x` creation accept a fresh
  synthetic lifetime per occurrence (inferred as a parameter,
  unifying as a wildcard). Bare lifetime atoms in type
  declaration fields/payloads and in body let annotations
  infer as declaration-local phantom parameters (not counted
  in registered type arity); bare atoms in signature
  annotations still require declaration.
- Pauseless GC snapshot: cycle-start snapshots no longer park
  workers. The collector signals each worker (SIGUSR2) to flush
  its registers into its registry slot and seeds stacks/register
  dumps while mutators keep running, so even workers spinning
  in FFI without safepoints are captured. Combined with the
  concurrent finish, a full cycle now runs without stopping
  any mutator.
- Body lifetime inference: lifetimes used in bodies
  (`&'a x`, `borrow x as 'a:`, ref heads in let annotations)
  are inferred by scanning the body AST of `def`/`fn` (nested
  closures are a scope boundary and infer their own), trait
  method defaults and impl methods (matched by effective
  name). Bare lifetime atoms in body annotations still
  require declaration.
- Signature lifetime inference: lifetimes used as reference
  heads (`&'a`) in `def`/`fn`/trait-method parameter and
  return annotations are inferred as parameters when absent
  from the binder (bare atoms also infer in `impl` targets);
  bound ends are never inferred and body-only lifetimes
  still require declaration. Impl methods match trait
  methods on effective (declared + inferred) parameters.
- Lifetimes on trait methods: `def m['a: 'b, 'b](value: Self, ...)`
  in traits, with impls required to declare the same lifetime
  parameters by name and every trait-method lifetime bound
  (`E_TRAIT_METHOD` otherwise; duplicate lifetimes and type
  constraints on lifetimes are `E_BORROW`). Dispatch shortens
  references along trait-method bounds combined with caller
  bounds. Contracts render/reconstruct per-method
  `lifetime_params`/`lifetime_bounds`.
- Concurrent GC finish: the stop-the-world pause moved to
  marking start (snapshot of roots/stacks/registers only).
  Marking stays incremental with write barriers, and the
  finish no longer parks workers: unreachable blocks are
  quarantined for one cycle and freed in the next only if
  still unreachable, so freeing is safe while mutators run.
- Lifetime bounds: `'a: 'b` in `def`/`fn` bracket lists and
  `where` clauses declare that `'a` outlives `'b`. References
  may shorten along declared bounds (transitively) at creation
  from a typed borrow, return, assignment, annotated let and
  call arguments; unknown/non-lifetime bound ends are
  `E_BORROW`. Contracts render/reconstruct `lifetime_bounds`.
- Impl lifetime binders and constraint propagation: `impl`
  headers follow the `def`/`fn` lifetime rules (duplicate
  lifetimes and type constraints on lifetimes are `E_BORROW`;
  `'a: 'b` bounds are accepted, stored and rendered as
  `lifetime_params`/`lifetime_bounds` in impl contracts).
  Lifetime arguments of named/structural types shorten along
  declared bounds, with strict mismatch at fixed types
  (return/assignment/annotated let). Impl header constraints
  whose instantiated param type is still a caller type variable
  are propagation obligations: the caller must declare the
  constraint, otherwise `E_TYPE_CONSTRAINT` at the trait call.
- Preemptive cancellation: `cancel` now also sends SIGURG to a
  running parallel worker; the handler unwinds to the task
  trampoline even from code that never reaches a safepoint
  (tight loops, long FFI calls such as the new
  `pia_spin_forever` helper), except inside runtime critical
  sections (mutexes/malloc/GC locks) where the next safepoint
  remains the backstop.
- GC write barriers: generated cell stores and runtime setters
  (`pia_field_set`/`pia_index_set`/`pia_set_deref`, constructors,
  closures, channel queues, dictionaries) record dirty ranges
  that incremental marking shades, closing the black-to-white
  hole. The finish pause now only reseeds roots/stacks, applies
  pending barriers and drains unscanned marked blocks before
  sweeping — no authoritative heap reseed.
- Incremental GC marking: heap marking now proceeds in bounded
  chunks at allocation/loop/function safepoints while mutators
  run, with a short authoritative stop-the-world finish (roots
  and stacks reseeded, unscanned marked blocks drained) before
  sweeping. New allocations during marking start
  marked-but-unscanned.
- Call-boundary safepoints: generated functions start with a
  `pia_gc_safepoint()` call so recursive compute-only code
  observes cancellation and stop-the-world requests promptly.
- Impl parameter constraints: `impl[T: Show] Trait for Box[T]:`
  and `where` clauses in impl headers act as applicability
  conditions at dispatch selection (candidates whose constraints
  are unsatisfied for the concrete receiver are skipped). The
  impl body is still checked without them.
- Qualified constructor disambiguation: `Weird.Some(41)` and
  `case Weird.Some(v):` resolve through the named type (also
  cross-module via imported types), so user enum cases colliding
  with builtin constructors can be constructed and matched.
- Serialization round-trip for `Some`/`None`/`Ok`/`Err`-named
  enum cases: the writer always emits the tagged `$enum` form
  and option/result schemas accept both `$enum` and the legacy
  `$some`/`$none`/`$ok`/`$err` forms.
- `select` statement over channels and futures: cases
  `v = recv(ch)`, `v = await(f)`, and an optional `default:`
  pick the first ready case in declaration order. Without a
  default it blocks (condvar/poll in parallel mode, pending-task
  draining with deadlock detection in cooperative mode); with a
  default it is non-blocking. Case expressions must be channel
  or future variables.
- Loop back-edge safepoints: MIR lowering inserts
  `pia_gc_safepoint()` calls at `while`/`for` loop heads so
  compute-only loops observe cancellation and stop-the-world
  collection requests without allocating.
- Lifetimes in type positions: lifetime arguments on generic
  named types (`Box['a, int]` with `record Box['a, T]`) must be
  declared in the enclosing function, and returning a type
  carrying an undeclared lifetime is rejected (`E_BORROW`).
- Whole-value assignment through mutable references: `*r = v`
  desugars to a `__set_deref` builtin that writes the reference
  snapshot slot (shared refs are rejected with `E_MUTABILITY`;
  escaping closures in the assigned value are rejected for
  typed borrows).
- Reference types with lifetimes: `&'a T` and `&'a mut T` in type
  positions, created by `&'a x` / `&'a mut x` over locals (the
  lifetime must be declared in the enclosing function). Field
  and index reads auto-dereference; field/index assignment
  requires a mut reference; creating a reference borrows rather
  than moves; returning a reference whose lifetime is not
  declared in the signature is rejected (`E_BORROW`). Runtime
  references are shallow named snapshots sharing heap buffers.
- Task cancellation: `cancel(id|future)` marks a task for
  unwinding at its next allocation safepoint (thread trampoline
  longjmp, or never-run for queued cooperative tasks). Awaiting
  a cancelled task is a fatal runtime error; `block_on` on one
  succeeds idempotently.
- Stop-the-world GC collection with worker safepoints: spawned
  threads register their stack ranges and park at allocation
  safepoints (or are scanned as blocked inside joins/condvars and
  registry locks) so the main thread can collect while workers
  are active, instead of deferring collection until all workers
  join. Workers that never allocate can delay collection.
- Lifetimes in contracts and wider escape checking: contracts
  carry per-function `lifetime_params` (reconstructed by the
  loader), trait methods reject lifetime parameters
  (`E_BORROW`), and typed-borrow escapes are also rejected for
  field/index stores and closures handed to
  `spawn`/`spawn_value`/`send`.
- Typed lifetimes: lifetime parameters (`'a`-style entries in
  `def`/`fn` brackets; duplicates and constraints rejected with
  `E_BORROW`) can name borrow regions (`borrow x as 'a:` must
  declare `'a`); closures created inside a typed region that
  reference the borrowed variable cannot escape via return or
  assignment (`E_BORROW`). Untyped regions keep prior semantics.
- Scheduler-integrated blocking receive: `recv_blocking(ch) ->
  option[T]` waits on the channel condvar in parallel mode and
  drains pending tasks in cooperative mode (deadlock with no
  pending tasks is a fatal runtime error), and `close(ch)` wakes
  all receivers (`None` once closed and drained; sending on a
  closed channel fails). `block_on` is now idempotent like
  `await` for cross-mode consistency.
- `async def` sugar: `async def name(params) -> ret:` desugars
  to a wrapper returning `future[ret]` that spawns a thunk
  calling the private body function (defaults stay on the
  wrapper and forward by name; generics and recursion work;
  `async` trait impl methods are rejected with `E_ASYNC`).
- Real parallelism for spawn (ADR 0004 addendum): after a GC and
  exception-frame audit, `spawn`/`spawn_value` now run on worker
  threads by default (`-pthread`): the GC registry is mutex
  guarded with collection deferred while workers are active,
  `pia_exn_top` is thread-local, and task/channel tables are
  mutex protected. `PIA_COOPERATIVE=1` restores the cooperative
  FIFO execution on the main thread. Awaiting a task from itself
  is a runtime error.
- Named and mutable borrows: `borrow mut x as nome:` regions
  allow assignment to `x` and its fields inside the region even
  for immutable bindings, without consuming the move. Mut
  borrows cannot nest inside any active borrow of the same
  variable, shared borrows may nest inside mut borrows, active
  region names must be unique, and borrowing a moved or partial
  linear value is rejected (`E_LINEAR`).
- Flow-sensitive linear tracking: `#[linear]` bindings are now
  tracked per binding in scope frames (pushed/popped by blocks),
  with path joins for `if`/`match`/conditionals/`and`-`or`
  (moved on all paths stays moved; moved on some paths becomes
  partial and is rejected at later use or drop) and shadow
  restore at block exit. `try` uses a conservative join.
- Cooperative channels: `channel[T]()`, non-blocking
  `send(ch, v) -> unit`, and `recv(ch) -> option[T]` (`None` when
  empty; producers run only via await/block_on/scope exit).
  Unbounded queues over a 256-channel GC-rooted table; channel
  operations infer the `spawn` cap/effect.
- Futures and structured spawn scopes: `spawn_value(thunk) ->
  future[T]` and `await(future) -> T` (idempotent; runs pending
  tasks FIFO through the future id and returns the stored
  result), plus `spawn_scope:` blocks that join all child tasks
  at exit. Futures let-bound or assigned inside a scope must be
  awaited by name before scope exit, and `return` inside a scope
  is rejected (`E_ASYNC`). Task results are retained for the
  process lifetime (1024-task slice limit); the task table is a
  registered GC root.
- Cooperative structured spawn (ADR 0004): `spawn(thunk) -> int`
  enqueues a `() -> unit` closure and `block_on(id)` runs pending
  tasks FIFO through that id on the main thread (unknown/completed
  ids fail at runtime). Spawn/block_on infer the `spawn`
  cap/effect; non-unit and generic thunks are rejected
  (`E_ASYNC`). No values, cancellation, or preemption yet.
- Minimal safe serialization: `serialize(value) -> str` and
  `deserialize(text) -> option[T]` over a tagged textual format
  (primitives, collections, tuples, option/result, records and
  enums), validated at runtime against a schema generated from
  the static element type (malformed or mismatched input yields
  `None`). Secret-data, linear, opaque, function, exception, and
  unresolved generic types are rejected statically
  (`E_SERIALIZE`); enum cases named `Some`/`None`/`Ok`/`Err` do
  not round-trip.
- Lexical borrow regions: `borrow x:` blocks over `#[linear]`
  variables count references inside as borrows (repeated and
  in-loop reads allowed) without consuming the single move,
  which must still happen exactly once outside (borrow-only
  values are dropped-unused errors; borrowing an unknown name
  is `E_LINEAR`). Codegen emits the block body only.
- Minimal ownership slice (`#[linear]`): records/enums/opaque types
  marked `#[linear]` have their variables (parameters, `let`s,
  pattern bindings) tracked by name in the checker: exactly one
  move per binding (`E_LINEAR` on second use, shadowing before
  use, unused values at function end including parameters, and
  uses inside loops; `let mut` reassignment revives the
  obligation). Observational borrows (`clone`, `len`, `to_str`,
  `print`, `==`/`!=` on direct variables) do not count as moves.
  Lexical by-name counting only (no flow analysis, no borrow
  regions, closures captures count textually); linearity applies
  to variables typed directly with the linear type. Contracts
  carry `linear` per type; goldens regenerated.
- Minimal unsafe/FFI slice: `extern def name(params) -> ret`
  declares a C function using the Pia `PValue` ABI (symbol is the
  function name or `#[extern(symbol)]`; no body, no type params).
  Extern calls are only allowed directly inside
  `with unsafe: Unsafe:` blocks (`E_UNSAFE` otherwise, including
  first-class references); extern caps/effects default to
  `unsafe`. Opaque types serve as unforgeable handles whose values
  come only from extern returns. Contracts carry a per-function
  `extern` field and the loader reconstructs declarations, so the
  boundary crosses `.piai`. Contract goldens regenerated.
- Generic trait impls and specialization: `impl[T] Trait[args] for
  Target[T]:` binds impl type parameters explicitly (unbound names
  remain unknown-type errors; impl parameters are unconstrained).
  Overlapping generic/concrete impls coexist; dispatch selects the
  most specific matching impl (fewest distinct bound params, then
  occurrences, then most concrete structure) for direct calls,
  constraint satisfaction, associated types, and dictionary
  construction (competing dispatch groups carry a dictionary keyed
  by the selected impl target). Equally specific matches fail with
  `E_TRAIT_IMPL_AMBIGUOUS`; alpha-equivalent generic impls are
  duplicates (`E_TRAIT_IMPL_DUPLICATE`); supertrait requirements for
  generic impls use pattern coverage. Contracts render impl
  `type_params` and reconstruct generic impls across `.piai`.
- Mutable closure parameters: `fn(mut n: T)` declares assignable
  parameters (optional defaults allowed), including in recursive
  `let rec` and generic `fn[T]` closures; captured mutable params
  stay assignable from inner closures through the shared cell.
  Plain parameters remain immutable (`E_MUTABILITY`), assignment
  types are checked, and top-level `def` parameters are unaffected.
- Native `map`/`set`/`array` collection types: `map[K, V]`, `set[T]`,
  `array[T]` as built-in named types with literals (`{"k": v}`/`{}`,
  `set[a, b]`/`set[]`, `array[1, 2]`/`array[]`), insertion-ordered
  dedup (map last-wins, set first-wins), and basic operations —
  `len`, indexing (array by int, map by key with runtime failure on
  missing keys; sets are not indexable), index assignment on
  `let mut` (map replaces existing keys only), `in` (key presence for
  maps), `for` iteration (keys for maps), `+` (array concat, set
  union, map merge right-wins), order-insensitive `==` for set/map,
  and rendering (`{k: v}`, `{a, b}`, `[1, 2]`). Map/set keys and
  elements must satisfy `Eq`. Runtime representation is a named
  `P_LIST` with (key, value) tuple pairs for maps. Patterns and
  contract defaults do not cover the new literals yet.
- Constraints on record/enum type parameters: `record Box[T] where
  T: Show:` and `enum Maybe[T: Show + Eq]:` (bracket and `where`
  forms, comma-separated clauses, `+` chaining, constraint arguments
  with arity checking, user traits via import aliases). Validated in
  a post-trait-registration pass (`E_TYPE_CONSTRAINT`/`E_TYPE_ARITY`)
  and enforced at direct constructor calls (concrete arguments and
  propagation through generic callers; still-undetermined fresh
  arguments defer to surrounding unification, e.g. annotation-fixed
  payload-free cases), for field/payload instantiations at the type
  definition, and in generic function signatures. Contracts render
  per-type `type_param_constraints`; the loader reconstructs them so
  enforcement crosses `.piai` boundaries. Opaque/alias/exception
  types remain unconstrained; goldens regenerated for the new
  contract field.
- Derive codegen: `#[derive(show)]` on records/enums now emits
  per-type `pia_show_<type>` render functions used by the concrete
  `Show` dispatch entries (nested derived fields recurse; output
  format matches the runtime renderer). `derive(show)` on
  `#[data(secret)]` types, types with secret-typed fields, or opaque
  types is rejected (`E_DERIVE_SECRET`/`E_DERIVE`); `derive(eq)`
  rejects function/`exn` field types. Contracts render the `derive`
  payload per type and the loader reconstructs it. Contract goldens
  regenerated for the new field.
- List comprehensions: `[expr for item in xs if cond]` (single
  variable, optional filter) desugar in the parser to an
  immediately-invoked closure accumulating into a synthetic mutable
  list, so checking, MIR and codegen are unchanged. Collections are
  parsed at or-level (parenthesize conditional collections).
- Constraint `+` chaining: `[T: Ordered + Eq]` and
  `where T: Show + Ordered` parse as sugar for repeated constraints
  in both bracket and `where` forms (including trait-method and
  closure type parameters), expanding into the existing constraint
  lists so propagation, dictionaries and contracts are unchanged.
- Local lockfile (`pion` phase 1): projects are discovered by walking
  up from the source file to `pia.toml`. Path dependencies resolve
  under their declared roots; `pia.lock` (JSON) pins sha256 tree
  checksums verified on every check/build (`E_LOCK` on missing lock,
  stale/mismatched entries, or tampered trees). Permission grants in
  `pia.toml` are enforced at verb level against inferred dependency
  capabilities (`E_LOCK_CAP_NOT_GRANTED`). New `pia pion
  init|lock|install|verify [directory]` commands (single binary for
  now). Registry/git sources remain unsupported with a clear error.
- Typed loader stages: `loader.ml` now runs lex/parse, read/parse,
  contract loading, dependency collection (hard errors short-circuit
  as typed errors; per-dependency parse/contract errors still
  accumulate and surface together) and module checking as
  `stage_result`-returning stages composed with `bind_stage`. The
  driver consumes `check_source_stage` directly and attaches the root
  span to spanless diagnostics at the boundary (unchanged output).
  `Loader.check_source` remains as a raising compatibility wrapper.
- Generic closures: `fn[T](...)` and `fn[T: Show](...)` (bracket and
  `where` forms) with a dedicated `TFunGeneric` type. Closure bodies
  check in their own scheme (type parameters, canonicalized
  constraints, enclosing parameters still visible); calls freshen
  per call, check constraints against inferred types, and append
  dictionary arguments (converted closures gain dictionary parameters
  after their declared ones). Partial application of constrained
  generic closures is rejected (`E_TYPE_ARITY`); unconstrained
  partials instantiate the remainder monomorphically. Checked-kind
  dictionary keys are also collected from indirect calls to generic
  closures.
- Constraints on generic trait method type parameters: trait methods
  may declare `[U: Ordered]` (bracket and `where` forms); impl
  constraints must match the trait method's after substitution.
  Call sites check inferred types against the constraints (with
  supertrait propagation), append dictionary arguments for method
  constraints, and dispatch stubs forward them to the erased generic
  impl functions; checked-kind dictionary keys are also collected
  from trait dispatch call sites. Constraint arguments mentioning
  `Self`/trait type parameters are rejected at trait registration.
- Generic associated types (GATs): traits may declare `type Item[U]`,
  impls provide `type Item[U] = list[U]` (parameter names must match
  the trait's), and projections `Self::Item[U]`/`X::Item[U]` resolve
  as named applications expanded through the impl's associated types
  at impl validation and trait-method calls; GAT defaults substitute
  per-associated-type parameter environments. Contracts render assoc
  `params` for traits and impls and the loader reconstructs them
  (GAT-aware rendered substitution). Also fixed: rendered projections
  in contract signatures parse as type projections with arguments.
- Generic trait methods: trait methods may declare type parameters
  (`def convert[U](value: Self, src: U) -> U`); impls must match them
  by name, calls infer fresh per-call type variables (no cross-call
  linking), and dispatch forwards to the erased generic impl function
  for each instantiation. Method type parameters cannot carry
  constraints yet. Contracts render method `type_params` and the
  loader reconstructs them (including on synthesized impl methods and
  defaults).
- Associated type defaults: traits may declare `type Item = ...`
  (resolved in the trait environment, including `Self` and trait
  parameters); impls omitting the associated type synthesize it from
  the default substituted with target/trait args/provided associated
  types. Contracts render `associated_types:[{name,default}]` and the
  loader reconstructs defaults (legacy string entries still accepted).
  Also fixed the contract loader: projections (`X::Item`) in rendered
  signatures now parse as type projections, and arg'd constraints now
  also populate the simple constraint list (mirroring the parser), so
  contract-only generic functions with projection types register.
- Trait method defaults: trait methods may carry a default body
  (`def m(value: Self) -> T:` + indented block). An impl omitting the
  method synthesizes it from the default with `Self`, trait type
  parameters and `Self::Assoc` type expressions substituted, checked
  as the generated impl function in the impl's module context (so
  defaults can use operations valid for the concrete Self type).
  Contracts render `has_default_body`/`default_body` over the
  reconstructible statement subset and the loader reconstructs them;
  unencodable bodies fall back to required.
- Trait coherence: trait names in `impl` blocks, `where` constraints
  and supertrait references now resolve through import aliases, so
  implementations of imported traits register under the defining
  module's trait key. Duplicate implementations (same trait, target
  and rendered trait type arguments) are rejected globally with
  `E_TRAIT_IMPL_DUPLICATE` — across modules and against
  contract-loaded synthetic impls — instead of failing as unknown
  traits or colliding at link time. No orphan rule (exact-duplicate
  coherence only; impl targets/trait args are concrete by construction).
- Supertraits: `trait Sub[T] extends Super[T]:` declarations (multiple
  supertraits allowed) resolve in a second registration pass with
  cycle detection (`E_TRAIT_SUPERTRAIT_CYCLE`), unknown-supertrait and
  arity checks. Constraint propagation follows the supertrait graph
  (`where X: Sub` satisfies `Super` requirements, including inferred
  type arguments), dictionary requirements expand transitively over
  supertraits (and dispatch generation now consumes expanded
  requirements, not just declared constraints), and implementing a
  subtrait requires matching supertrait implementations for the same
  target (`E_TRAIT_IMPL_MISSING_SUPERTRAIT`). Contracts render
  `supertraits:[{name,type_args}]` and the loader reconstructs them.
  Checked kinds cannot be supertraits.
- Full pattern exhaustiveness (Maranget usefulness over the pattern
  matrix): exhaustiveness is now "wildcard not useful" and redundant
  cases are proven against the union of earlier unguarded cases, so
  `true`+`false` covers a later `_`, `Some(true)`+`Some(false)` covers
  `Some(_)`, and nested payload unions warn. Scalar matches without a
  wildcard (`int`/`str` literals only) and incomplete tuple
  combinations are now `E_MATCH_NON_EXHAUSTIVE` instead of being
  silently accepted; nested or-patterns are expanded in the matrix.
  `vector_exhaustive` keeps its signature on top of the same algorithm.
- Source maps: `pia build` now writes a sidecar `<name>.exe.c.map.json`
  next to the generated C, mapping generated lines to origin spans
  (`{generated_line, file, line, column, end_line, end_column}`,
  sorted by generated line). The emitter tracks output/auxiliary line
  counts (including closure-body segments emitted through a temporary
  buffer) and MIR statement emission records statement spans
  (let/assign/return/if/while/for/with); generated C itself is
  unchanged (goldens untouched). `pia clean` and `scripts/verify.sh`
  remove the new artifact. Granularity is statement-level: MIR
  expressions carry no spans, and statements eliminated by
  optimization have no entry.
- Separate-compilation step: new instantiations of unconstrained
  generic functions from `.piai` contract modules now link. The
  importer emits weak thunk definitions for those clones delegating
  to the type-erased original defined in the linked object (the same
  erased-original path indirect calls already use), instead of an
  undefined-reference link error; constrained generics are unaffected
  (dictionary dispatch, no clones). `pia build dep.pia --object` +
  contract-only importer calling `identity("x")` when the dependency
  only instantiated `identity(1)` now builds and runs (new
  `test_piai_generic_linking`).
- Typed-pipeline step: the compiler driver is now three typed stages
  (`check_stage`, `contract_stage`/`root_module_stage`,
  `compile_stage`) returning `stage_result` and composed with
  `bind_stage`/`map_stage`; exceptions from the checker internals are
  converted to diagnostic lists at the single `stage` boundary, and
  the contract stage's internal `E_INTERNAL` failure is a typed
  `Error` instead of an escaping raise. Public driver/Pia signatures
  and diagnostics are unchanged (goldens untouched).
- Backend-context step: central MIR expression and closure emission
  (`gen_mir_expression`, `gen_mir_binary`, `gen_closure`,
  `emit_converted_closure`) moved out of `cgen.ml` into the new service
  functor `Cgen_expressions.Make`, with call emission, match/try/block
  emission and literal rendering injected through the `S` module type
  as direct delegates to the sibling functors; the
  `gen_mir_expression` service cell now installs
  `Expressions.gen_mir_expression`, and the Hir-to-MIR pipeline entry
  `gen_expression` remains in `cgen.ml` as a thin wrapper. Behavior and
  generated C unchanged (goldens untouched); `cgen.ml` shrinks from
  752 to 506 lines, leaving only functor instantiations, checked-kind/
  trait dispatch emitters, the driver instantiation and the build
  driver glue.
- Backend-context step: MIR match/try/block/statement emission
  (`prepare_mir_cases`, `gen_mir_match_cases`, `gen_match`,
  `gen_match_ast`, `gen_try_finally_mir`, finalizer helpers,
  `finish_mir_block`, block-value emitters, `emit_mir_statement`)
  moved out of `cgen.ml` into the new service functor
  `Cgen_statements.Make`, with general MIR expression emission
  (service cell) and pattern emission (direct delegate) injected
  through the `S` module type. The driver delegate for block values
  now resolves to `Statements.emit_block_value_hir`. Behavior and
  generated C unchanged (goldens untouched); `cgen.ml` shrinks from
  1060 to 752 lines.
- Backend-context step: MIR call emission (`gen_mir_named_call`,
  `gen_mir_call`, `gen_mir_indirect_call`, `emit_named_call_result`,
  `render_dictionary_from_key`) moved out of `cgen.ml` into the new
  service functor `Cgen_calls.Make`, with general MIR expression
  emission and literal rendering injected through the `S` module type
  (service cell in `cgen.ml`, as for the checker functors). Behavior
  and generated C unchanged (goldens untouched); `cgen.ml` shrinks
  from 1373 to 1060 lines.
- Backend-context step: a single `Cgen_context.t` record (emitter,
  registry, current module) is now threaded through the C99 generation
  cluster (`gen_mir_expression` and family, match/try emission, block
  and statement emission) instead of three loose arguments, and the
  per-function/per-module/whole-program driver (`emit_function_named`
  through `generate`) moved out of `cgen.ml` into the new service
  functor `Cgen_driver.Make` with block/expression generation and the
  dispatch emitters injected through the `S` module type;
  `let generate = Driver.generate` preserves the public entry point.
  Behavior and generated C unchanged (goldens untouched); `cgen.ml`
  shrinks from 1577 to 1373 lines.
- Inference-context step: the statements cluster (`check_statement`,
  `check_block`, `check_match`, `check_variable`, builtin values)
  moved out of `check.ml` into the new service functor
  `Check_statements.Make`, with the recursive expression checker and
  sibling-functor services (constructor checking, function
  instantiation, recursive closures, field checking) injected through
  the `S` module type and delegated directly to the already-instantiated
  sibling functors in `check.ml`; `check_block` is re-exported from
  `check.ml` for the closures service cell and external callers.
  Behavior and generated C unchanged (goldens untouched); `check.ml`
  shrinks from 859 to 348 lines, leaving only the expression dispatch
  (`check_expression_raw`), checked-kind dispatch helpers, service
  cells and functor instantiations.
- Inference-context step: the constructors cluster (`check_constructor`
  and family: record/enum/exception constructors, named/mixed payloads,
  constructor values, module constructor/field targets) moved out of
  `check.ml` into the new service functor `Check_constructors.Make`,
  with the recursive expression checker injected through the `S`
  module type (service cell in `check.ml`) and arity counting delegated
  to the sibling `Check_calls` functor. The `check_constructor`
  service cell used by `Check_calls` now installs
  `Constructors.check_constructor`. Behavior and generated C unchanged
  (goldens untouched); `check.ml` shrinks from 1323 to 859 lines.
- Inference-context step: the closures cluster (`check_closure`,
  `check_recursive_closure`, `check_closure_defaults`) moved out of
  `check.ml` into the new service functor `Check_closures.Make`, with
  the recursive expression checker and block checker injected through
  the `S` module type (service cells in `check.ml`, as for operators
  and calls). Behavior and generated C unchanged (goldens untouched);
  `check.ml` shrinks from 1491 to 1323 lines.
- Inference-context step: the calls cluster (direct/indirect/trait-method/
  builtin call checking and argument checking: `check_call` and family,
  `check_builtin_call` family, trait type-argument helpers) moved out of
  `check.ml` into the new service functor `Check_calls.Make`, with the
  recursive expression checker, checked-kind dispatch and constructor
  checking injected through the `S` module type (service cells in
  `check.ml`, as for operators). Behavior and generated C unchanged
  (goldens untouched); `check.ml` shrinks from 2727 to 1491 lines.
- Inference-context step: the operators cluster (`check_binary`,
  `check_unary`, `check_index`, `check_field`) moved out of `check.ml`
  into the new service functor `Check_operators.Make` (modelled on
  `Check_patterns.Make`): the recursive expression checker and
  checked-kind dispatch are injected through the `S` module type and
  installed via service cells in `check.ml`, breaking the mutual
  recursion without duplicating context plumbing. `Check_context`
  gains the `vars` environment type used by the service signature.
  Behavior and generated C unchanged (goldens untouched); `check.ml`
  shrinks from 2949 to 2727 lines.
- Inference-context step: a single `Check_context.t` record (module,
  enclosing function, aliases, registry) is now threaded through the
  whole checker core (`check_expression_raw` and its mutually recursive
  helpers) instead of four loose arguments, with scope variables kept
  separate. Closure checking derives sub-contexts via
  `Check_context.with_function_info`; external entry points
  (`check_function`, `check_values`, record-field default checking)
  build the context once via `Check_context.create`. Behavior and
  generated C unchanged (goldens untouched) — this is the seam that
  later splits the recursive core into service-functor modules.
- Identity-table retirement: the synthetic pass now builds typed `Hir`
  structurally (`Check_synthetic.typed_expression`/`typed_statements`
  return `(ty * Hir.expression)` / `(ty * Hir.statement list)` with the
  derived type on every node) and the two production lowering sites
  (`checked_function_body_hir`, `checked_value_hir`) consume it after
  checking, when all checker links are final. `Hir.lower` no longer
  reads the identity table (unchecked lowering carries `type_ = None`;
  `lower_with_type` unchanged), the checker no longer records into the
  table during checking, and the table API (`begin/record/expression_type/
  clear_expression_types`, frames, loader hook) is removed from
  `Check_types`. List/tuple node types resolve fresh expected components
  against filled children so nested generic instantiations keep concrete
  monomorphization keys. Generated C unchanged.
- Identity-table step: the synthetic-fill pass no longer reads the
  expression-type table at all. `Call`/`CallIndirect` results derive from
  a structurally instantiated callee type (locals, scheme-instantiated
  registered generics, builtins, constructors, closure callees filled
  before finalizing) unified with filled argument types linking only
  fresh variables; `Closure` types derive from declared annotations
  resolved in the enclosing type-parameter environment (now threaded
  through the fill) and from the filled body value; `Match`/`Try`/
  `TryFinally` results derive from filled case/block value types flowing
  through a shared result variable (the last `Expr` statement of a block
  is filled with the block's expected value type); `Raise` records the
  expected type. Variables are threaded through fill statements
  (`Let` bindings, loop variables, case pattern variables via
  `Patterns.check_pattern`), mirroring checker scoping. Generated C
  unchanged.
- Identity-table step: `Field` expressions now resolve their field type
  from the filled record type (substituting generic record parameters) and
  `Constructor`/`ConstructorValue` nodes derive their constructor type via
  `synthetic_constructor_type` without top-level `expression_type` lookups.
- Identity-table step: binary arithmetic, unary negation, `Conditional`
  and `Index` expressions now derive their types in the synthetic-fill pass
  from already-filled children (operand/branch/collection types) instead of
  a top-level `expression_type` lookup, recording the derived type on the
  node.
- Identity-table step: the synthetic-fill call arm no longer reads
  `Check_types.expression_type` for generic or indirect callees; their
  expected function type is reconstructed from the already-filled argument
  types and the checked call result type. The only remaining
  `expression_type` read inside `check_synthetic` is the generic top-level
  lookup for constructs without structural derivation.
- Identity-table step: call arguments in the synthetic-fill pass now get
  their types from the already-filled child expressions instead of
  `Check_types.expression_type` lookups; the callee fallback only reads the
  table for generic/indirect callees.
- Identity-table step: `fill_synthetic_types` now returns the filled node
  type; `List`/`Tuple` node types derive from their already-filled children
  (recording the derived type) instead of an `expression_type` table read.
- Identity-table step: deterministic constructs (f-strings always `str`,
  comparisons/logic/membership always `bool`, `not` always `bool`) join
  literals in bypassing the identity-table lookup in the synthetic-fill
  pass, including as call arguments.
- Identity-table step: the synthetic-fill pass now threads the checker
  variable environment (`vars`) through expression positions, deriving
  plain-variable types locals-first (matching checker resolution) and
  registry types otherwise — no identity-table read for plain variables
  outside nested binders/statements (which keep the recorded fallback).
- Identity-table step: qualified variables (`mod::name`, which locals
  cannot shadow) now derive their types from the registry in the
  synthetic-fill pass instead of an `expression_type` lookup (function
  results converted back to the plain `TFun` shape the checker records).
- Identity-table step: in call position, non-generic callee types in the
  synthetic-fill pass now come from the registry
  (`synthetic_variable_type`) instead of an `expression_type` lookup;
  generic instantiations and indirect locals keep the recorded fallback.
- Identity-table step: the synthetic-fill pass no longer reads the
  expression-type table for literals (types come from
  `Check_types.literal_type`, including literal call arguments); remaining
  table reads are the generic `Hir.lower` attach and non-literal synthetic
  synthesis. Generated C unchanged.
- Typed-IR/table step: function bodies are lowered to typed `Hir` in the
  checker (`checked_function_body_hir`) and emitted via
  `emit_block_value_hir` without `Hir.lower`; mono inline-candidate
  collection consumes the same typed fields, and the dead Ast entry points
  (`gen_expression_ast`, `prepare_block_mir`, Ast `emit_block_value`) are
  removed — no `Hir.lower` remains in the C backends. Generated C unchanged.
- Typed-IR/table step: module values are lowered to typed `Hir` in the
  checker (`checked_value_hir`) so codegen module initialization no longer
  re-consults the identity table via `Hir.lower`; `Hir.to_ast` no longer
  registers types into the table (Ast stripping is structural only now);
  the dead Ast `gen_match_cases` emission function is removed. Generated C
  unchanged.
- Codegen MIR emission (Ast statement emitter retired): `Phi` joins emit
  directly (read of the target cell), closure bodies finish through the MIR
  block pipeline (`finish_mir_block`) without an Ast roundtrip, and the Ast
  `emit_statement_ast`/`emit_block_ast`, `gen_binary`, `gen_call`,
  `gen_named_call` and `gen_indirect_call` functions are deleted — no
  `Hir.to_ast` remains in the C backend. Generated C unchanged.
- Codegen MIR emission: direct MIR arm for `TryFinally`
  (`gen_try_finally_mir` mirrors the Ast functor over MIR statements;
  `finalizer_scope` now carries `mir_statement list` everywhere, the Ast
  `gen_try_finally` wrapper and `emit_processed_expression` terminal are
  retired, and `gen_mir_expression` is exhaustive over MIR nodes with no
  conversion fallback). Generated C unchanged.
- Codegen MIR emission: direct MIR arms for `Match`, `Try`, `FString` and
  `Closure` in `gen_mir_expression` (match/try cases reuse the extracted
  `prepare_mir_cases` preparation and `MakeMirGuard` emission); the
  conversion fallback now remains only for `TryFinally` subtrees.
  Generated C unchanged.
- Codegen MIR emission: direct MIR arms for `Call`, `CallIndirect` and
  `Conditional` in `gen_mir_expression` (`gen_mir_call`/
  `gen_mir_named_call`/`gen_mir_indirect_call` sharing
  `emit_named_call_result` and `render_dictionary_from_key` with the Ast
  emission paths); conversion fallback remains only for
  Closure/Match/Try/FString subtrees. Generated C unchanged.
- Codegen MIR emission (general paths): `gen_expression` now ends in
  `gen_mir_expression` over MIR nodes (complex subtrees fall back through
  conversion to the Ast terminal `emit_processed_expression` without
  re-running the pipeline), and `emit_block_value` emits block scans
  directly from MIR statements via `emit_mir_block_value`. Generated C is
  unchanged except SSA temp names losing one redundant prefix pass in the
  `matching`/`nested_modules` goldens.
- Codegen MIR emission: `gen_match` case bodies go through the full MIR
  block pipeline (optimize/rewrite/ssa/dce/erase) at preparation time and
  are emitted by `emit_mir_statement`/`emit_mir_block_value` directly from
  `Mir_types.mir_statement` (per-statement conversion fallback only for
  SSA `Phi` joins), replacing the `to_ast_case` conversion; generated C
  unchanged.
- Codegen MIR emission: `gen_match` case guards now go through the full
  MIR pipeline at preparation time and are emitted by `gen_mir_expression`
  via the new `Cgen_match.MakeMirGuard` functor (`mir_guard_case`), instead
  of being re-pipelined at emission from Ast guards; generated C unchanged.
- Codegen MIR emission: `gen_match` scrutinees are now emitted by
  `gen_mir_expression` directly from `Mir_types.mir_expression` nodes
  (literal/variable/constructor/list/tuple/field/binary/unary/index/raise,
  with conversion fallback only for complex subtrees) instead of
  round-tripping through Hir and Ast; generated C is unchanged.
- Codegen pipeline: `gen_expression` no longer runs the MIR pipeline twice
  (the tail now emits via `emit_processed_expression`), and `gen_match`
  emits its scrutinee from the already-processed typed Hir node instead of
  round-tripping Hir -> Ast -> Hir through a second pipeline
  (`GEN_MATCH_S` now takes `Hir.expression`). Generated C is unchanged.

### Fixed

- `std_string.lines` drops the trailing empty segment after a final newline
  (and strips CR), matching splitlines semantics; previously returned a
  trailing empty element. Exposed by making bare `assert` in stdlib tests
  actually assert.
- `case` spans in the parser now point at the `case` keyword (were captured
  after the body, pointing at the following case).
- Annotated empty list in a generic body (`let mut xs: list[T] = []`) no
  longer falsely reports the type parameter as constrained in the body.
- Generated `main(argv: list[str])` referenced the static `pia_xmalloc`;
  the allocator helpers are now exported from the runtime header.

- Repository hygiene: `LICENSE` (MIT), `CONTRIBUTING.md`, `SECURITY.md`,
  `.editorconfig`, and a `license` field in `pia.opam`.
- Regression test (`test_backend_cli`): the generated C for a minimal
  program and `runtime/pia_runtime.c` must compile with
  `-std=c99 -Wall -Wextra -Werror`.
- `scripts/verify.sh` now also strict-compiles the runtime and every
  example's generated C; CI gained `permissions`, PR concurrency
  cancellation, and a strict-C step (and dropped the duplicate golden run).

### Fixed (docs)

- `README.md` and `docs/COMPILER.md` no longer describe the removed
  `Reserved`/`Phase`/`Pipeline` modules as existing (see ADR 0001).
- `.gitignore` now covers generated C/build-log artifacts
  (`*.exe.c`, `*.build.log`) that `pia build` writes next to sources.

## [0.1.0] - 2026-12-15

Initial checked profile: lexer/parser/typechecker with modules closed by
default (`#[expose]`), capabilities/effects/trust/data checks where
declared, `.piai` contracts, C99 backend + runtime, stdlib in Pia source,
CLI (`check`/`contract`/`build`/`run`/`test`/`fmt`/`doc`/`new`/`clean`/
`explain`/`repl`/`watch`/`version`/`help`), golden tests, and the
incremental restructure recorded in ADR 0001 / `docs/ROADMAP.md`.
See `docs/PROFILE.md` for exactly what is verified today.
