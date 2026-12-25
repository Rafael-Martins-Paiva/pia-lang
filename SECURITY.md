# Security Policy

## Reporting a vulnerability

Please report suspected vulnerabilities privately to the maintainers —
preferably through GitHub's private vulnerability reporting for this
repository (the "Report a vulnerability" button under **Security**).
If private reporting is not available, open a regular issue **without**
exploit details and ask to be contacted privately.

Please include: the affected component (lexer/parser/checker, C backend,
`runtime/pia_runtime*.c`, or CLI), a minimal Pia source or C input that
reproduces the problem, the observed behavior, and the compiler version
(`pia version`).

## Scope: what the checked profile actually guarantees

The authoritative description is [`docs/PROFILE.md`](docs/PROFILE.md);
this file is the short version. Pia verifies, at compile time:

- **Module exposure.** Nothing crosses a module boundary without an
  explicit `#[expose(...)]`; `--release` rejects `unseal`,
  `legacy`/`dev_only` confirmations, and `expose(all)`.
- **Capabilities, effects, privileges** (`#[cap]`, `#[effect]`,
  `#[privileges(...)]`): transitive inference over gated primitives,
  subset checks against module ceilings and caller/`with` grants.
  Verification is active where an envelope is declared — and
  unconditionally in **strict mode** (`--strict`, `--release`, or
  `[policy] strict = true` in `pia.toml`), where an exposed function
  with non-empty inferred caps/effects/privileges must declare an
  envelope (`E_STRICT_UNDECLARED`).
- **Trust clauses** structurally (`signed`, `hash`, `require signed`,
  roots, allowlists, revocation) — `hash` pins are additionally
  verified against the module source (hashed over a normalized form
  in which the pin literal itself is zeroed, so a pin can be embedded
  in the module it pins; mismatch is `E_TRUST_HASH_MISMATCH`), and
  **Ed25519 provenance signatures
  on `.piai` contracts** against configured trust roots
  (`pia contract --sign-key`, `--trust-root`, revocation lists).
  Unsigned contracts are accepted only when no roots are configured
  and strict mode is off.
- **Information flow (subset).** Typed labels
  `Secret[T]`/`Untrusted[T]`/`TenantScoped[T]`/`Trusted[T]` propagate
  through operators, containers, calls and labelled branches;
  `print` rejects secret data, `secure_log` is the authorised sink,
  opaque sink types (`SafeHtml`, `TrustedSqlString`, `ShellCommand`,
  `UrlTrusted`, `FilePathSafe`) can only be built by gated stdlib
  constructors. `FilePathSafe` consumers open through an
  fd-confined, component-wise `O_NOFOLLOW` walk (each ancestor
  pinned by fd, final component opened `O_NOFOLLOW`), so a symlink
  swapped in after confinement — including the final component —
  fails closed instead of escaping the root (a directory replaced
  by a different real directory via rename remains a residual).
  The public diagnostic sinks `eprint` and `panic`
  (and the `assert` failure message) reject attribute-secret flows
  the same way, as do the export sinks — filesystem writes/appends,
  TCP/TLS/UDP sends, HTTP/HTTPS requests, process command builders
  and SQL prepare/execute — unless the value is explicitly
  declassified first. This is not a complete IFC proof (see PROFILE
  limits).
- **Network trust boundaries.** There is no unauthenticated TLS
  client in the stdlib: `tls_connect` was removed (only
  `tls_connect_verified`, with system-CA chain + hostname checks,
  remains — at the Pia wrapper, checker primitive, codegen and C
  runtime levels alike). Trusted URLs (`http_get_trusted`) connect
  through `tcp_connect_public`, which refuses resolved addresses
  that are not globally routable (loopback/private/link-local/
  documentation ranges), closing DNS-rebinding escapes from hostname
  allowlists; `trust_url` also rejects numeric IP forms
  (`2130706433`, hex/octal, `::ffff:`-mapped) for non-public
  addresses. The HTTP server bounds header blocks (1 MiB) and
  request bodies (64 MiB, including declared `Content-Length`).
- **Package integrity (phase 1).** With a `pia.toml` project,
  `pia.lock` pins sha256 tree checksums of path dependencies and is
  verified on every `check`/`build`/`run`; dependency grants in
  `pia.toml` are validated against inferred caps/privileges.
  Manifest dependency names/git URLs/revs are validated at load time
  before any git/curl invocation (no leading-dash options, no
  `ext::` transports — also enforced via `GIT_ALLOW_PROTOCOL`), git
  transports are allowlisted, and HTTP registries are refused in
  favour of HTTPS-only fetching with protocol/certificate checks and
  a download size cap. The C runtime and stdlib are never searched
  in the working directory: a cloned project's `runtime/` or
  `stdlib/` directory cannot substitute the compiler TCB.
  Registry/git sources, vendoring and transitive resolution are
  later phases (`docs/PACKAGES.md`).
- **Memory safety of checked code.** No exposed raw pointers, checked
  allocation/bounds/integer arithmetic, a conservative mark-sweep
  GC reclaiming unreachable allocations during execution, and a
  per-thread stack bound (`pia_stack_check` at every generated
  function entry, limit derived from the real main/worker stack
  bounds) that turns unbounded call recursion into a clean runtime
  failure instead of a stack-overflow segfault (tail calls reuse
  their frame and are unaffected). Generated
  C and the runtime compile warning-free under
  `cc -std=c99 -Wall -Wextra -Werror -pedantic` (CI gate), and builds
  are reproducible: identical sources in different directories
  produce identical generated C and executables (pinned by
  `scripts/verify.sh`). Spawned thunks may not capture mutable
  cells (`let mut` locals or `&mut` references actually referenced
  in the thunk body) — rejected as `E_SPAWN_SHARED_MUT` — unless the
  module opts in with `#[policy(allow_spawn_shared_mut)]` for the
  join-synchronized signaling pattern.

## Explicit non-goals / not yet provided

- **Runtime capability grants (host-configured).** Compile-time
  privilege bounds over dynamic values (path strings, sizes) remain
  declared obligations: declared bounds propagate transitively
  through callees and statically known literals are checked (with
  paths normalized lexically before scope matching), but the size
  or value of a dynamic argument is not proven. Separately, when
  the host process sets a non-empty `PIA_GRANTS` environment
  variable, the gated runtime primitives enforce those grants
  directly (filesystem by path, env by name, connects by host,
  process execution by program, SQL by database path) and deny
  anything not granted; path scopes are lexically normalized
  (`.`/`..` resolved) before matching on both the grant and the
  request side, so `data/*` cannot be escaped via `data/../secret`;
  SQL statements additionally run under a SQLite authorizer that
  denies `ATTACH`/`DETACH`/`PRAGMA`/`load_extension`, keeping them
  inside the granted database; unset or empty, no runtime enforcement
  applies. Malformed privilege entries in `.piai` contracts reject
  the contract fail-closed.
- **Full ownership/borrow proving.** Only minimal `#[linear]`
  move-once tracking, lexical borrow regions and typed lifetimes are
  implemented (see `docs/PROFILE.md`); there is no ref-to-field, no
  exclusivity proof between live references, and no raw pointer type.
- **Algebraic effect handlers / effect rows in function types.**
  Effects are declarative labels, not handlers.
- **Key rotation** beyond revocation lists, remote origin checks,
  `require hash` of external packages, and a signed/attested final
  binary (the C compiler and runtime sources are part of the TCB).
- **No formal proof.** No proof checker, fuzzing certification, or
  valgrind matrix is claimed; ASan/UBSan smoke tests run in CI.

Treat the generated C and runtime as part of the trusted computing
base: memory-safety or code-generation bugs there are security bugs.

## Supported versions

Only the latest release on the default branch is supported with
security fixes. `0.1.x` is pre-stable; expect breaking changes
between minors.
