# Security Policy

## Reporting a vulnerability

Please report suspected vulnerabilities privately to the maintainers —
preferably through GitHub's private vulnerability reporting for this
repository (the "Report a vulnerability" button under **Security**).
If private reporting is not available, open a regular issue **without**
exploit details and ask to be contacted privately.

Please include: the affected component (lexer/parser/checker, C backend,
`runtime/pia_runtime.c`, or CLI), a minimal Pia source or C input that
reproduces the problem, the observed behavior, and the compiler version
(`pia version`).

## Scope and expectations

Pia's checked profile (see `docs/PROFILE.md`) verifies module exposure,
capabilities/effects, and a subset of information-flow and trust clauses
**where declared**. In particular, it does **not** yet provide:

- cryptographic signature/hash verification at import time,
- runtime capability grants or ambient-capability enforcement,
- full `secret`/`trusted`/`untrusted`/`tenant` information-flow control,
- memory reclamation during execution (memory is reclaimed at process
  exit; checked code exposes no raw pointers).

Treat the generated C and runtime as part of the trusted computing base:
memory-safety or code-generation bugs there are security bugs. The CI
sanitizer job (ASan/UBSan over generated C + runtime) and the strict
`-Wall -Wextra -Werror` gate exist to keep that surface small.

## Supported versions

Only the latest release on the default branch is supported with security
fixes. `0.1.x` is pre-stable; expect breaking changes between minors.
