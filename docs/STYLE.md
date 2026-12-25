# Pia style guide

The formatter is the law: nobody hand-debates layout, and no source
lands unformatted. One gate checks everything —

```bash
./scripts/check_fmt.sh   # OCaml + C + Pia + shell; also run by
                         # scripts/verify.sh and CI
```

Missing external tools are skipped locally with a warning; CI
installs all of them, so the gate is enforced on every push.

## Per language

| Sources | Tool | Config | Fix | Check |
| --- | --- | --- | --- | --- |
| OCaml `*.ml`, `*.mli` | ocamlformat 0.26.1 | `.ocamlformat` (profile `conventional`) | `ocamlformat -i <file>` or `dune fmt` | `ocamlformat --check <file>` |
| C `runtime/*.c`, `runtime/*.h` | clang-format | `.clang-format` | `clang-format -i runtime/*.c runtime/*.h` | `clang-format --dry-run --Werror <file>` |
| Pia `*.pia` | `pia fmt` | 4-space indent (`.editorconfig`) | `pia fmt --write <file>` | `pia fmt --check <file>` |
| Shell `scripts/*.sh` | shellcheck | — | fix the finding | `shellcheck scripts/*.sh` |

### OCaml (compiler, CLI, tests)

- Let ocamlformat break lines and align; never hand-format.
- `.mli` files state the contract of **public, stable** library
  surfaces (`compiler/pia.mli`, `compiler/driver.mli`). The `pia`
  library is `(wrapped true)`, so internal modules stay hidden
  behind it — do not add `.mli` files to executables (`bin/`,
  `tests/`, `bench/`) just to mirror every `.ml`.
- Small functions, descriptive `snake_case` names; modules in
  `PascalCase`. Comments explain *why*, never *what* (see the
  comment policy in `README.md`).

### C (runtime, C99)

- `.clang-format` encodes the conventions already used here:
  4-space indent, K&R braces, pointers attached to the name
  (`PiaBuf *buffer`), `case` bodies on the label line for short
  dispatches, 120-column limit, includes never reordered
  (keep the local-headers-first grouping).
- Short helpers may stay on one line; multi-statement bodies are
  exploded by the formatter — that is intended, not churn to revert.
- Everything must stay clean under
  `cc -std=c99 -Wall -Wextra -Werror -pedantic`. Public headers
  include only what their declarations need; bump
  `PIA_RUNTIME_ABI_VERSION` on any incompatible ABI change.
- Public functions carry the `pia_` prefix; file-local helpers are
  `static` with the same prefix.

### Pia sources (stdlib, examples, tools)

- `pia fmt` reindents to canonical depth (4 spaces); it does not
  wrap long lines, so break long lines yourself — e.g. one name
  per line in a long `#[expose(...)]`.
- Readable names; small functions; immutable `let` unless `mut`
  is required; explicit `#[expose]`; no `print(secret)` (see
  *Source style* in `README.md`).
- Comments are `--` (line) and `*- ... *-` (block), and explain
  *why*, never *what*.
- Reformatting a `.pia` file changes its contract hash. When that
  is intentional, refresh the affected goldens
  (`tests/golden/contracts/`, `stdlib/contracts/` via
  `scripts/check_stdlib.sh --update`) in the same change and say
  so in the description.

### Shell (`scripts/`)

- POSIX `sh`, `set -eu`, `cd "$(dirname "$0")/.."` header pattern.
- Shellcheck-clean. A `# shellcheck disable=...` comment is allowed
  only for a deliberate idiom (e.g. word splitting a file list whose
  names contain no spaces) and sits directly above the line.

## Cross-cutting

- **Names describe intent** in every language: OCaml/Pia
  `snake_case` functions, `PascalCase` types/modules; C `pia_*`
  functions, `Pia*` types. Abbreviations only where they are the
  established term (`hir`, `mir`, `ssa`, `dce`).
- **Small functions.** Prefer a named helper over a long inline
  block; if a reader needs a comment to follow the *logic*, extract
  a function instead of narrating.
- **Split by responsibility, not by size.** The recursive cores
  (`compiler/semantic/infer/check*.ml`, the `gen_*` cluster in
  `compiler/backends/c99/cgen.ml`) must not be split by line count
  alone — only along a shared-context boundary (see
  `CONTRIBUTING.md`). Known candidates for responsibility splits,
  in rough order: `bin/cli_lsp.ml`, `compiler/project.ml`,
  `compiler/semantic/effects/security_checks.ml`,
  `runtime/pia_runtime_values.c`. Each split lands as its own
  change with goldens untouched.
- **No generated artifacts in git**: `*.exe`, `*.exe.c`,
  `*.build.log` are ignored; `pia clean` removes them.
- **Goldens move only on purpose**: outputs, generated C, and
  `.piai` contracts change only when the change intentionally
  alters them — call that out in the PR.
- **Every change**: `dune build`, `./scripts/check_fmt.sh`, and
  `./scripts/verify.sh` green before review.
