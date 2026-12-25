# Contributing to Pia

## Prerequisites

- OCaml 4.14+ and Dune 3+ (`opam switch create . 4.14` or your distro's
  packages); no other OCaml dependencies are required.
- A C99 compiler available as `cc` (override with the `CC` environment
  variable) — needed to build/run Pia programs and to run the test suite.

## Build, test, verify

```bash
dune build
dune test --force
./scripts/verify.sh   # build + tests + contract reproducibility + strict C99
```

`scripts/verify.sh` is the baseline gate: it must pass before requesting
review, and any change to generated C, contracts, or example output must
keep the goldens in `tests/golden/` in sync (outputs, generated C, and
`.piai` contracts for every example).

## How changes are organized

- Read `docs/PROFILE.md` before changing language semantics: it is the
  authority on what the checked profile verifies today. `docs/` also
  describes a broader target that is **not** implemented.
- Structural changes follow `docs/adr/` (start with ADR 0001) and
  `docs/ROADMAP.md`. No split-by-size of the recursive cores
  (`check.ml`, the `gen_*` cluster in `cgen.ml`) without a shared context.
- A new language feature needs, in one change: grammar, checker, backend,
  `.piai` contract rendering where applicable, `docs/PROFILE.md`, and
  positive + negative tests. See the checklist in `docs/ROADMAP.md`.
- Tests live in `tests/support/harness.ml`-based suites by theme
  (`test_core_types`, `test_language`, `test_generics`, `test_traits`,
  `test_constraints`, `test_functions`, `test_backend_cli`, plus the
  golden/HIR/MIR/stdlib suites). Prefer extending the suite that matches
  the subsystem over adding a new test binary.
- Add an entry to the `Unreleased` section of `CHANGELOG.md`.

## Style

- Every language is formatted by its tool and gated by
  `scripts/check_fmt.sh` (also in `scripts/verify.sh` and CI); see
  [`docs/STYLE.md`](docs/STYLE.md) for the per-language conventions
  and fix commands. OCaml uses ocamlformat (`.ocamlformat`, profile
  `conventional`, version pinned there — `opam install
  ocamlformat.0.26.1`); run `dune fmt` or `ocamlformat -i <file>`.
- Comments explain **why**, never **what**; keep them concise.
- Pia sources: readable names, small functions, immutable `let` unless
  `mut` is required, explicit `#[expose]`, no `print(secret)`.
- Generated C and the runtime must stay clean under
  `cc -std=c99 -Wall -Wextra -Werror -pedantic` (enforced by tests, CI,
  and `scripts/verify.sh`).
- Diagnostics use stable `E_...` codes with notes/hints; register new
  codes with `pia explain` coverage where an explanation exists.

## Pull requests

1. `dune build` and `dune test --force` green; `./scripts/verify.sh` green.
2. Goldens updated only when the change intentionally alters generated C,
   contracts, or example output — call that out in the description.
3. No generated artifacts committed (`*.exe`, `*.exe.c`, `*.build.log`
   are git-ignored; `pia clean` removes them from a project directory).
4. Docs updated in the same change when behavior or scope changes.

## License

By contributing, you agree that your contributions are licensed under the
MIT License (see `LICENSE`).
