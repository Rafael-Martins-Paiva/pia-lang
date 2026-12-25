#!/bin/sh
# Format gate: every checked-in source must match its formatter.
# See docs/STYLE.md for the conventions and the fix commands.
#
#   OCaml  (.ml/.mli)  ocamlformat, profile pinned in .ocamlformat
#   C      (runtime/)  clang-format, style pinned in .clang-format
#   Pia    (.pia)      pia fmt (built binary)
#   Shell  (scripts/)  shellcheck
#
# Missing external tools are skipped with a warning so a bare
# `dune build` checkout can still run the Pia check; CI installs
# all of them, so the gate is enforced there.
set -eu

cd "$(dirname "$0")/.."

failed=0

report() {
    echo "check_fmt: $1" >&2
    failed=1
}

# OCaml -------------------------------------------------------------------
if command -v ocamlformat >/dev/null 2>&1; then
    # shellcheck disable=SC2044
    ocaml_files=$(find compiler bin tests bench \( -name '*.ml' -o -name '*.mli' \) | sort)
    # Filenames in this repository contain no spaces.
    # shellcheck disable=SC2086
    for f in $ocaml_files; do
        ocamlformat --check "$f" >/dev/null 2>&1 ||
            report "OCaml not formatted: $f"
    done
else
    echo "check_fmt: ocamlformat not found, skipping OCaml check" >&2
    echo "check_fmt: install with: opam install ocamlformat.0.26.1" >&2
fi

# C runtime ---------------------------------------------------------------
if command -v clang-format >/dev/null 2>&1; then
    # shellcheck disable=SC2086
    for f in runtime/*.c runtime/*.h; do
        clang-format --dry-run --Werror "$f" >/dev/null 2>&1 ||
            report "C not formatted: $f"
    done
else
    echo "check_fmt: clang-format not found, skipping C check" >&2
fi

# Pia sources -------------------------------------------------------------
if [ ! -x _build/default/bin/main.exe ]; then
    dune build bin/main.exe
fi
pia="_build/default/bin/main.exe"
pia_files=$(find stdlib examples tools bench tests -name '*.pia' | sort)
# Filenames in this repository contain no spaces.
# shellcheck disable=SC2086
for f in $pia_files; do
    "$pia" fmt --check "$f" >/dev/null 2>&1 ||
        report "Pia not formatted: $f"
done

# Shell scripts -----------------------------------------------------------
if command -v shellcheck >/dev/null 2>&1; then
    # shellcheck disable=SC2086
    shellcheck scripts/*.sh || report "Shell scripts not clean (see above)"
else
    echo "check_fmt: shellcheck not found, skipping shell check" >&2
fi

if [ "$failed" -ne 0 ]; then
    echo "check_fmt: FAIL — fix with:" >&2
    echo "  ocamlformat -i <file.ml>                 (or: dune fmt)" >&2
    echo "  clang-format -i runtime/*.c runtime/*.h" >&2
    echo "  pia fmt --write <file.pia>" >&2
    exit 1
fi

echo "check_fmt: OK (OCaml, C, Pia, shell)"
