#!/bin/sh
# Baseline gate: build, full test suite (unit + golden outputs/C/contracts),
# contract reproducibility byte-for-byte, binary reproducibility
# (same source built in two different directories must produce identical
# generated C and identical executables), one end-to-end run, and strict
# C99 compilation of the runtime plus every example's generated C.
# Any refactor of the compiler must pass this without changing goldens.
set -eu

cd "$(dirname "$0")/.."

dune build
# The test step compiles and runs many generated C programs and is the
# step that can hang silently (an unbounded loop in a test once made
# this gate spin forever at 100% CPU with no output). Bound it when
# GNU timeout is available so a hang fails fast instead of blocking
# the baseline indefinitely; override with PIA_VERIFY_TEST_TIMEOUT
# (seconds, 0 disables the bound).
if [ "${PIA_VERIFY_TEST_TIMEOUT:-900}" != "0" ] && command -v timeout >/dev/null 2>&1; then
  timeout "${PIA_VERIFY_TEST_TIMEOUT:-900}" dune test --force
else
  dune test --force
fi

tmp="$(mktemp -d)"
trap 'rm -rf "$tmp"' EXIT

for f in examples/hello.pia examples/nested_modules.pia examples/generic.pia; do
  dune exec bin/main.exe -- contract "$f" > "$tmp/a.piai"
  dune exec bin/main.exe -- contract "$f" > "$tmp/b.piai"
  cmp "$tmp/a.piai" "$tmp/b.piai"
done

dune exec bin/main.exe -- run examples/hello.pia > "$tmp/hello.out"
grep -qx "hello, pia" "$tmp/hello.out"

# Binary reproducibility: identical source in two different directories
# must yield identical generated C and identical executables. --no-cache
# forces real cc invocations in both directories.
mkdir -p "$tmp/repro-a" "$tmp/repro-b"
cp examples/hello.pia "$tmp/repro-a/hello.pia"
cp examples/hello.pia "$tmp/repro-b/hello.pia"
pia_bin="$(cd "$(dirname "$0")/.." && pwd)/_build/default/bin/main.exe"
(cd "$tmp/repro-a" && "$pia_bin" build --no-cache hello.pia >build.log 2>&1)
(cd "$tmp/repro-b" && "$pia_bin" build --no-cache hello.pia >build.log 2>&1)
cmp "$tmp/repro-a/hello.exe.c" "$tmp/repro-b/hello.exe.c"
cmp "$tmp/repro-a/hello.exe" "$tmp/repro-b/hello.exe"

cc_bin="${CC:-cc}"
strict_flags="-std=c99 -Wall -Wextra -Werror -pedantic"
# shellcheck disable=SC2086
"$cc_bin" $strict_flags -I runtime -c runtime/pia_runtime.c -o "$tmp/pia_runtime.o"
"$cc_bin" $strict_flags -I runtime -c runtime/pia_runtime_gc.c -o "$tmp/pia_runtime_gc.o"
"$cc_bin" $strict_flags -I runtime -c runtime/pia_runtime_dict.c -o "$tmp/pia_runtime_dict.o"
"$cc_bin" $strict_flags -I runtime -c runtime/pia_runtime_values.c -o "$tmp/pia_runtime_values.o"
"$cc_bin" $strict_flags -I runtime -c runtime/pia_runtime_strings.c -o "$tmp/pia_runtime_strings.o"
for f in examples/*.pia; do
  generated_c="${f%.pia}.exe.c"
  dune exec bin/main.exe -- build "$f" > "$tmp/build.log" 2>&1
  # shellcheck disable=SC2086
  "$cc_bin" $strict_flags -I runtime -fsyntax-only "$generated_c"
  rm -f "${f%.pia}.exe" "$generated_c" "$generated_c.map.json"
done

echo "verify: ok"
