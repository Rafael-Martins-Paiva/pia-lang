#!/bin/sh
# Baseline gate: build, full test suite (unit + golden outputs/C/contracts),
# contract reproducibility byte-for-byte, binary reproducibility
# (same source built in two different directories must produce identical
# generated C and identical executables), one end-to-end run, and strict
# C99 compilation of the runtime plus every example's generated C.
# Any refactor of the compiler must pass this without changing goldens.
set -eu

cd "$(dirname "$0")/.."

tmp="$(mktemp -d)"
trap 'rm -rf "$tmp"' EXIT

dune build

# Run each test suite under its own timeout, in its own session/
# process group. A hang in one suite (this gate has spun forever
# twice that way: an infinite loop in a test helper, then a
# generated program whose cancellation never landed) must fail
# fast, name the suite, and leave no orphan processes holding
# the dune lock. Override the per-suite bound with
# PIA_VERIFY_TEST_TIMEOUT (seconds, 0 disables it).
TEST_TIMEOUT="${PIA_VERIFY_TEST_TIMEOUT:-600}"
for suite in test_core_types test_language test_generics test_traits \
             test_constraints test_functions test_backend_cli \
             test_golden test_hir test_mir test_crypto_sig test_stdlib; do
  echo "verify: suite $suite"
  if [ "$TEST_TIMEOUT" != "0" ] && command -v timeout >/dev/null 2>&1 && command -v setsid >/dev/null 2>&1; then
    setsid timeout -k 10s "$TEST_TIMEOUT" dune exec "tests/$suite.exe" >"$tmp/$suite.log" 2>&1 &
    suite_pid=$!
    suite_rc=0
    wait "$suite_pid" || suite_rc=$?
    if [ "$suite_rc" -eq 124 ] || [ "$suite_rc" -eq 137 ]; then
      kill -9 -"$suite_pid" 2>/dev/null || true
      echo "verify: FAIL suite $suite timed out after ${TEST_TIMEOUT}s; log tail:" >&2
      tail -n 50 "$tmp/$suite.log" >&2 || true
      exit 1
    fi
    if [ "$suite_rc" -ne 0 ]; then
      echo "verify: FAIL suite $suite exited with $suite_rc; log:" >&2
      cat "$tmp/$suite.log" >&2 || true
      exit 1
    fi
    cat "$tmp/$suite.log"
  else
    dune exec "tests/$suite.exe"
  fi
done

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
  echo "verify: strict C99 $f"
  generated_c="${f%.pia}.exe.c"
  dune exec bin/main.exe -- build "$f" > "$tmp/build.log" 2>&1
  # shellcheck disable=SC2086
  "$cc_bin" $strict_flags -I runtime -fsyntax-only "$generated_c"
  rm -f "${f%.pia}.exe" "$generated_c" "$generated_c.map.json"
done

echo "verify: ok"
