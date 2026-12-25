#!/bin/sh
# Runtime/compiler benchmark smoke with a generous time budget.
#
# Reports per-phase wall times (the compile_time bench phases plus
# end-to-end `pia run` on a few examples) and fails when any phase
# exceeds PIA_BENCH_BUDGET_MS (default 60s). The budget is orders
# of magnitude above healthy times on CI hardware; its purpose is
# catching pathological regressions and hangs, not gating jitter.
set -eu

cd "$(dirname "$0")/.."

BUDGET_MS="${PIA_BENCH_BUDGET_MS:-60000}"

now_ms() {
    _t=$(date +%s%N 2>/dev/null || echo 0)
    case $_t in
        *N*) date +%s000 ;;
        *) echo $((_t / 1000000)) ;;
    esac
}

tmp="$(mktemp -d)"
trap 'rm -rf "$tmp"' EXIT

failures=0

check_phase() {
    # $1 = name, $2 = elapsed ms
    if [ "$2" -gt "$BUDGET_MS" ]; then
        echo "bench: FAIL $1 took ${2}ms (budget ${BUDGET_MS}ms)"
        failures=$((failures + 1))
    else
        echo "bench: $1 ${2}ms (budget ${BUDGET_MS}ms)"
    fi
}

dune build bin/main.exe

# Compiler phases: check / contract / build / run of examples/hello.pia.
start=$(now_ms)
dune exec bench/compile_time.exe >"$tmp/compile_time.out"
check_phase "compile_time_total" $(( $(now_ms) - start ))
while IFS='=' read -r key value; do
    case $key in
        *_ms)
            # value is a float like 12.345
            millis=$(printf '%s' "$value" | cut -d. -f1)
            check_phase "compile_time.$key" "$millis"
            ;;
    esac
done <"$tmp/compile_time.out"

# End-to-end runs (includes C compilation of the generated program,
# so it also smoke-tests the C backend path).
for example in hello basics; do
    start=$(now_ms)
    timeout 300 dune exec bin/main.exe -- run --no-cache "examples/$example.pia" >"$tmp/$example.out" 2>&1 || {
        echo "bench: FAIL run $example exited nonzero"
        cat "$tmp/$example.out"
        exit 1
    }
    check_phase "run.$example" $(( $(now_ms) - start ))
done

# Stdlib hot paths (string builder, JSON round-trip, list sort/map,
# SHA-256 chain): deterministic work compiled once by the C backend.
start=$(now_ms)
timeout 300 dune exec bin/main.exe -- run bench/stdlib_bench.pia >"$tmp/stdlib_bench.out" 2>&1 || {
    echo "bench: FAIL run stdlib_bench exited nonzero"
    cat "$tmp/stdlib_bench.out"
    exit 1
}
grep -qx "stdlib bench ok" "$tmp/stdlib_bench.out" || {
    echo "bench: FAIL stdlib_bench missing ok marker"
    cat "$tmp/stdlib_bench.out"
    exit 1
}
check_phase "run.stdlib_bench" $(( $(now_ms) - start ))

if [ "$failures" -ne 0 ]; then
    echo "bench: $failures phase(s) over budget"
    exit 1
fi
echo "bench: ok"
