#!/bin/sh
# Line-coverage report for the C runtime, exercised through a
# representative subset of the examples.
#
# Builds run under a $CC wrapper adding --coverage (generated
# builds quote $CC as a single program) with an isolated
# PIA_CACHE_DIR, so runtime objects and their .gcno/.gcda files
# land in the temp cache. Afterwards gcov summarises lines
# executed per runtime source file. The script only reports;
# coverage percentages are informational, but a build/run
# failure or missing coverage data fails the script.
set -eu

cd "$(dirname "$0")/.."

tmp="$(mktemp -d)"
trap 'rm -rf "$tmp"' EXIT

cat >"$tmp/covcc" <<'EOF'
#!/bin/sh
exec gcc --coverage -g "$@"
EOF
chmod +x "$tmp/covcc"
export CC="$tmp/covcc"
export PIA_CACHE_DIR="$tmp/cache"

dune build bin/main.exe

for f in hello basics exceptions collections concurrency unicode_text char_tour; do
    echo "coverage: running examples/$f.pia"
    timeout 300 dune exec bin/main.exe -- run --no-cache "examples/$f.pia" >"$tmp/$f.out" 2>&1 || {
        echo "coverage: FAIL examples/$f.pia exited nonzero"
        cat "$tmp/$f.out"
        exit 1
    }
done

# Summarise every runtime-objects cache dir (gcov names the
# notes runtime-<hash>.gcno; match blocks by source path).
: >"$tmp/gcov.out"
for dir in "$tmp"/cache/runtime-objects/*/; do
    [ -d "$dir" ] || continue
    (cd "$dir" && gcov -o . runtime-*.gcno >>"$tmp/gcov.out" 2>/dev/null) || true
done

found=0
total_lines=0
total_hit=0
for src in runtime/pia_runtime.c runtime/pia_runtime_gc.c runtime/pia_runtime_dict.c runtime/pia_runtime_values.c runtime/pia_runtime_strings.c; do
    pat="/$(basename "$src")'"
    summary=$(awk -v pat="$pat" '/^File /{f=$0} /^Lines executed/{if (index(f, pat)) {print; exit}}' "$tmp/gcov.out")
    if [ -z "$summary" ]; then
        echo "coverage: FAIL no gcov data for $src"
        exit 1
    fi
    found=$((found + 1))
    echo "coverage: $src $summary"
    # "Lines executed:45.67% of 1234 lines" -> accumulate hit/total.
    pct=$(printf '%s' "$summary" | sed -n 's/.*:\([0-9.]*\)% of \([0-9]*\).*/\1 \2/p')
    if [ -z "$pct" ]; then
        echo "coverage: FAIL cannot parse gcov summary for $src: $summary"
        exit 1
    fi
    set -- $pct
    hit_pct=$1
    lines_total=$2
    lines_hit=$(awk -v p="$hit_pct" -v t="$lines_total" 'BEGIN { printf "%d", (p * t) / 100.0 }')
    total_lines=$((total_lines + lines_total))
    total_hit=$((total_hit + lines_hit))
done

if [ "$found" -ne 5 ]; then
    echo "coverage: FAIL expected coverage data for 5 runtime files, found $found"
    exit 1
fi
if [ "$total_lines" -gt 0 ]; then
    overall=$(awk -v h="$total_hit" -v t="$total_lines" 'BEGIN { printf "%.2f", (h * 100.0) / t }')
    echo "coverage: runtime overall $overall% ($total_hit/$total_lines lines)"
fi
rm -f examples/*.exe.gcda examples/*.exe.gcno
echo "coverage: ok"
