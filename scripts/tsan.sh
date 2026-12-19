#!/bin/sh
# ThreadSanitizer smoke: build the concurrency example with a
# TSan-instrumented C compiler (via a $CC wrapper script, since
# generated builds quote $CC as a single program) and run it.
# Any TSan report fails the script. The OCaml compiler binary
# itself is not instrumented; only generated C + runtime are.
set -eu

cd "$(dirname "$0")/.."

tmp="$(mktemp -d)"
trap 'rm -rf "$tmp"' EXIT

cat > "$tmp/tsancc" <<'EOF'
#!/bin/sh
exec gcc -fsanitize=thread -g "$@"
EOF
chmod +x "$tmp/tsancc"
export CC="$tmp/tsancc"

dune build bin/main.exe
timeout 180 dune exec bin/main.exe -- run examples/concurrency.pia >"$tmp/out.log" 2>&1 || {
  cat "$tmp/out.log"
  exit 1
}
if grep -q "WARNING: ThreadSanitizer" "$tmp/out.log"; then
  cat "$tmp/out.log"
  exit 1
fi
grep -qx "cancelled" "$tmp/out.log"
echo "tsan: ok"
