#!/bin/sh
# Stdlib gate: every shipped module must be formatted, pass
# `check --strict`, and match the committed contract in
# stdlib/contracts/ and the committed documentation page in
# docs/stdlib/. Contracts embed the absolute origin path, so
# both sides are canonicalized (origin -> stdlib/<file>) before
# comparison; `--update` regenerates the committed contracts and
# documentation pages.
set -eu

cd "$(dirname "$0")/.."

if [ -x _build/default/bin/main.exe ]; then
  pia="_build/default/bin/main.exe"
else
  pia="dune exec bin/main.exe --"
fi
tmpdir="$(mktemp -d)"
trap 'rm -rf "$tmpdir"' EXIT
update=0
[ "${1:-}" = "--update" ] && update=1

canonical() {
  python3 -c '
import json, sys
doc = json.load(sys.stdin)
def norm_origin(v):
    marker = "/stdlib/"
    return "stdlib/" + v.rsplit(marker, 1)[-1] if marker in v else "stdlib/" + v.rsplit("/", 1)[-1]
def norm(value):
    if isinstance(value, dict):
        return {k: (norm_origin(v) if k == "origin" and isinstance(v, str) else norm(v)) for k, v in value.items()}
    if isinstance(value, list):
        return [norm(v) for v in value]
    return value
json.dump(norm(doc), sys.stdout, separators=(",", ":"))
print()
'
}

mkdir -p stdlib/contracts docs/stdlib
fail=0
for src in stdlib/std_*.pia; do
  name="$(basename "$src" .pia)"
  echo "check_stdlib: $name"
  # shellcheck disable=SC2086
  $pia fmt --check "$src" >/dev/null
  # shellcheck disable=SC2086
  $pia check --strict "$src" >/dev/null
  # shellcheck disable=SC2086
  $pia contract --strict "$src" | canonical >"$tmpdir/contract.tmp"
  target="stdlib/contracts/$name.piai"
  if [ "$update" = 1 ]; then
    cp "$tmpdir/contract.tmp" "$target"
  elif ! cmp -s "$tmpdir/contract.tmp" "$target"; then
    echo "check_stdlib: contract drift in $target (run scripts/check_stdlib.sh --update)" >&2
    fail=1
  fi
  # Documentation page (signatures + preceding comments from the
  # source, plus the contract). Absolute repo paths in the embedded
  # contract origin are normalized to the repo-relative form.
  # shellcheck disable=SC2086
  $pia doc --strict "$src" 2>/dev/null | sed "s|$PWD/||g" >"$tmpdir/doc.tmp"
  target_doc="docs/stdlib/$name.md"
  if [ "$update" = 1 ]; then
    cp "$tmpdir/doc.tmp" "$target_doc"
  elif ! cmp -s "$tmpdir/doc.tmp" "$target_doc"; then
    echo "check_stdlib: documentation drift in $target_doc (run scripts/check_stdlib.sh --update)" >&2
    fail=1
  fi
done

if [ "$fail" != 0 ]; then
  exit 1
fi
echo "check_stdlib: ok"
