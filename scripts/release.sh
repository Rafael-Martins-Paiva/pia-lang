#!/bin/sh
# Build a Linux release bundle:
#   dist/pia-<version>-linux-<arch>.tar.gz
# containing the pia binary, the precompiled runtime archive
# (libpia_runtime.a, for linking separately compiled module
# objects built against the bundled headers — see
# PIA_RUNTIME_ABI_VERSION in pia_runtime.h), the runtime
# headers/sources, and the stdlib .pia sources.
#
# "Published" distribution (uploading the tarball to a release
# page) stays a maintainer action; this script only produces
# and checksums the artifact.
set -eu

cd "$(dirname "$0")/.."

VERSION=$(grep -o '"[0-9][0-9.]*"' compiler/driver.ml | head -n 1 | tr -d '"')
if [ -z "$VERSION" ]; then
    echo "release: cannot determine version from compiler/driver.ml" >&2
    exit 1
fi
ARCH=$(uname -m)
TARGET="pia-$VERSION-linux-$ARCH"

tmp="$(mktemp -d)"
trap 'rm -rf "$tmp"' EXIT
stage="$tmp/$TARGET"
mkdir -p "$stage/bin" "$stage/lib" "$stage/include" "$stage/stdlib" "$tmp/obj"

echo "release: building compiler (release profile if available)"
if dune build --profile=release bin/main.exe 2>/dev/null; then
    BINARY_PATH=$(dune build --profile=release --print-path 2>/dev/null || true)
else
    dune build bin/main.exe
fi
cp _build/default/bin/main.exe "$stage/bin/pia"

echo "release: building libpia_runtime.a (ABI v1)"
for src in runtime/pia_runtime.c runtime/pia_runtime_gc.c \
           runtime/pia_runtime_dict.c runtime/pia_runtime_values.c \
           runtime/pia_runtime_strings.c; do
    obj="$tmp/obj/$(basename "$src" .c).o"
    ${CC:-cc} -std=c99 -Wall -Wextra -Werror -pedantic -O2 -I runtime -c "$src" -o "$obj"
done
ar rcs "$stage/lib/libpia_runtime.a" "$tmp"/obj/*.o
ranlib "$stage/lib/libpia_runtime.a" 2>/dev/null || true

cp runtime/pia_runtime.h runtime/pia_runtime_internal.h "$stage/include/"
cp runtime/*.c "$stage/include/" 2>/dev/null || true
cp stdlib/*.pia "$stage/stdlib/"

cat >"$stage/RELEASE.txt" <<EOF
pia $VERSION (linux-$ARCH)
ABI version: 1 (see include/pia_runtime.h)
Contents:
  bin/pia                 compiler/CLI binary
  lib/libpia_runtime.a    precompiled runtime (link module objects against this)
  include/                runtime headers and sources
  stdlib/                 shipped .pia library sources
EOF

mkdir -p dist
tar -czf "dist/$TARGET.tar.gz" -C "$tmp" "$TARGET"
echo "release: built dist/$TARGET.tar.gz"
if command -v sha256sum >/dev/null 2>&1; then
    (cd dist && sha256sum "$TARGET.tar.gz" >"$TARGET.tar.gz.sha256")
    cat "dist/$TARGET.tar.gz.sha256"
fi
ls -la "dist/$TARGET.tar.gz"
