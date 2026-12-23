#!/bin/sh
set -e
cd "$(dirname "$0")/.."

VERSION=$(grep -o '"[0-9][0-9.]*"' compiler/driver.ml | head -n 1 | tr -d '"')
if [ -z "$VERSION" ]; then
    VERSION="0.0.1"
fi

build_arch() {
    PLATFORM="$1"
    ARCH_NAME="$2"
    TARGET="pia-$VERSION-linux-$ARCH_NAME"
    echo "=== Building for $ARCH_NAME ($PLATFORM) ==="

    docker run --rm --platform "$PLATFORM" -v "$(pwd):/app" -w /app debian:bookworm-slim sh -c '
        ARCH="$1"
        export DEBIAN_FRONTEND=noninteractive
        apt-get update -qq && apt-get install -y -qq ocaml-nox dune build-essential >/dev/null 2>&1
        dune build --profile=release bin/main.exe
        mkdir -p tmp_obj
        for src in runtime/pia_runtime.c runtime/pia_runtime_gc.c runtime/pia_runtime_dict.c runtime/pia_runtime_values.c runtime/pia_runtime_strings.c; do
            obj="tmp_obj/$(basename "$src" .c).o"
            gcc -std=c99 -Wall -Wextra -Werror -pedantic -O2 -I runtime -c "$src" -o "$obj"
        done
        ar rcs "tmp_libpia_runtime_${ARCH}.a" tmp_obj/*.o
        ranlib "tmp_libpia_runtime_${ARCH}.a" 2>/dev/null || true
        rm -rf tmp_obj
    ' sh "$ARCH_NAME"

    tmp="$(mktemp -d)"
    stage="$tmp/$TARGET"
    mkdir -p "$stage/bin" "$stage/lib" "$stage/include" "$stage/stdlib"
    cp _build/default/bin/main.exe "$stage/bin/pia"
    cp "tmp_libpia_runtime_$ARCH_NAME.a" "$stage/lib/libpia_runtime.a"
    rm -f "tmp_libpia_runtime_$ARCH_NAME.a"
    cp runtime/pia_runtime.h runtime/pia_runtime_internal.h "$stage/include/"
    cp runtime/*.c "$stage/include/" 2>/dev/null || true
    cp stdlib/*.pia "$stage/stdlib/"

    cat >"$stage/RELEASE.txt" <<EOF
pia $VERSION (linux-$ARCH_NAME)
ABI version: 1 (see include/pia_runtime.h)
Contents:
  bin/pia                 compiler/CLI binary
  lib/libpia_runtime.a    precompiled runtime
  include/                runtime headers and sources
  stdlib/                 shipped .pia library sources
EOF

    mkdir -p dist
    tar -czf "dist/$TARGET.tar.gz" -C "$tmp" "$TARGET"
    if command -v sha256sum >/dev/null 2>&1; then
        (cd dist && sha256sum "$TARGET.tar.gz" >"$TARGET.tar.gz.sha256")
    fi
    rm -rf "$tmp"
    echo "=== Built dist/$TARGET.tar.gz ==="
}

build_arch "linux/arm64" "aarch64"
build_arch "linux/arm/v7" "armv7l"

echo "All ARM builds completed successfully!"
ls -la dist/
