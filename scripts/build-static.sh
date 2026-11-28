#!/usr/bin/env bash
set -euo pipefail

# Build a release `gremlin` binary with non-system C dependencies
# (sqlcipher, libsodium, OpenSSL libcrypto, and libgmp) linked statically.
#
# Usage:
#   scripts/build-static.sh [OUTPUT_PATH]
#
# Environment overrides:
#   CABAL_BUILDDIR  Build directory (default: dist-newstyle-static)
#   GREMLIN_STRIP   Set to 0 to skip stripping the resulting binary

OUTPUT_PATH="${1:-./gremlin}"
BUILDDIR="${CABAL_BUILDDIR:-dist-newstyle-static}"
STAGE_DIR="$(mktemp -d "${TMPDIR:-/tmp}/gremlin-static.XXXXXX")"
trap 'rm -rf "$STAGE_DIR"' EXIT

mkdir -p "$STAGE_DIR/lib" "$STAGE_DIR/pkgconfig"

OS="$(uname -s)"

find_linux_static() {
  local libname="$1"
  local candidate
  candidate="$(cc -print-file-name="$libname" 2>/dev/null || true)"
  if [ -n "$candidate" ] && [ -f "$candidate" ]; then
    printf '%s\n' "$candidate"
    return 0
  fi
  candidate="$(find /usr/lib /usr/local/lib -name "$libname" 2>/dev/null | head -n 1 || true)"
  if [ -n "$candidate" ] && [ -f "$candidate" ]; then
    printf '%s\n' "$candidate"
    return 0
  fi
  echo "error: could not locate static archive $libname" >&2
  return 1
}

SQLCIPHER_VERSION="$(pkg-config --modversion sqlcipher)"
SQLCIPHER_CFLAGS="$(pkg-config --cflags sqlcipher)"
LIBSODIUM_VERSION="$(pkg-config --modversion libsodium)"
LIBSODIUM_CFLAGS="$(pkg-config --cflags libsodium)"

case "$OS" in
  Darwin)
    SQLCIPHER_PREFIX="$(brew --prefix sqlcipher)"
    LIBSODIUM_PREFIX="$(brew --prefix libsodium)"
    GMP_PREFIX="$(brew --prefix gmp)"

    # Detect the exact OpenSSL formula that Homebrew's sqlcipher was built against.
    OPENSSL_DYLIB="$(otool -L "$SQLCIPHER_PREFIX/lib/libsqlcipher.dylib" | awk '/libcrypto/ {print $1; exit}')"
    if [ -n "$OPENSSL_DYLIB" ]; then
      OPENSSL_PREFIX="$(cd "$(dirname "$OPENSSL_DYLIB")/.." && pwd)"
    else
      OPENSSL_PREFIX="$(brew --prefix openssl@3)"
    fi

    for archive in \
      "$SQLCIPHER_PREFIX/lib/libsqlcipher.a" \
      "$LIBSODIUM_PREFIX/lib/libsodium.a" \
      "$OPENSSL_PREFIX/lib/libcrypto.a" \
      "$GMP_PREFIX/lib/libgmp.a"; do
      if [ ! -f "$archive" ]; then
        echo "error: missing static archive: $archive" >&2
        exit 1
      fi
      cp "$archive" "$STAGE_DIR/lib/"
    done

    SQLCIPHER_LIBS="-L$STAGE_DIR/lib -lsqlcipher -lcrypto -lz"
    LIBSODIUM_LIBS="-L$STAGE_DIR/lib -lsodium"
    EXTRA_GHC_OPTS="-O2 -optl-L$STAGE_DIR/lib"
    ;;

  Linux)
    for libname in libsqlcipher.a libsodium.a libcrypto.a libgmp.a; do
      archive="$(find_linux_static "$libname")"
      cp "$archive" "$STAGE_DIR/lib/"
    done

    SQLCIPHER_LIBS="-L$STAGE_DIR/lib -lsqlcipher -lcrypto -lz -lpthread -ldl -lm"
    LIBSODIUM_LIBS="-L$STAGE_DIR/lib -lsodium -lpthread"
    EXTRA_GHC_OPTS="-O2 -optl-L$STAGE_DIR/lib"
    ;;

  *)
    echo "error: unsupported OS for static release build: $OS" >&2
    exit 1
    ;;
esac

cat > "$STAGE_DIR/pkgconfig/sqlcipher.pc" <<EOF
Name: sqlcipher
Description: SQLCipher (static archive)
Version: $SQLCIPHER_VERSION
Cflags: $SQLCIPHER_CFLAGS
Libs: $SQLCIPHER_LIBS
EOF

cat > "$STAGE_DIR/pkgconfig/libsodium.pc" <<EOF
Name: libsodium
Description: libsodium (static archive)
Version: $LIBSODIUM_VERSION
Cflags: $LIBSODIUM_CFLAGS
Libs: $LIBSODIUM_LIBS
EOF

export PKG_CONFIG_PATH="$STAGE_DIR/pkgconfig${PKG_CONFIG_PATH:+:$PKG_CONFIG_PATH}"

echo "Building gremlin with static archives from $STAGE_DIR/lib..."
cabal build exe:gremlin \
  --builddir="$BUILDDIR" \
  --extra-lib-dirs="$STAGE_DIR/lib" \
  --ghc-options="$EXTRA_GHC_OPTS"

BUILT_BIN="$(cabal list-bin exe:gremlin --builddir="$BUILDDIR")"
mkdir -p "$(dirname "$OUTPUT_PATH")"
cp "$BUILT_BIN" "$OUTPUT_PATH"
chmod +x "$OUTPUT_PATH"

if [ "${GREMLIN_STRIP:-1}" != "0" ]; then
  if [ "$OS" = "Darwin" ]; then
    strip -x "$OUTPUT_PATH"
  else
    strip "$OUTPUT_PATH"
  fi
fi

echo "Verifying dynamic library dependencies of $OUTPUT_PATH..."
case "$OS" in
  Darwin)
    OTOOL_OUT="$(otool -L "$OUTPUT_PATH")"
    echo "$OTOOL_OUT"
    BAD_DEPS="$(printf '%s\n' "$OTOOL_OUT" | tail -n +2 | awk '{print $1}' | grep -Ev '^(/usr/lib/|/System/Library/)' || true)"
    if [ -n "$BAD_DEPS" ]; then
      echo "error: binary still links non-system dynamic libraries:" >&2
      echo "$BAD_DEPS" >&2
      exit 1
    fi
    ;;

  Linux)
    LDD_OUT="$(ldd "$OUTPUT_PATH")"
    echo "$LDD_OUT"
    BAD_DEPS="$(printf '%s\n' "$LDD_OUT" | grep -E 'lib(sqlcipher|sodium|crypto|ssl|gmp)' || true)"
    if [ -n "$BAD_DEPS" ]; then
      echo "error: binary still dynamically links bundled libraries:" >&2
      echo "$BAD_DEPS" >&2
      exit 1
    fi
    ;;
esac

echo "Smoke-testing $OUTPUT_PATH --version..."
"$OUTPUT_PATH" version
echo "Static release binary ready: $OUTPUT_PATH"
