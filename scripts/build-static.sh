#!/usr/bin/env bash
set -euo pipefail

# Build a release `gremlin` binary with non-system C dependencies
# (sqlcipher, libsodium, OpenSSL libcrypto, and libgmp; plus zlib on Windows)
# linked statically.
#
# Usage:
#   scripts/build-static.sh [OUTPUT_PATH]
#
# Environment overrides:
#   CABAL_BUILDDIR  Build directory (default: dist-newstyle-static)
#   GREMLIN_STRIP   Set to 0 to skip stripping the resulting binary

OS="$(uname -s)"
DEFAULT_OUT="./gremlin"
case "$OS" in
  MINGW*|MSYS*|CYGWIN*) DEFAULT_OUT="./gremlin.exe" ;;
esac

OUTPUT_PATH="${1:-$DEFAULT_OUT}"
BUILDDIR="${CABAL_BUILDDIR:-dist-newstyle-static}"
STAGE_DIR="$(mktemp -d "${TMPDIR:-/tmp}/gremlin-static.XXXXXX")"
trap 'rm -rf "$STAGE_DIR"' EXIT

mkdir -p "$STAGE_DIR/lib" "$STAGE_DIR/pkgconfig"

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

CABAL_LIB_DIR="$STAGE_DIR/lib"
PC_STAGE_DIR="$STAGE_DIR/pkgconfig"
PC_PATH_SEP=":"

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

    # Auto-stage every private static dependency required by distro libcrypto.a
    # (for example libzstd.a and libjitterentropy.a on Ubuntu 24.04+).
    CRYPTO_EXTRA_LIBS=""
    for flag in $(pkg-config --libs-only-l --static libcrypto 2>/dev/null || true); do
      case "$flag" in
        -lcrypto|-lpthread|-ldl|-lm|-lc|-lrt|-lz) continue ;;
        -l:lib*.a)
          filename="${flag#-l:}"
          name="${filename#lib}"
          name="${name%.a}"
          if extra_archive="$(find_linux_static "$filename" 2>/dev/null)"; then
            cp "$extra_archive" "$STAGE_DIR/lib/"
          fi
          CRYPTO_EXTRA_LIBS="$CRYPTO_EXTRA_LIBS -l$name"
          ;;
        -l*)
          name="${flag#-l}"
          if extra_archive="$(find_linux_static "lib${name}.a" 2>/dev/null)"; then
            cp "$extra_archive" "$STAGE_DIR/lib/"
          fi
          CRYPTO_EXTRA_LIBS="$CRYPTO_EXTRA_LIBS $flag"
          ;;
      esac
    done

    SQLCIPHER_LIBS="-L$STAGE_DIR/lib -lsqlcipher -lcrypto$CRYPTO_EXTRA_LIBS -lz -lpthread -ldl -lm"
    LIBSODIUM_LIBS="-L$STAGE_DIR/lib -lsodium -lpthread"
    EXTRA_GHC_OPTS="-O2 -optl-L$STAGE_DIR/lib -optl-no-pie"
    ;;

  MINGW*|MSYS*|CYGWIN*)
    MSYS_PREFIX="$(cygpath -u "${MINGW_PREFIX:-/ucrt64}")"
    for libname in libsqlcipher.a libsodium.a libcrypto.a libz.a libgmp.a; do
      archive="$MSYS_PREFIX/lib/$libname"
      if [ ! -f "$archive" ]; then
        echo "error: missing static archive: $archive" >&2
        exit 1
      fi
      cp "$archive" "$STAGE_DIR/lib/"
    done

    # MSYS2 libsodium >= 1.0.22 references C23 memset_explicit, which may be
    # absent from GHC's bundled MinGW runtime. Provide a SecureZeroMemory shim.
    cat > "$STAGE_DIR/wincompat.c" <<'CEOF'
#include <stddef.h>
#include <windows.h>

void *memset_explicit(void *dest, int ch, size_t count) {
  if (ch == 0) {
    SecureZeroMemory(dest, count);
  } else {
    volatile unsigned char *p = (volatile unsigned char *)dest;
    while (count--) {
      *p++ = (unsigned char)ch;
    }
  }
  return dest;
}
CEOF
    WIN_STAGE_DIR="$(cygpath -m "$STAGE_DIR")"
    CABAL_LIB_DIR="$WIN_STAGE_DIR/lib"
    PC_STAGE_DIR="$WIN_STAGE_DIR/pkgconfig"
    PC_PATH_SEP=";"

    ghc -O2 -c "$WIN_STAGE_DIR/wincompat.c" -o "$WIN_STAGE_DIR/wincompat.o"
    ar rcs "$STAGE_DIR/lib/libgremlin_wincompat.a" "$STAGE_DIR/wincompat.o"

    SQLCIPHER_LIBS="-L$WIN_STAGE_DIR/lib -lsqlcipher -lcrypto -lz -lws2_32 -lcrypt32 -lbcrypt -ladvapi32 -luser32"
    LIBSODIUM_LIBS="-L$WIN_STAGE_DIR/lib -lsodium -lgremlin_wincompat"
    EXTRA_GHC_OPTS="-O2 -optl-L$WIN_STAGE_DIR/lib -optl-static-libgcc"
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

export PKG_CONFIG_PATH="$PC_STAGE_DIR${PKG_CONFIG_PATH:+$PC_PATH_SEP$PKG_CONFIG_PATH}"

echo "Building gremlin with static archives from $CABAL_LIB_DIR..."
cabal build exe:gremlin \
  --builddir="$BUILDDIR" \
  --disable-shared \
  --extra-lib-dirs="$CABAL_LIB_DIR" \
  --ghc-options="$EXTRA_GHC_OPTS"

BUILT_BIN="$(cabal list-bin exe:gremlin --builddir="$BUILDDIR")"
case "$OS" in
  MINGW*|MSYS*|CYGWIN*) BUILT_BIN="$(cygpath -u "$BUILT_BIN")" ;;
esac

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
    BAD_DEPS="$(printf '%s\n' "$LDD_OUT" | grep -E 'lib(sqlcipher|sodium|crypto|ssl|gmp|zstd|jitterentropy)' || true)"
    if [ -n "$BAD_DEPS" ]; then
      echo "error: binary still dynamically links bundled libraries:" >&2
      echo "$BAD_DEPS" >&2
      exit 1
    fi
    ;;

  MINGW*|MSYS*|CYGWIN*)
    OBJDUMP_OUT="$(objdump -p "$OUTPUT_PATH" | grep -i 'DLL Name:' || true)"
    echo "$OBJDUMP_OUT"
    BAD_DEPS="$(printf '%s\n' "$OBJDUMP_OUT" | grep -iE '(sqlcipher|sodium|crypto|ssl|gmp|zlib|winpthread|libgcc)' || true)"
    if [ -n "$BAD_DEPS" ]; then
      echo "error: binary still dynamically links bundled DLLs:" >&2
      echo "$BAD_DEPS" >&2
      exit 1
    fi
    ;;
esac

echo "Smoke-testing $OUTPUT_PATH version..."
case "$OS" in
  MINGW*|MSYS*|CYGWIN*)
    # Run without MSYS2 on PATH to prove Windows can execute the binary standalone.
    PATH="/c/Windows/System32:/c/Windows" "$OUTPUT_PATH" version
    ;;
  *)
    "$OUTPUT_PATH" version
    ;;
esac
echo "Static release binary ready: $OUTPUT_PATH"
