#!/bin/bash

# Builds alive-tv, backend-tv, and friends without ASLP.
#
# ASLP supplies formally-derived ARM semantics that backend-tv can use as an
# alternative to our own AArch64 semantics. It costs us a dependency on ANTLR,
# on aslp-cpp (fetched from GitHub at configure time), and on a running
# aslp-server; it does nothing at all for RISC-V. This script cuts all of that
# out, so the build needs no network access and no Nix -- just LLVM and Z3.
#
# Point this at an LLVM build or install tree with either:
#   LLVM_ROOT=/path/to/llvm  ./build_no_aslp.sh
#   LOCAL_LLVM=/path/to/llvm ./build_no_aslp.sh   # same thing, matches build.sh
# If neither is set we use llvm-config from your PATH, or failing that, Nix to
# fetch the same LLVM that build.sh uses. Extra arguments are passed through to
# cmake, which builds Release unless you ask for something else.
#
# To build with AddressSanitizer and UndefinedBehaviorSanitizer, pass
# --sanitize as the first argument (or set SANITIZE=1):
#   ./build_no_aslp.sh --sanitize
# This builds into build-sanitize/ by default (BUILD_DIR still overrides), so
# it doesn't clobber a regular build. UB is fatal (-fno-sanitize-recover), and
# vptr checking is off because LLVM is normally built without RTTI. Note that
# the tv plugin (tv.so) can then only be loaded into a sanitized opt. Leak
# checking is off by default; set ASAN_OPTIONS=detect_leaks=1 to turn it on.

set -e -o pipefail

export CXXFLAGS
export CFLAGS
cd "$(dirname "$0")"

SANITIZE="${SANITIZE:-0}"
if [[ "$1" == "--sanitize" ]]; then
  SANITIZE=1
  shift
fi

if [[ "$SANITIZE" == 1 ]]; then
  BUILD_DIR="${BUILD_DIR:-build-sanitize}"
else
  BUILD_DIR="${BUILD_DIR:-build}"
fi

# accept either spelling; LLVM_ROOT wins so it can override a stale LOCAL_LLVM
# inherited from a shell profile
LLVM="${LLVM_ROOT:-$LOCAL_LLVM}"

if [[ -n "$LLVM" ]]; then
  if ! [[ -d "$LLVM/lib/cmake/llvm" ]]; then
    echo "$0: no lib/cmake/llvm under '$LLVM' -- is that an LLVM build or install tree?" >&2
    exit 1
  fi
  LLVM_CMAKE_DIR="$(cd "$LLVM/lib/cmake/llvm" && pwd)"
elif [[ -d "$BUILD_DIR/llvm-dev" ]]; then
  LLVM_CMAKE_DIR="$(cd "$BUILD_DIR/llvm-dev/lib/cmake/llvm" && pwd)"
elif command -v llvm-config &>/dev/null; then
  LLVM_CMAKE_DIR="$(llvm-config --cmakedir)"
elif command -v nix &>/dev/null; then
  mkdir -p "$BUILD_DIR"
  ( cd "$BUILD_DIR" && nix build 'github:katrinafyi/pac-nix#llvm-custom-git.libllvm^dev' -o llvm-dev )
  LLVM_CMAKE_DIR="$(cd "$BUILD_DIR/llvm-dev/lib/cmake/llvm" && pwd)"
else
  echo "$0: don't know where to find LLVM." >&2
  echo "  set LLVM_ROOT (or LOCAL_LLVM) to an LLVM build or install tree, or put" >&2
  echo "  llvm-config on your PATH, or install Nix." >&2
  exit 1
fi

echo "$0: using LLVM from $LLVM_CMAKE_DIR" >&2

if command -v clang++ &>/dev/null && [[ -z "$CXX" ]]; then
  export CXX=$(which clang++)
fi

# Keep CC in step with CXX. CMake probes the C compiler too (with our linker
# flags), and a GCC C compiler next to a clang C++ compiler makes a sanitized
# build link both GCC's and clang's ASan runtimes, which then refuses to start.
if [[ -z "$CC" && -n "$CXX" ]]; then
  case "$CXX" in
    *clang++) [[ -x "${CXX%++}" ]] && export CC="${CXX%++}" ;;
    *g++)     [[ -x "${CXX%++}cc" ]] && export CC="${CXX%++}cc" ;;
  esac
fi

# Pass the flags explicitly every time, rather than relying on CMake picking up
# CXXFLAGS/LDFLAGS at first configure, so that toggling --sanitize on an
# existing build directory actually takes effect. Nothing here is C, so
# CMAKE_C_FLAGS is left alone.
SAN_FLAGS=""
SAN_EXE_FLAGS=""
if [[ "$SANITIZE" == 1 ]]; then
  SAN_FLAGS="-fsanitize=address,undefined -fno-sanitize-recover=undefined -fno-sanitize=vptr -fno-omit-frame-pointer -g1"
  echo "$0: building with ASan and UBSan into $BUILD_DIR" >&2
  # Turn LeakSanitizer off by default: we don't care about leaks, and LLVM MC
  # objects that are never freed would otherwise make every run exit 1. ASan
  # reads its defaults from __asan_default_options(); we link a definition of
  # it into each executable. ASAN_OPTIONS=detect_leaks=1 turns leaks back on.
  mkdir -p "$BUILD_DIR"
  SAN_OPTS_SRC="$(cd "$BUILD_DIR" && pwd)/asan_default_options.cpp"
  SAN_OPTS_OBJ="${SAN_OPTS_SRC%.cpp}.o"
  cat > "$SAN_OPTS_SRC" <<'EOS'
extern "C" const char *__asan_default_options() { return "detect_leaks=0"; }
EOS
  "${CXX:-c++}" -c -O2 "$SAN_OPTS_SRC" -o "$SAN_OPTS_OBJ"
  SAN_EXE_FLAGS="$SAN_OPTS_OBJ"
fi

cmake -G Ninja -B "$BUILD_DIR" -DBUILD_TV=1 \
  -DENABLE_ASLP=OFF \
  -DLLVM_DIR="$LLVM_CMAKE_DIR" \
  -DCMAKE_CXX_FLAGS="$CXXFLAGS $SAN_FLAGS" \
  -DCMAKE_EXE_LINKER_FLAGS="$LDFLAGS $SAN_FLAGS $SAN_EXE_FLAGS" \
  -DCMAKE_SHARED_LINKER_FLAGS="$LDFLAGS $SAN_FLAGS" \
  -DCMAKE_MODULE_LINKER_FLAGS="$LDFLAGS $SAN_FLAGS" \
  "$@"

cmake --build "$BUILD_DIR" -j"$(getconf _NPROCESSORS_ONLN 2>/dev/null || echo 4)"

# HACK: inherited from build.sh -- when building against an LLVM whose clang
# lives elsewhere, alivecc/alive++ come out non-functional. Remove them rather
# than let them fail the test suite.
if ! "$BUILD_DIR"/alivecc --version >/dev/null 2>&1; then
  echo "$0: removing incorrectly-built alivecc/alive++..." >&2
  rm -f "$BUILD_DIR"/alivecc "$BUILD_DIR"/alive++
fi
