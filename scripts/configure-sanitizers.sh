#!/bin/bash

# Configure an ASan+UBSan build of Alive2. Every sanitizer report is fatal.
#
# usage: scripts/configure-sanitizers.sh [build-dir] [extra cmake args...]
#
# The build directory defaults to build-sanitize, at the top of the source
# tree. LLVM is found using the llvm-config in $PATH, or set LLVM_BUILD to an
# LLVM build directory. The compiler is the clang from that LLVM build.

set -euo pipefail

SRC_DIR=$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)

BUILD_DIR=$SRC_DIR/build-sanitize
if [[ $# -gt 0 && $1 != -* ]]; then
  BUILD_DIR=$1
  shift
fi

LLVM_BUILD=${LLVM_BUILD:-$(llvm-config --prefix)}

SAN_FLAGS=(
  -O1 -g
  -fsanitize=address,undefined,bounds,vptr
  -fsanitize-address-use-after-scope
  -fsanitize-address-use-after-return=always
  -fno-sanitize-recover=all
  -fno-omit-frame-pointer
  -fno-optimize-sibling-calls
)

# The flags go in the _DEBUG variable, not CMAKE_CXX_FLAGS, because
# CMakeLists.txt puts its own "-g -Og" ahead of that one: our -O1 comes last
# and wins. CMake also passes these flags when linking.
cmake -GNinja -S "$SRC_DIR" -B "$BUILD_DIR" \
  -DCMAKE_BUILD_TYPE=Debug \
  -DCMAKE_C_COMPILER="$LLVM_BUILD/bin/clang" \
  -DCMAKE_CXX_COMPILER="$LLVM_BUILD/bin/clang++" \
  -DCMAKE_CXX_FLAGS_DEBUG="${SAN_FLAGS[*]}" \
  -DLLVM_DIR="$LLVM_BUILD/lib/cmake/llvm" \
  -DBUILD_TV=1 \
  "$@"

ASAN_RT=$("$LLVM_BUILD/bin/clang++" -print-file-name=libclang_rt.asan.so)
cat <<END

Now run: ninja -C $BUILD_DIR

A sanitizer report always ends the process, but by default with exit code 1.
To get SIGABRT (and stack traces from UBSan), set this at run time:

  export ASAN_OPTIONS=abort_on_error=1 UBSAN_OPTIONS=print_stacktrace=1

The tv.so plugin gets loaded into an opt or clang that isn't sanitized, so it
also needs the ASan runtime preloaded (leak checking is off because it would
report on LLVM too):

  LD_PRELOAD=$ASAN_RT \\
  ASAN_OPTIONS=abort_on_error=1:detect_leaks=0 $BUILD_DIR/opt-alive.sh ...
END
