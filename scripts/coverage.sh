#!/bin/bash

# Build Alive2 with clang source-based coverage into build-cov/, run the test
# suite, and produce merged coverage reports:
#
#   build-cov/coverage/html/index.html   browsable per-file / per-line report
#   build-cov/coverage/summary.txt       per-file table (llvm-cov report)
#   build-cov/coverage/coverage.json     full data (llvm-cov export, JSON)
#   build-cov/coverage/coverage.lcov     full data (lcov tracefile format)
#   build-cov/coverage/alive2.profdata   the merged raw profile
#
# Usage:
#   scripts/coverage.sh [extra cmake args...]
#
# Environment:
#   LLVM_ROOT   LLVM build/install tree (needs lib/cmake/llvm, and clang,
#               llvm-profdata, llvm-cov in bin/; any of those three missing
#               there are looked up on PATH).
#               Default: /home/regehr/llvm-project/for-alive
#   BUILD_DIR   default: build-cov
#   TEST_TARGET default: check (the lit suite; there is no "test" target)
#   SKIP_BUILD=1  reuse an existing build, just rerun tests and reports
#   LIT_FILTER  regex picking a subset of tests, e.g. LIT_FILTER=arm-tv/vectors
#
# Built without ASLP, like build_no_aslp.sh. The test suite's exit status is
# reported but does not stop the reports from being generated; the script
# exits with the test suite's status at the end.

set -e -o pipefail
cd "$(dirname "$0")"
# walk up to the Alive2 source root, so the script works from the root or scripts/
while ! grep -qs 'project(Alive2)' CMakeLists.txt; do
  [[ "$(pwd)" == / ]] && { echo "$0: can't find the Alive2 source root" >&2; exit 1; }
  cd ..
done
SRC_DIR="$(pwd)"

LLVM_ROOT="${LLVM_ROOT:-${LOCAL_LLVM:-/home/regehr/llvm-project/for-alive}}"
BUILD_DIR="${BUILD_DIR:-build-cov}"
TEST_TARGET="${TEST_TARGET:-check}"

if ! [[ -d "$LLVM_ROOT/lib/cmake/llvm" ]]; then
  echo "$0: no lib/cmake/llvm under '$LLVM_ROOT'; set LLVM_ROOT" >&2
  exit 1
fi

tool() {
  if [[ -x "$LLVM_ROOT/bin/$1" ]]; then echo "$LLVM_ROOT/bin/$1"
  elif command -v "$1" &>/dev/null; then command -v "$1"
  else echo "$0: can't find $1" >&2; exit 1
  fi
}
CC="$(tool clang)"
CXX="$(tool clang++)"
PROFDATA="$(tool llvm-profdata)"
LLVMCOV="$(tool llvm-cov)"

COV_FLAGS="-fprofile-instr-generate -fcoverage-mapping"

mkdir -p "$BUILD_DIR"
BUILD_DIR="$(cd "$BUILD_DIR" && pwd)"
OUT_DIR="$BUILD_DIR/coverage"
RAW_DIR="$BUILD_DIR/profraw"

if [[ "${SKIP_BUILD:-0}" != 1 ]]; then
  cmake -G Ninja -S "$SRC_DIR" -B "$BUILD_DIR" \
    -DBUILD_TV=1 \
    -DENABLE_ASLP=OFF \
    -DCMAKE_BUILD_TYPE=Release \
    -DLLVM_DIR="$LLVM_ROOT/lib/cmake/llvm" \
    -DCMAKE_C_COMPILER="$CC" \
    -DCMAKE_CXX_COMPILER="$CXX" \
    -DCMAKE_C_FLAGS="$COV_FLAGS" \
    -DCMAKE_CXX_FLAGS="$COV_FLAGS" \
    -DCMAKE_EXE_LINKER_FLAGS="$COV_FLAGS" \
    -DCMAKE_SHARED_LINKER_FLAGS="$COV_FLAGS" \
    -DCMAKE_MODULE_LINKER_FLAGS="$COV_FLAGS" \
    "$@"
  ninja -C "$BUILD_DIR"

  # same hack as build.sh: a broken alivecc/alive++ just fails tests
  if ! "$BUILD_DIR"/alivecc --version >/dev/null 2>&1; then
    echo "$0: removing non-functional alivecc/alive++" >&2
    rm -f "$BUILD_DIR"/alivecc "$BUILD_DIR"/alive++
  fi
fi

# Fresh profiles every run, so the report reflects exactly this test run.
rm -rf "$RAW_DIR" "$OUT_DIR"
mkdir -p "$RAW_DIR" "$OUT_DIR"

# The suite spawns thousands of processes. %8m gives each instrumented binary
# a pool of 8 files that processes merge into online, instead of one file per
# process; %p would also work but costs a lot of disk.
export LLVM_PROFILE_FILE="$RAW_DIR/%8m.profraw"

echo "$0: running 'ninja $TEST_TARGET' with coverage..." >&2
set +e
ninja -C "$BUILD_DIR" "$TEST_TARGET"
TEST_STATUS=$?
set -e
unset LLVM_PROFILE_FILE
if [[ $TEST_STATUS != 0 ]]; then
  echo "$0: WARNING: 'ninja $TEST_TARGET' exited with status $TEST_STATUS; generating reports anyway" >&2
fi

shopt -s nullglob
RAW_FILES=("$RAW_DIR"/*.profraw)
if (( ${#RAW_FILES[@]} == 0 )); then
  echo "$0: no .profraw files were produced in $RAW_DIR" >&2
  exit 1
fi

PROFILE="$OUT_DIR/alive2.profdata"
"$PROFDATA" merge -sparse -o "$PROFILE" "${RAW_FILES[@]}"

# Every instrumented binary the tests might have run: executables in the build
# dir plus the opt plugin. llvm-cov wants the first one bare and the rest
# after -object.
OBJECTS=()
for f in "$BUILD_DIR"/* "$BUILD_DIR"/tv/*.so; do
  [[ -f "$f" ]] && file -b "$f" | grep -q '^ELF' || continue
  OBJECTS+=("$f")
done
OBJ_ARGS=("${OBJECTS[0]}")
for f in "${OBJECTS[@]:1}"; do OBJ_ARGS+=(-object "$f"); done

# Report only on Alive2's own sources: drop LLVM/system headers and anything
# generated or fetched into a build directory.
IGNORE='^/usr/|^'"$LLVM_ROOT"'/|/llvm-project|/build[^/]*/|/_deps/'
COMMON=(-instr-profile="$PROFILE" -ignore-filename-regex="$IGNORE")

"$LLVMCOV" show "${OBJ_ARGS[@]}" "${COMMON[@]}" \
  -format=html -output-dir="$OUT_DIR/html" \
  -show-line-counts-or-regions -show-branches=count \
  -show-instantiations=false -project-title=Alive2 \
  -Xdemangler=c++filt -Xdemangler=-n

"$LLVMCOV" report "${OBJ_ARGS[@]}" "${COMMON[@]}" > "$OUT_DIR/summary.txt"
"$LLVMCOV" export "${OBJ_ARGS[@]}" "${COMMON[@]}" -format=text > "$OUT_DIR/coverage.json"
"$LLVMCOV" export "${OBJ_ARGS[@]}" "${COMMON[@]}" -format=lcov > "$OUT_DIR/coverage.lcov"

echo
tail -n 1 "$OUT_DIR/summary.txt"
echo
echo "HTML:    $OUT_DIR/html/index.html"
echo "Summary: $OUT_DIR/summary.txt"
echo "JSON:    $OUT_DIR/coverage.json"
echo "LCOV:    $OUT_DIR/coverage.lcov"

exit $TEST_STATUS
