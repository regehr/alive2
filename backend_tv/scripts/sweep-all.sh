#!/bin/bash
# Time a full backend-tv sweep for riscv64, then one for aarch64, on all cores.
# Usage: sweep-all.sh [backend-tv-sweep.py options]
# Results go in sweep-<date>/<arch>/ under the current directory.
set -eu

sweep=$(dirname "$(realpath "$0")")/backend-tv-sweep.py
out=sweep-$(date +%Y%m%d-%H%M%S)

for arch in riscv64 aarch64; do
    mkdir -p "$out/$arch"
    echo "=== $arch ==="
    { time "$sweep" --arch "$arch" --out "$out/$arch" -j "$(nproc)" "$@"; } \
        2>&1 | tee "$out/$arch/sweep.txt"
done
