#!/usr/bin/env bash
# SPDX-License-Identifier: MIT
# Run from Linux x86-64. Capture only into a new directory, never over
# the checked-in observations.
set -euo pipefail
export LC_ALL=C

root=$(cd "$(dirname "$0")/../.." && pwd)
fixtures=$root/cc/scripts/behavior
compiler=$(realpath "${C17:-$root/target/release/c17}")
dest=
if [[ $# == 2 && $1 == --capture ]]; then
    dest=$(realpath -m "$2")
elif (( $# )); then
    echo "usage: $0 [--capture NEW_DIRECTORY]" >&2
    exit 2
fi
qemu=$(command -v qemu-aarch64-static || command -v qemu-aarch64) || {
    echo 'missing AArch64 user emulator' >&2
    exit 2
}
work=$(mktemp -d)
work=$(realpath "$work")
trap 'rm -rf -- "$work"' EXIT
cp "$fixtures"/{sample,reject}.c "$work/"
cd "$work"
mkdir actual

# Diagnostics and program output must agree across all eight builds.
record() {
    if [[ ! -e actual/$1 ]]; then cp "$2" "actual/$1"; fi
    diff -u "actual/$1" "$2"
}

for arch in x86_64 aarch64; do
    runner=()
    linker=(gcc)
    if [[ $arch == aarch64 ]]; then
        runner=("$qemu")
        linker=(aarch64-linux-gnu-gcc -static)
    fi
    for opt in -O0 -O2; do
        for debug in '' -g; do
            name=$arch$opt$debug
            echo "$name"
            flags=("--target=$arch-linux-gnu" "$opt" -S)
            if [[ -n $debug ]]; then flags+=("$debug"); fi

            status=0
            "$compiler" "${flags[@]}" reject.c -o reject.s >out 2>err || status=$?
            [[ $status == 1 && ! -s out && ! -e reject.s ]] || {
                cat out err >&2
                echo "expected rejection with status 1, got $status" >&2
                exit 1
            }
            [[ -s err ]] || { echo 'missing diagnostic' >&2; exit 1; }
            record reject.stderr err

            status=0
            "$compiler" "${flags[@]}" -DBASE=11 sample.c -o "$name.s" >out 2>err || status=$?
            if [[ $status != 0 || -s out || -s err ]]; then cat out err >&2; exit 1; fi
            if [[ -n $debug ]]; then grep -q '^\.section \.debug_info,' "$name.s"; fi
            sed -n '/^score:/,/^\.size score,/p' "$name.s" >"actual/$name.s"
            grep -q '^\.size score,' "actual/$name.s"
            "${linker[@]}" "$name.s" -o program
            timeout 10 "${runner[@]}" ./program >out 2>err || status=$?
            if [[ $status != 0 || -s err ]]; then
                cat out err >&2
                echo "program exited with $status" >&2
                exit 1
            fi
            record program.stdout out
        done
    done
done
if [[ -n $dest ]]; then
    mkdir "$dest"
    cp actual/* "$dest/"
else
    diff -ru "$fixtures/expected" actual
fi
