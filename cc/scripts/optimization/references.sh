#!/usr/bin/env bash
# SPDX-License-Identifier: MIT
# Capture the review corpus with the pinned references or a candidate c17.
set -euo pipefail
export LC_ALL=C
compilers=(gcc clang)
if [[ ${1:-} == --candidate && $# -ge 2 ]]; then
    candidate=$(realpath -- "$2")
    compilers=(c17)
    shift 2
fi
if (( $# > 1 )) || [[ ${1:-} == --candidate ]]; then
    echo "usage: $0 [--candidate C17] [NEW_DIRECTORY]" >&2
    exit 2
fi
if (( $# )); then dest=$(realpath -m -- "$1"); fi
cd "$(dirname "$0")"
out=$(mktemp -d)
trap 'rm -rf "$out"' EXIT
flags=(-std=c17 -O2 -fno-pie -fno-stack-protector -ffp-contract=off)
for cpu in x86_64 aarch64; do
    if [[ $cpu == x86_64 ]]; then
        gcc=gcc
        march=x86-64
        runner=()
    else
        gcc=aarch64-linux-gnu-gcc
        march=armv8-a
        runner=(qemu-aarch64-static -L /usr/aarch64-linux-gnu)
    fi
    for kind in "${compilers[@]}"; do
        base=$out/$cpu-$kind
        if [[ $kind == c17 ]]; then
            cc=("$candidate" --target="$cpu-linux-gnu")
            trace=()
        elif [[ $kind == gcc ]]; then
            cc=("$gcc")
            pin='13.3.0-6ubuntu2~24.04.2'
            trace=(-fdump-passes)
            if [[ $cpu == x86_64 ]]; then cc+=(-fcf-protection=none); fi
        else
            cc=(clang -fno-addrsig --target="$cpu-linux-gnu")
            pin='18.1.3 (1ubuntu1)'
            trace=(-Xclang -fdebug-pass-manager -mllvm -debug-pass=Structure)
        fi
        if [[ $kind != c17 ]]; then
            version=$("${cc[@]}" --version)
            echo "${version%%$'\n'*}"
            [[ ${version%%$'\n'*} == *"$pin"* ]] ||
                { echo "expected $pin" >&2; exit 1; }
        fi
        cc+=("${flags[@]}" -march="$march")
        "${cc[@]}" "${trace[@]}" -S cases.c -o "$base.s" 2>"$base.log" ||
            { tail "$base.log"; exit 1; }
        "$gcc" -std=c17 -O0 -no-pie check.c "$base.s" -lm -o "$base"
        "${runner[@]}" "$base"
        echo "$cpu $kind passed"
    done
done
if [[ $# == 1 ]]; then
    mkdir -- "$dest"
    cp "$out"/*.{s,log} "$dest/"
fi
