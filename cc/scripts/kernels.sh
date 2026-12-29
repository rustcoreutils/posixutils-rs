#!/usr/bin/env bash
# SPDX-License-Identifier: MIT
# Linux x86-64. Compare the same C kernels using a common GCC driver.
set -euo pipefail
old=$(realpath "${1:?path to previous c17}")
new=$(realpath "${2:?path to candidate c17}")
work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT
cd "$work"
cat >driver.c <<'EOF'
#include <stdio.h>
#include <time.h>
extern unsigned kernel(const unsigned *, unsigned);
static unsigned a[65536];
int main(void) {
    for (unsigned i = 0; i < 65536; i++) a[i] = i * 2654435761u;
    for (unsigned n = 8192; n <= 65536; n *= 2) {
        unsigned sum = 0;
        clock_t t = clock();
        for (int j = 0; j < 1024; j++) sum = 33u * sum + kernel(a, n) + j;
        double seconds = (double)(clock() - t) / CLOCKS_PER_SEC;
        printf("%u %u %u %.6f\n", n, sum, kernel(a, n), seconds);
    }
}
EOF
gcc -O2 -c driver.c
for kernel in hash count index; do
    case $kernel in
        hash) body='s = (s ^ a[i]) * 16777619u;' ;;
        count) body='s += a[i] > 123456789u;' ;;
        index) body='s += a[a[i] & (n-1)];' ;;
    esac
    echo "unsigned kernel(const unsigned *a, unsigned n) {
        unsigned s = 1;
        for (unsigned i=0; i<n; i++) { $body }
        return s;
    }" >kernel.c
    for compiler in gcc "$old" "$new"; do
        echo "$kernel $compiler"
        "$compiler" -O2 -fstack-usage -c kernel.c -o kernel.o
        cat kernel.su
        size -A kernel.o
        objdump -d --no-show-raw-insn kernel.o
        gcc driver.o kernel.o -o run
        for _ in 1 2 3; do
            ./run >timing.txt
            cat timing.txt
            cut -d' ' -f1-3 timing.txt >values
            if [[ ! -e expected ]]; then cp values expected; fi
            diff -u expected values
        done
        rm kernel.su kernel.o
    done
    rm expected
done
