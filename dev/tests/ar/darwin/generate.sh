#!/bin/sh
# Regenerate the Mach-O fixtures of this directory: four small objects and
# the archives llvm-ar makes of them, which the tests compare ar's own
# output against. This needs clang and llvm-ar; the tests need neither --
# they read the committed files.

set -e
cd "$(dirname "$0")"

clang -target arm64-apple-macos11 -c one.c -o one.o
clang -target x86_64-apple-macos11 -c two.c -o two.o
clang -target arm64-apple-macos11 -c nosym.c -o nosym.o
clang -target arm64-apple-macos11 -fcommon -c kinds.c -o kinds.o

# The text members the tests write for themselves.
printf 'abc' > t3.txt
printf '12345678' > t8.txt
: > t0.txt

rm -f mix.correct.a nosym.correct.a kinds.correct.a
llvm-ar --format=darwin rcD mix.correct.a one.o t3.txt two.o t8.txt t0.txt
llvm-ar --format=darwin rcD nosym.correct.a nosym.o
llvm-ar --format=darwin rcD kinds.correct.a kinds.o

rm t3.txt t8.txt t0.txt
