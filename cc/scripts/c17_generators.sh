#!/usr/bin/env bash
# SPDX-License-Identifier: MIT
# Pass the bin directory of a posixutils installation.
set -euo pipefail
export LC_ALL=C
bin=$(cd "${1:?usage: c17_generators.sh BIN_DIRECTORY}" && pwd)
work=$(mktemp -d)
trap 'rm -rf -- "$work"' EXIT
cd "$work"

# F4, with an application main and the library yyerror.
cat >empty.y <<'Y'
%%
start : ;
%%
int yylex(void) { return 0; }
int main(void) { return yyparse(); }
Y
"$bin/yacc" empty.y
"$bin/c17" y.tab.c -l y -o empty
./empty

cat >scan.l <<'L'
%%
a { return 97; }
%%
L
cat >parse.y <<'Y'
%{
#include <stdio.h>
%}
%%
start : 'a' { puts("parsed"); } ;
%%
Y
"$bin/lex" scan.l
"$bin/yacc" parse.y
# This project's lex can also supply standalone definitions in lex.yy.c.
"$bin/c17" --strict -DYY_NO_DEFAULT_MAIN -DYY_NO_DEFAULT_YYWRAP -c lex.yy.c y.tab.c
"$bin/c17" lex.yy.o -ll -o scanner
./scanner </dev/null
printf a >input
"$bin/c17" y.tab.o lex.yy.o -ly -ll -o parser
./parser <input >out
grep -qx parsed out
# POSIX leaves the yacc main exit status unspecified.
status=0
./parser </dev/null 2>err || status=$?
(( status < 128 ))
grep -qx 'syntax error' err

# Supply all hooks from a separate translation unit.
cat >hooks.c <<'C'
#include <stdio.h>
int yyparse(void);
static int wrapped;
int yywrap(void) { wrapped++; return 1; }
void yyerror(const char *s) { fprintf(stderr, "custom: %s\n", s); }
int main(void) { return yyparse() || wrapped != 1; }
C
"$bin/c17" hooks.c y.tab.o lex.yy.o -ly -ll -o custom
./custom <input >out
grep -qx parsed out
if ./custom </dev/null 2>err; then exit 1; fi
grep -qx 'custom: syntax error' err
