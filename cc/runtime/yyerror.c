// SPDX-License-Identifier: MIT
#include <stdio.h>

void yyerror(const char *message)
{
    fprintf(stderr, "%s\n", message);
}
