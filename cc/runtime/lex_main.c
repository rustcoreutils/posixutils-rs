// SPDX-License-Identifier: MIT
int yylex(void);

int main(int argc, char **argv)
{
    (void)argc;
    (void)argv;
    return yylex();
}
