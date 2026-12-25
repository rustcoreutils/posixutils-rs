//
// Copyright (c) 2025-2026 Jeff Garzik
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//
// The <string.h> and <stdio.h> functions c17 knows by prototype
//
// A call to one stays a call, recognised by what the program called; the
// optimizer then computes its result where the arguments decide it:
// `strlen("abc")` is 3, `strchr(s, 'o')` of a known `s` is an offset into
// it, and `strcmp(p, "")` is the first byte of `p`.
//

// The assembly cases are unit tests in cc/tests/builtins/string_fold_asm.rs.

use crate::common::{compile_and_run, compile_and_run_aarch64};

/// `__builtin_puts`, `__builtin_putchar` and `__builtin_printf` need no
/// declaration of the library function: gcc knows each one's prototype, and
/// so does c17, which declares it from the table rather than guessing -- so
/// the `int` argument of `putchar` is converted, and the result comes back
/// as the `int` it is.
#[test]
fn builtin_stdio_calls_need_no_header() {
    let code = r#"
int main(void) {
    if (__builtin_putchar('A') != 'A') return 1;
    if (__builtin_putchar(0x142) != 0x42) return 2;
    if (__builtin_puts("") < 0) return 3;
    if (__builtin_printf("%d%s\n", 7, "x") != 3) return 4;
    if (__builtin_strlen("abcd") != 4) return 5;
    return 0;
}
"#;
    assert_eq!(compile_and_run("builtin_stdio_no_header", code, &[]), 0);
}

/// What `<string.h>` declares, spelled out: the aarch64 programs are built
/// without the target's headers.
const PROTOTYPES: &str = "typedef unsigned long size_t;\n\
    size_t strlen(const char *);\n\
    size_t strnlen(const char *, size_t);\n\
    int strcmp(const char *, const char *);\n\
    int strncmp(const char *, const char *, size_t);\n\
    int memcmp(const void *, const void *, size_t);\n\
    char *strchr(const char *, int);\n\
    char *strrchr(const char *, int);\n\
    char *index(const char *, int);\n\
    char *rindex(const char *, int);\n\
    void *memchr(const void *, int, size_t);\n\
    char *strstr(const char *, const char *);\n\
    char *strpbrk(const char *, const char *);\n\
    size_t strcspn(const char *, const char *);\n";

/// Every fold, checked against the answer the library gives, with inputs
/// the optimizer can see and inputs it cannot.
fn values_program() -> String {
    let mut src = String::from(PROTOTYPES);
    src.push_str(
        r#"
static const char cbar[] = "Hello, World!";
static const char cbaz[] = "hello, world?";
static const char larger[20] = "short string";
char buf[8] = "hi";
volatile int vk = 1, vx = 6, v2 = 2, v9 = 9;
static int effects;
static const char *bump(const char *p) { effects++; return p; }

int main(void) {
    const char *const s = "hello world";
    const char *foo = cbar;
    int x = vx;

    /* strlen: constant, through a choice, and less an unknown offset. */
    if (strlen("hello") != 5) return 1;
    if (strlen(vk ? "foo" : "bar") != 3) return 2;
    if (strlen(cbar + (x & 7)) != 7) return 3;
    if (strlen(&cbar[6]) != 7 || strlen(larger) != 12) return 4;
    for (int i = 0; i < 4; ++i)
        foo = i == vk ? "HELLO, WORLD!" : i == vk + 1 ? cbaz : cbar;
    if (strlen(foo) != 13) return 5;
    if (strnlen("123", v2) != 2 || strnlen("123", v9) != 3) return 6;
    if (strnlen("123", 1) != 1 || strnlen("", 5) != 0) return 7;

    /* Comparisons, including an unsigned byte and an empty string. */
    if (strcmp("abc", "abd") >= 0 || strcmp("abc", "abc") != 0) return 10;
    if (strcmp("\xff", "a") <= 0) return 11;
    if (strcmp(buf, "") <= 0 || strcmp("", buf) >= 0) return 12;
    if (strcmp(s, s) != 0) return 13;
    if (strncmp(buf, "hx", 1) != 0 || strncmp(buf, "hx", 2) >= 0) return 14;
    if (strncmp(bump(buf), bump(s), 0) != 0 || effects != 2) return 15;
    if (memcmp("abcd", "abce", 4) >= 0 || memcmp("ab\0c", "ab\0d", 3) != 0) return 16;
    if (memcmp(buf, buf + 1, 1) >= 0) return 17;
    if (memcmp(bump(buf), s, 0) != 0 || effects != 3) return 18;

    /* Character searches. */
    if (strchr(s, 'o') != s + 4 || strrchr(s, 'o') != s + 7) return 20;
    if (strchr(s, 'x') || strchr(s, 0) != s + 11) return 21;
    if (strchr(s, 0x16f) != s + 4) return 22;
    if (index("hello", 'z') || rindex(s, 'l') != s + 9) return 23;
    if (strrchr(buf, 0) != buf + 2) return 24;
    if (memchr(s, 'o', 11) != s + 4 || memchr(s, 'w', 2)) return 25;
    if (memchr(s, 0, 12) != s + 11 || memchr(s, 0, 11)) return 26;
    if (memchr("a\xff" "b", 0xff, 3) == 0) return 27;

    /* Substrings and spans. */
    if (strstr(s, "world") != s + 6 || strstr(s, "xyz")) return 30;
    if (strstr(buf, "") != buf || strstr(buf, "i") != buf + 1) return 31;
    if (strpbrk(s, "wd") != s + 6 || strpbrk(buf, "") || strpbrk(buf, "i") != buf + 1) return 32;
    if (strcspn(s, "lo") != 2 || strcspn(buf, "") != 2 || strcspn("", buf) != 0) return 33;
    return 0;
}
"#,
    );
    src
}

#[test]
fn builtins_string_fold_values() {
    let code = values_program();
    for opt in ["-O0", "-O1", "-O2"] {
        let name = format!("string_fold{}", opt.replace('-', "_"));
        assert_eq!(
            compile_and_run(&name, &code, &[opt.to_string()]),
            0,
            "host {opt}"
        );
    }
}

#[test]
fn builtins_string_fold_values_aarch64() {
    let code = values_program();
    for opt in ["-O0", "-O2"] {
        let name = format!("string_fold_a64{}", opt.replace('-', "_"));
        if let Some(rc) = compile_and_run_aarch64(&name, &code, opt) {
            assert_eq!(rc, 0, "aarch64 {opt}");
        }
    }
}

/// Functions reading a local array whose bytes the stores before the call
/// decide, and ones where something else may have written it.
const LOCAL_ARRAYS: &str = r#"
void *memcpy(void *, const void *, size_t);
volatile int vk = 1;

__attribute__((noinline)) static void grow(char *p) { p[1] = 'y'; p[2] = 0; }

size_t by_bytes(void) {
    char str[8];
    char *ptr = str;
    ptr[0] = 'n'; ptr[1] = 't'; ptr[2] = 's'; ptr[3] = '\0';
    return strlen(ptr) + strlen(ptr + 3) + strlen(str + 1);
}
size_t by_word(void) { char s[8]; unsigned v = 0x00636261; memcpy(s, &v, 4); return strlen(s); }
size_t by_word_mid(void) {
    char s[8];
    unsigned v = 0x61626364;
    memcpy(s, &v, 4);
    s[3] = 0;
    return strlen(s + 1);
}
size_t high_byte(void) { char s[4]; s[0] = '\xff'; s[1] = 0; return strnlen(s, 4); }
size_t across_reader(void) {
    char s[4];
    s[0] = 'a'; s[1] = 0;
    size_t n = strlen(s + (vk - 1));
    return n + strlen(s);
}
size_t one_arm(void) { char s[4] = "ab"; if (vk) s[1] = 0; return strlen(s); }
size_t captured(void) { char s[4]; s[0] = 'x'; s[1] = 0; grow(s); return strlen(s); }
size_t vol(void) { volatile char s[4]; s[0] = 'x'; s[1] = 0; return strlen((char *)s); }
size_t unknown_byte(void) { char s[4]; s[0] = 'a'; s[1] = (char)vk; s[2] = 0; return strlen(s); }
size_t in_loop(void) {
    char s[4] = {'a', 'b', 0, 0};
    size_t n = 0;
    for (int i = 0; i < 3; i++) {
        n += strlen(s);
        s[2] = 'c';
    }
    return n;
}
"#;

/// Each function of `LOCAL_ARRAYS` against the length the library finds.
fn local_arrays_program() -> String {
    format!(
        "{PROTOTYPES}{LOCAL_ARRAYS}{}",
        r#"
int main(void) {
    if (by_bytes() != 3 + 0 + 2) return 1;
    if (by_word() != 3) return 2;
    if (by_word_mid() != 2) return 3;
    if (high_byte() != 1) return 4;
    if (across_reader() != 2) return 5;
    if (one_arm() != 1) return 6;
    if (captured() != 2) return 7;
    if (vol() != 1) return 8;
    if (unknown_byte() != 2) return 9;
    if (in_loop() != 2 + 3 + 3) return 10;
    return 0;
}
"#
    )
}

#[test]
fn builtins_string_fold_local_array_values() {
    let code = local_arrays_program();
    for opt in ["-O0", "-O1", "-O2"] {
        let name = format!("string_fold_local{}", opt.replace('-', "_"));
        assert_eq!(
            compile_and_run(&name, &code, &[opt.to_string()]),
            0,
            "host {opt}"
        );
        if opt != "-O1" {
            let name = format!("string_fold_local_a64{}", opt.replace('-', "_"));
            if let Some(rc) = compile_and_run_aarch64(&name, &code, opt) {
                assert_eq!(rc, 0, "aarch64 {opt}");
            }
        }
    }
}
