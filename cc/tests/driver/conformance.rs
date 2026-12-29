//
// Copyright (c) 2025-2026 Jeff Garzik
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//

// Observable contracts for the inventory in cc/conformance.md.
use super::{run_exe, s, WorkDir};
use crate::common::{compile_and_run_everywhere, run_c17};
use std::process::Command;

#[test]
fn definitions_and_include_order() {
    let w = WorkDir::new("definitions");
    // Exactly 256 eight-byte definitions. Use every name in the result.
    let mut cmd = Command::new(env!("CARGO_BIN_EXE_c17"));
    let mut src =
        String::from("#include <first.h>\n#include <last.h>\nint main(void) { return first + last");
    for i in 0..256 {
        cmd.arg("-D").arg(format!("VAL{i:03}=1"));
        src.push_str(&format!(" + VAL{i:03}"));
    }
    src.push_str(" != 259; }\n");
    for i in 0..10 {
        let dir = w.join(&format!("dir{i}"));
        std::fs::create_dir(&dir).unwrap();
        cmd.arg("-I").arg(dir);
    }
    w.write("dir8/first.h", "#define first 1\n");
    w.write("dir9/first.h", "#error wrong search order\n");
    w.write("dir9/last.h", "#define last 2\n");
    let exe = w.join("defs");
    let out = cmd
        .arg(w.write("defs.c", &src))
        .arg("-o")
        .arg(&exe)
        .output()
        .unwrap();
    assert!(
        out.status.success(),
        "{}",
        String::from_utf8_lossy(&out.stderr)
    );
    assert_eq!(run_exe(&exe), 0);

    let undef = w.write(
        "undef.c",
        "#ifdef X\n#error X remains defined\n#endif\nint x;\n",
    );
    for flags in [["-U", "X", "-D", "X"], ["-D", "X", "-U", "X"]] {
        let r = run_c17(&[flags[0], flags[1], flags[2], flags[3], "-E", &s(&undef)]);
        assert!(r.success, "{}", r.stderr);
    }
}

#[cfg(target_os = "linux")]
#[test]
fn shared_object_and_executable_mode() {
    use std::os::unix::fs::PermissionsExt;
    let w = WorkDir::new("posix_shared");
    let src = w.write(
        "lib.c",
        "int value = 41; int answer(void) { return value + 1; }\n",
    );
    let obj = w.join("lib.o");
    let r = run_c17(&["-G", "-c", &s(&src), "-o", &s(&obj)]);
    assert!(r.success, "{}", r.stderr);
    let lib = w.join("libc17probe.so");
    let r = run_c17(&["-G", &s(&obj), "-o", &s(&lib)]);
    assert!(r.success, "{}", r.stderr);
    let user = w.write(
        "user.c",
        "int answer(void); int main(void) {return answer()!=42;}\n",
    );
    let exe = w.join("user");
    // Set umask in a child only. The test process runs other links in parallel.
    let mut cmd = Command::new("sh");
    cmd.args([
        "-c",
        "umask 027 && exec \"$@\"",
        "mask",
        env!("CARGO_BIN_EXE_c17"),
    ])
    .args(["-B", "dynamic"])
    .arg(user);
    for i in 0..9 {
        cmd.arg("-L").arg(w.join(&format!("unused{i}")));
    }
    let out = cmd
        .arg("-L")
        .arg(w.path())
        .arg("-R")
        .arg(w.path())
        .args(["-l", "c17probe", "-o"])
        .arg(&exe)
        .output()
        .unwrap();
    assert!(
        out.status.success(),
        "{}",
        String::from_utf8_lossy(&out.stderr)
    );
    assert_eq!(exe.metadata().unwrap().permissions().mode() & 0o777, 0o750);
    assert_eq!(run_exe(&exe), 0);
}

#[cfg(target_os = "linux")]
#[test]
fn hosted_headers_twice() {
    let w = WorkDir::new("headers_twice");
    // Each translation unit starts with a fresh macro environment.
    let headers = "assert complex ctype errno fenv float inttypes iso646 limits locale math \
        setjmp signal stdalign stdarg stdatomic stdbool stddef stdint stdio stdlib \
        stdnoreturn string tgmath time uchar wchar wctype";
    for h in headers.split_whitespace() {
        let src = w.write(
            "header.c",
            &format!("#include <{h}.h>\n#include <{h}.h>\nint probe;\n"),
        );
        let r = run_c17(&["-fsyntax-only", &s(&src)]);
        assert!(r.success, "{h}.h: {}", r.stderr);
    }
}

// C17 7.26 is conditional. The separate macro test checks header discovery.
#[cfg(target_os = "linux")]
#[test]
fn advertised_threads() {
    let w = WorkDir::new("threads");
    let src = w.write(
        "thread.c",
        r#"
#ifndef __STDC_NO_THREADS__
#include <threads.h>
#include <threads.h>
static int worker(void *p) {return *(int *)p + 1;}
int main(void) {
    int n = 41, result;
    thrd_t t;
    if (thrd_create(&t, worker, &n) != thrd_success) return 1;
    return thrd_join(t, &result) != thrd_success || result != 42;
}
#else
int main(void) {return 0;}
#endif
"#,
    );
    let exe = w.join("thread");
    let r = run_c17(&["-O2", &s(&src), "-l", "pthread", "-o", &s(&exe)]);
    assert!(r.success, "{}", r.stderr);
    assert_eq!(run_exe(&exe), 0);
}

#[cfg(target_os = "linux")]
#[test]
fn library_interfaces() {
    let w = WorkDir::new("library_calls");
    for (lib, header, body) in [
        (
            "c",
            "stdlib",
            "char *end; long (*volatile f)(const char *,char **,int) = &strtol;
            return f(\"42x\", &end, 10) != 42 || *end != 'x';",
        ),
        (
            "m",
            "math",
            "double (*volatile f)(double) = &sqrt; return f(49.0) != 7.0;",
        ),
        (
            "rt",
            "time",
            "struct timespec t; return clock_gettime(CLOCK_REALTIME, &t) ||
            t.tv_nsec < 0 || t.tv_nsec >= 1000000000;",
        ),
        (
            "xnet",
            "arpa/inet",
            "uint16_t (*volatile f)(uint16_t) = &htons;
            return ntohs(f(0x1234)) != 0x1234;",
        ),
        (
            "pthread",
            "pthread",
            "return !pthread_equal(pthread_self(), pthread_self());",
        ),
    ] {
        let source = format!(
            "#define _POSIX_C_SOURCE 200809L\n#include <{header}.h>\nint main(void) {{ {body} }}\n"
        );
        let src = w.write("test.c", &source);
        let exe = w.join("test");
        let r = run_c17(&["-O", "1", &s(&src), "-l", lib, "-o", &s(&exe)]);
        assert!(r.success, "-l {lib}: {}", r.stderr);
        assert_eq!(run_exe(&exe), 0, "-l {lib}");
    }
}

#[test]
fn hosted_execution() {
    compile_and_run_everywhere(
        "hosted_execution",
        r#"
#define NDEBUG
#include <assert.h>
static int checks;
static void disabled(void) { assert(++checks); }
#undef NDEBUG
#include <assert.h>
#include <ctype.h>
#include <locale.h>
#include <stddef.h>
#include <stdlib.h>
#include <string.h>
static int cmp(const void *a, const void *b) {
    int x = *(const int *)a, y = *(const int *)b;
    return (x > y) - (x < y);
}
int main(int argc, char **argv) {
    if (argc < 0 || argv[argc] != NULL) return 1;
    disabled();
    assert(++checks);
    if (checks != 1) return 4;
    if (toupper('a') != 'A' || strcmp(localeconv()->decimal_point, ".")) return 5;
    int a[] = {3, 1, 2};
    void (*volatile sort)(void *, size_t, size_t,
        int (*)(const void *, const void *)) = &qsort;
    sort(a, 3, sizeof *a, cmp);
    if (a[0] != 1 || a[1] != 2 || a[2] != 3) return 2;
    char s[] = "abcd";
    if (memmove(s + 1, s, 3) != s + 1 || strcmp(s, "aabc")) return 3;
}
"#,
    );
}

#[test]
fn inline_and_object_identity() {
    let w = WorkDir::new("inline_identity");
    let def = w.write("def.c", "int count; int inc(int n) {return n + 1;}\n");
    let user = w.write(
        "use.c",
        "extern int count; inline int inc(int n) {return n + 1;}
        int *address(void) {return &count;}
        int next(void) {return inc(count);}\n",
    );
    let main = w.write(
        "main.c",
        "extern int count; int *address(void); int next(void);
        int main(void) {count = 41; return address() != &count || next() != 42;}\n",
    );
    let exe = w.join("identity");
    for level in ["0", "1", "2"] {
        let r = run_c17(&["-O", level, &s(&user), &s(&main), &s(&def), "-o", &s(&exe)]);
        assert!(r.success, "{}", r.stderr);
        assert_eq!(run_exe(&exe), 0);
    }
}

#[test]
fn target_choices() {
    let w = WorkDir::new("choices");
    for (target, unsigned, mant, bytes) in [
        ("x86_64-linux-gnu", 0, 64, 16),
        ("aarch64-linux-gnu", 1, 113, 16),
        ("aarch64-apple-darwin", 0, 53, 8),
    ] {
        let src = w.write(
            "choices.c",
            &format!(
                r#"
_Static_assert(__STDC__ && __STDC_HOSTED__ && __STDC_VERSION__ == 201710L, "C17");
_Static_assert(sizeof(int) == 4 && sizeof(long) == 8 && sizeof(void *) == 8, "LP64");
_Static_assert(__CHAR_BIT__ == 8 && ((char)-1 > 0) == {unsigned}, "char");
_Static_assert((-3 >> 1) == -2 && (signed char)255 == -1, "signed operations");
_Static_assert(sizeof(long double) == {bytes} && __LDBL_MANT_DIG__ == {mant}, "FP");
_Static_assert(_Alignof(long double) == {bytes}, "alignment");
_Static_assert('A' == 65 && sizeof(u8"\u00e9") == 3, "encoding");
int probe;
"#
            ),
        );
        let r = run_c17(&[
            "--target",
            target,
            "-S",
            &s(&src),
            "-o",
            &s(&w.join("choices.s")),
        ]);
        assert!(r.success, "{target}: {}", r.stderr);
    }
}

#[test]
fn failed_input_preserves_output() {
    let w = WorkDir::new("no_partial_link");
    let bad = w.write("bad.c", "#error bad_operand\n");
    // The remaining operand alone would link successfully.
    let good = w.write("good.c", "int main(void) {return 0;}\n");
    let exe = w.write("out", "existing output");
    let r = run_c17(&[&s(&bad), &s(&good), "-o", &s(&exe)]);
    assert!(
        !r.success && r.stderr.contains("bad_operand"),
        "{}",
        r.stderr
    );
    assert_eq!(std::fs::read(exe).unwrap(), b"existing output");
}

// The Linux x86-64 binary includes all the platform-gated IDs in the index.
#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
#[test]
fn inventory_test_ids_resolve() {
    let listing = Command::new(std::env::current_exe().unwrap())
        .arg("--list")
        .output()
        .unwrap();
    assert!(listing.status.success());
    let text = String::from_utf8(listing.stdout).unwrap();
    let ids: std::collections::HashSet<_> = text
        .lines()
        .filter_map(|line| line.strip_suffix(": test"))
        .collect();
    let inventory = include_str!("../../conformance.md");
    let mut checked = 0;
    for table in inventory.split("\n\n") {
        let mut lines = table.lines();
        let header = lines.next().unwrap_or_default();
        let Some(column) = header.split('|').position(|cell| cell.trim() == "Test ID") else {
            continue;
        };
        for row in lines.skip(1) {
            let id = row.split('|').nth(column).unwrap().trim().trim_matches('`');
            assert!(ids.contains(id), "unknown integration test {id} in {row}");
            checked += 1;
        }
    }
    assert!(checked > 0, "no test IDs found in the inventory");
}

#[test]
fn strict_extension_diagnostics() {
    let w = WorkDir::new("strict_diag");
    let asm = w.join("bad.s");
    for (src, text) in [
        ("int a[0];", "zero-size"),
        ("int a = 0b101;", "binary constants"),
        ("int f(void){return 1i;}", "imaginary literal"),
        ("int a;;", "extra semicolons"),
        ("struct A {};", "empty structs"),
        ("struct A {int a;;};", "empty member"),
        ("int f(void){return sizeof(void);}", "'sizeof'"),
        ("int f(void){return sizeof(f);}", "'sizeof'"),
        ("int f(void){return ({1;});}", "statement expressions"),
        ("int f(int i){return i ?: 1;}", "middle operand"),
        ("int a[2] = {};", "empty initializer"),
        ("int a[2] = {[0 ... 1]=1};", "range designators"),
        (
            "int f(int i){switch(i){case 1 ... 3: return 1;}return 0;}",
            "case ranges",
        ),
        ("int f(void *p){goto *p;}", "computed goto"),
        ("void f(void){here: (void)&&here;}", "address of a label"),
        ("_Static_assert(1);", "requires a message"),
        ("int n = _Alignof(void);", "'_Alignof'"),
        ("int n = _Alignof(1);", "type name"),
    ] {
        let file = w.write("bad.c", &format!("\n{src}\n"));
        for phase in ["-fsyntax-only", "-S"] {
            let check = |mode: &[&str]| {
                let mut args = mode.to_vec();
                let (path, out) = (s(&file), s(&asm));
                args.extend([phase, &path, "-o", &out]);
                run_c17(&args)
            };
            let plain = check(&[]);
            assert!(
                plain.success && plain.stderr.is_empty(),
                "{src}: {}",
                plain.stderr
            );
            let warning = check(&["--strict"]);
            assert!(
                warning.success
                    && warning.stderr.contains("bad.c:2:")
                    && warning.stderr.contains("warning:")
                    && warning.stderr.contains(text),
                "{src}: {}",
                warning.stderr
            );
            let error = check(&["--strict", "-pedantic-errors"]);
            assert!(
                !error.success
                    && error.stderr.contains("bad.c:2:")
                    && error.stderr.contains("error:")
                    && error.stderr.contains(text),
                "{src}: {}",
                error.stderr
            );
        }
    }
    w.write("compat.h", "struct S { int n, a[0]; };\n");
    let good = w.write("good.c", "#include <compat.h>\n_Static_assert(sizeof(int) > 0, \"int\");\nint a[1] = {0};\nint f(void){return (a[0] ? 1 : 0); }\n");
    let r = run_c17(&[
        "--strict",
        "-pedantic-errors",
        "-isystem",
        &s(w.path()),
        "-fsyntax-only",
        &s(&good),
    ]);
    assert!(r.success && r.stderr.is_empty(), "{}", r.stderr);
}

#[cfg(unix)]
#[test]
fn generator_library_fallback() {
    use std::os::unix::fs::PermissionsExt;
    let w = WorkDir::new("generator_libs");
    // Exercise both archives even on hosts that ship libfl or liby.
    let cc = w.write(
        "cc-probe",
        r#"#!/bin/sh
case "$1" in
    -print-file-name=lib[ly].*) echo "${1#*=}" ;;
    *) exec cc "$@" ;;
esac
"#,
    );
    std::fs::set_permissions(&cc, std::fs::Permissions::from_mode(0o755)).unwrap();
    let exe = w.join("program");
    let link = |source: &str, flags: &[&str]| {
        let result = Command::new(env!("CARGO_BIN_EXE_c17"))
            .env("C17_HOST_CC", &cc)
            .current_dir(w.path())
            .arg(w.write("test.c", source))
            .args(flags)
            .arg("-o")
            .arg(&exe)
            .output()
            .unwrap();
        assert!(result.status.success(), "{result:?}");
        Command::new(&exe).output().unwrap()
    };
    let both = r#"
#include <stdio.h>
int yywrap(void);
int yylex(void) { puts("lex"); return yywrap() != 1; }
int yyparse(void) { puts("yacc"); return yywrap() != 1; }
"#;
    for (order, want) in [(["-ly", "-ll"], "yacc\n"), (["-ll", "-ly"], "lex\n")] {
        let r = link(both, &order);
        assert!(r.status.success());
        assert_eq!(r.stdout, want.as_bytes());
    }
    let own = r#"
void yyerror(const char *);
int yywrap(void) { return 42; }
int main(void) { yyerror("message %s"); return yywrap() != 42; }
"#;
    let r = link(own, &["-ly", "-ll"]);
    assert!(r.status.success());
    assert_eq!(r.stderr, b"message %s\n");
    let lib = w.write("hook.c", "void yyerror(const char *s) { (void)s; }\n");
    let obj = w.join("hook.o");
    assert!(run_c17(&["-c", &s(&lib), "-o", &s(&obj)]).success);
    assert!(Command::new("ar")
        .arg("rcs")
        .arg(w.join("liby.a"))
        .arg(obj)
        .status()
        .unwrap()
        .success());
    let r = link(own, &["-L.", "-ly"]);
    assert!(r.status.success() && r.stderr.is_empty(), "{r:?}");
}
