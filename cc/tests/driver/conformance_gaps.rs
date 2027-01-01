//
// Copyright (c) 2025-2026 Jeff Garzik
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//

// Focused regression tests closing remaining open checks in cc/conformance.md.

use super::{run_exe, s, WorkDir};
use crate::common::{compile_and_run_c17_only, compile_and_run_everywhere, run_c17};
use std::process::Command;

#[test]
fn posix_macro_redef_and_nested_includes() {
    let w = WorkDir::new("macro_nested");
    std::fs::create_dir_all(w.join("inc/sub")).unwrap();
    std::fs::create_dir_all(w.join("alt")).unwrap();
    w.write("inc/a.h", "#include \"sub/b.h\"\n");
    w.write("inc/sub/b.h", "#include \"c.h\"\n");
    w.write("inc/sub/c.h", "#define NESTED_VAL 10\n");
    w.write("alt/c.h", "#error wrong c.h chosen\n");

    let src = w.write(
        "main.c",
        r#"
#include "inc/a.h"
#ifdef linux
#error linux was not undefined
#endif
int main(void) {
    return (FOO != 2) || (FLAG != 1) || (NESTED_VAL != 10);
}
"#,
    );
    let exe = w.join("out");
    let r = run_c17(&[
        "-DFOO=1",
        "-DFOO=2",
        "-DFLAG",
        "-Ulinux",
        "-I",
        &s(&w.join("alt")),
        &s(&src),
        "-o",
        &s(&exe),
    ]);
    assert!(r.success, "{}", r.stderr);
    assert_eq!(run_exe(&exe), 0);

    #[cfg(unix)]
    {
        std::fs::create_dir_all(w.join("real_dir")).unwrap();
        w.write("real_dir/sym.h", "#define SYM_OK 7\n");
        std::os::unix::fs::symlink(w.join("real_dir"), w.join("link_dir")).unwrap();
        let sym_src = w.write(
            "sym.c",
            "#include <sym.h>\nint main(void){return SYM_OK != 7;}\n",
        );
        let sym_exe = w.join("sym");
        let r = run_c17(&[
            "-I",
            &s(&w.join("link_dir")),
            &s(&sym_src),
            "-o",
            &s(&sym_exe),
        ]);
        assert!(r.success, "{}", r.stderr);
        assert_eq!(run_exe(&sym_exe), 0);
    }
}

#[test]
fn posix_preprocess_markers_and_i_trigraphs() {
    let w = WorkDir::new("pp_markers");
    let first = w.write("first.c", "int first_sym = 1;\n");
    let second = w.write("second.c", "int second_sym = 2;\n");

    let r = run_c17(&["-E", &s(&first), &s(&second)]);
    assert!(r.success, "{}", r.stderr);
    assert!(r.stdout.contains("# 1 \"") && r.stdout.contains("first.c\""));
    assert!(r.stdout.contains("second.c\""));
    assert!(r.stdout.contains("first_sym") && r.stdout.contains("second_sym"));

    let bad_out = w.join("no_such_dir/out.i");
    let r = run_c17(&["-E", &s(&first), "-o", &s(&bad_out)]);
    assert!(!r.success && !r.stderr.is_empty(), "expected write failure");

    // Phase 1 trigraphs expand on .c under --strict, but must NOT re-expand
    // when compiling an already-preprocessed .i file.
    let tri_c = w.write(
        "tri.c",
        "??=define VAL 42\nint main(void) ??< return VAL != 42; ??>\n",
    );
    let tri_i = w.join("tri.i");
    let r = run_c17(&["--strict", "-E", &s(&tri_c), "-o", &s(&tri_i)]);
    assert!(r.success, "{}", r.stderr);
    let exe = w.join("tri");
    let r = run_c17(&["--strict", &s(&tri_i), "-o", &s(&exe)]);
    assert!(r.success, "{}", r.stderr);
    assert_eq!(run_exe(&exe), 0);

    let lit_i = w.write(
        "lit.i",
        "int main(void) { const char *p = \"??=\"; return p[0] != '?' || p[1] != '?' || p[2] != '='; }\n",
    );
    let lit_exe = w.join("lit");
    let r = run_c17(&["--strict", &s(&lit_i), "-o", &s(&lit_exe)]);
    assert!(r.success, "{}", r.stderr);
    assert_eq!(run_exe(&lit_exe), 0);
}

#[test]
fn posix_object_naming_and_output_errors() {
    let w = WorkDir::new("obj_naming");
    std::fs::create_dir_all(w.join("sub1")).unwrap();
    std::fs::create_dir_all(w.join("sub2")).unwrap();
    w.write("sub1/a.c", "int fn_a(void) { return 20; }\n");
    w.write(
        "sub2/b.c",
        "int fn_a(void); int main(void) { return fn_a() != 20; }\n",
    );

    let out = Command::new(env!("CARGO_BIN_EXE_c17"))
        .current_dir(w.path())
        .args(["-c", "sub1/a.c", "sub2/b.c"])
        .output()
        .unwrap();
    assert!(
        out.status.success(),
        "{}",
        String::from_utf8_lossy(&out.stderr)
    );
    assert!(w.join("a.o").is_file(), "expected a.o in cwd");
    assert!(w.join("b.o").is_file(), "expected b.o in cwd");

    // Replace an existing output executable cleanly.
    let exe = w.join("prog");
    w.write("prog", "stale content");
    let r = run_c17(&[&s(&w.join("a.o")), &s(&w.join("b.o")), "-o", &s(&exe)]);
    assert!(r.success, "{}", r.stderr);
    assert_eq!(run_exe(&exe), 0);

    // Output path pointing at an existing directory must fail cleanly.
    let dir = w.join("existing_dir");
    std::fs::create_dir(&dir).unwrap();
    let r = run_c17(&[&s(&w.join("sub1/a.c")), "-c", "-o", &s(&dir)]);
    assert!(!r.success && !r.stderr.is_empty());

    // TMPDIR cleanup even when compilation fails.
    let tmp = w.join("tmp_err");
    std::fs::create_dir(&tmp).unwrap();
    let bad = w.write("bad.c", "int broken = ;\n");
    let fail = Command::new(env!("CARGO_BIN_EXE_c17"))
        .env("TMPDIR", &tmp)
        .env("LC_ALL", "C")
        .args([&s(&bad), "-o", &s(&w.join("never"))])
        .output()
        .unwrap();
    assert!(!fail.status.success());
    let leftover: Vec<_> = std::fs::read_dir(&tmp).unwrap().collect();
    assert!(leftover.is_empty(), "stray temp files left on error");
}

#[test]
fn posix_opt_zero_and_link_search() {
    let w = WorkDir::new("opt_and_link");

    // -O0 does not fold ordinary local arithmetic; -O2 does.
    let opt_src = w.write(
        "opt.c",
        "int compute(int x) { int a = x + 3; int b = a - 3; return b; }\n",
    );
    let o0 = run_c17(&["-O0", "--dump-ir=optimized-ssa", &s(&opt_src)]);
    let o2 = run_c17(&["-O2", "--dump-ir=optimized-ssa", &s(&opt_src)]);
    assert!(o0.success && o2.success);
    assert!(o0.stdout.contains("add.") && o0.stdout.contains("sub."));
    assert!(!o2.stdout.contains("add.") && !o2.stdout.contains("sub."));

    // Multiple independent diagnostics across operands.
    let err1 = w.write("err1.c", "int x = ;\n");
    let err2 = w.write("err2.c", "int y = ;\n");
    let r = run_c17(&["-c", &s(&err1), &s(&err2)]);
    assert!(!r.success);
    assert!(r.stderr.contains("err1.c") && r.stderr.contains("err2.c"));

    // Competing -L directories and cyclic archive search.
    #[cfg(unix)]
    {
        std::fs::create_dir_all(w.join("lib1")).unwrap();
        std::fs::create_dir_all(w.join("lib2")).unwrap();

        let make_archive = |dir: &str, name: &str, sources: &[(&str, &str)]| {
            let mut objs = Vec::new();
            for (fname, body) in sources {
                let cpath = w.write(&format!("{dir}/{fname}.c"), body);
                let opath = w.join(&format!("{dir}/{fname}.o"));
                let r = run_c17(&["-c", &s(&cpath), "-o", &s(&opath)]);
                assert!(r.success, "{}", r.stderr);
                objs.push(opath);
            }
            let archive = w.join(&format!("{dir}/lib{name}.a"));
            let mut cmd = Command::new("ar");
            cmd.arg("rcs").arg(&archive);
            for obj in &objs {
                cmd.arg(obj);
            }
            assert!(cmd.status().unwrap().success());
            archive
        };

        make_archive("lib1", "pick", &[("p1", "int pick(void) { return 1; }\n")]);
        make_archive("lib2", "pick", &[("p2", "int pick(void) { return 2; }\n")]);
        let pick_main = w.write(
            "pick_main.c",
            "int pick(void); int main(void){return pick();}\n",
        );
        let exe1 = w.join("pick1");
        let exe2 = w.join("pick2");
        let r1 = run_c17(&[
            &s(&pick_main),
            "-L",
            &s(&w.join("lib1")),
            "-L",
            &s(&w.join("lib2")),
            "-lpick",
            "-o",
            &s(&exe1),
        ]);
        let r2 = run_c17(&[
            &s(&pick_main),
            "-L",
            &s(&w.join("lib2")),
            "-L",
            &s(&w.join("lib1")),
            "-lpick",
            "-o",
            &s(&exe2),
        ]);
        assert!(r1.success && r2.success, "{} {}", r1.stderr, r2.stderr);
        assert_eq!(run_exe(&exe1), 1);
        assert_eq!(run_exe(&exe2), 2);

        // Cyclic archive dependencies resolved via repeated -la -lb -la.
        make_archive(
            "lib1",
            "cyca",
            &[
                (
                    "a1",
                    "int from_b(void); int from_a(void) { return from_b() + 1; }\n",
                ),
                ("a2", "int leaf_a(void) { return 40; }\n"),
            ],
        );
        make_archive(
            "lib1",
            "cycb",
            &[(
                "b1",
                "int leaf_a(void); int from_b(void) { return leaf_a() + 1; }\n",
            )],
        );
        let cyc_main = w.write(
            "cyc.c",
            "int from_a(void); int main(void){return from_a() != 42;}\n",
        );
        let cyc_exe = w.join("cyc");
        let r = run_c17(&[
            &s(&cyc_main),
            "-L",
            &s(&w.join("lib1")),
            "-lcyca",
            "-lcycb",
            "-lcyca",
            "-o",
            &s(&cyc_exe),
        ]);
        assert!(r.success, "{}", r.stderr);
        assert_eq!(run_exe(&cyc_exe), 0);
    }
}

#[cfg(target_os = "linux")]
#[test]
fn posix_shared_multiple_rpaths_and_umasks() {
    use std::os::unix::fs::PermissionsExt;
    let w = WorkDir::new("multi_rpath");
    std::fs::create_dir_all(w.join("r1")).unwrap();
    std::fs::create_dir_all(w.join("r2")).unwrap();

    let s1 = w.write("r1/one.c", "int one(void) { return 19; }\n");
    let s2 = w.write("r2/two.c", "int two(void) { return 23; }\n");
    let so1 = w.join("r1/libone.so");
    let so2 = w.join("r2/libtwo.so");
    assert!(run_c17(&["-G", &s(&s1), "-o", &s(&so1)]).success);
    assert!(run_c17(&["-G", &s(&s2), "-o", &s(&so2)]).success);

    let main = w.write(
        "main.c",
        "int one(void); int two(void); int main(void){return one() + two() != 42;}\n",
    );
    for (mask, expected) in [("077", 0o700), ("022", 0o755)] {
        let exe = w.join(&format!("app_{mask}"));
        let out = Command::new("sh")
            .args([
                "-c",
                &format!("umask {mask} && exec \"$@\""),
                "mask",
                env!("CARGO_BIN_EXE_c17"),
            ])
            .args(["-B", "dynamic", "-g", "-s"])
            .arg(&main)
            .args(["-L", &s(&w.join("r1")), "-L", &s(&w.join("r2"))])
            .args(["-R", &s(&w.join("r1")), "-R", &s(&w.join("r2"))])
            .args(["-lone", "-ltwo", "-o", &s(&exe)])
            .output()
            .unwrap();
        assert!(
            out.status.success(),
            "{}",
            String::from_utf8_lossy(&out.stderr)
        );
        assert_eq!(
            exe.metadata().unwrap().permissions().mode() & 0o777,
            expected
        );
        assert_eq!(run_exe(&exe), 0);
    }
}

#[test]
fn c17_trigraph_splicing_and_abnormal_exit() {
    let w = WorkDir::new("tri_exit");
    let src = w.write(
        "tri_splice.c",
        r#"
#include <stddef.h>
#include <stdlib.h>
#include <string.h>
??=define SUM(a, b) ??/
    ((a) + (b))
// comment spliced with trigraph ??/
#error must stay inside comment
static int ran_atexit = 0;
static void on_exit_cb(void) { ran_atexit = 1; }
_Noreturn static void quit_now(int code) { _Exit(code); }
int main(void) ??<
    const char *cat = "A" "B";
    const char *hex = "\x41" "2";
    const char *u8s = u8"hi" "!";
    if (SUM(20, 22) != 42) return 1;
    if (strcmp(cat, "AB") || strcmp(hex, "A2") || strcmp(u8s, "hi!")) return 2;
    if (sizeof(L"a" "b") != 3 * sizeof(wchar_t)) return 3;
    if (atexit(on_exit_cb) != 0) return 4;
    quit_now(42);
??>
"#,
    );
    let exe = w.join("tri_splice");
    let r = run_c17(&[
        "--strict",
        "-pedantic-errors",
        "-O2",
        &s(&src),
        "-o",
        &s(&exe),
    ]);
    assert!(r.success, "{}", r.stderr);
    assert_eq!(run_exe(&exe), 42);
}

#[test]
fn c17_types_composite_vla_and_conversions() {
    compile_and_run_everywhere(
        "c17_types_composite_vla_and_conversions",
        r#"
#include <iso646.h>
#include <limits.h>
#include <math.h>
#include <stdalign.h>
#include <stdbool.h>
#include <stddef.h>
#include <stdint.h>

/* Multiple tentative definitions + composite array type */
extern int shared_arr[];
int shared_arr[4];
int shared_arr[4] = {10, 20, 30, 40};
static int *const addr_const = &shared_arr[2];

struct WithAssert {
    alignas(16) int x;
    _Static_assert(sizeof(int) == 4, "member static assert");
    int y;
};

/* Variably modified prototype merged with definition */
int sum_row(int n, int (*p)[*]);
int sum_row(int n, int (*p)[n]) {
    int total = 0;
    for (int i = 0; i < n; i++) total += (*p)[i];
    return total;
}

static int add_restricted(int *restrict dst, const int *restrict src, int n) {
    int acc = 0;
    for (int i = 0; i < n; i++) {
        dst[i] = src[i] + 1;
        acc += dst[i];
    }
    return acc;
}

int main(void) {
    if (*addr_const != 30) return 1;
    if (alignof(struct WithAssert) < 16) return 2;
    if (offsetof(struct WithAssert, y) < sizeof(int)) return 3;
    if (alignof(max_align_t) < alignof(double)) return 4;

    bool ok = (true and not false) or (1 bitand 0);
    if (!ok) return 5;

    /* Nested _Generic */
    int arr3[3] = {1, 2, 3};
    int g = _Generic(arr3,
        int *: _Generic(arr3[0], int: 7, default: 0),
        default: 0);
    if (g != 7) return 6;

    /* Runtime VLA in loop (stack reclamation, sizeof, and VLA prototype) */
    int vla_sum = 0;
    volatile int vn = 3;
    for (int k = 0; k < 64; k++) {
        int row[vn];
        row[0] = 1;
        row[1] = 2;
        row[2] = 3;
        if (sizeof row != (size_t)vn * sizeof(int)) return 14;
        vla_sum += sum_row(vn, &row);
        if (k == 63) break;
    }
    if (vla_sum != 64 * 6) return 7;

    /* Designator override: C17 6.7.9p19 leaves overridden side effects
       unspecified; c17 drops them like GCC and Clang. */
    int side = 0;
    int over[2] = { [0] = ++side, [0] = 9, [1] = 5 };
    if (over[0] != 9 || over[1] != 5 || side != 0) return 8;

    /* Converted 64-bit switch */
    int64_t big = 0x100000001LL;
    int sw = 0;
    switch (big) {
    case 1LL: sw = 1; break;
    case 0x100000001LL: sw = 2; break;
    default: sw = 3; break;
    }
    if (sw != 2) return 9;

    /* Boundary integer and FP conversions */
    unsigned int umax = (unsigned int)-1;
    if (umax != UINT_MAX) return 10;
    double neg_zero = -0.0;
    if (!signbit(neg_zero)) return 11;
    volatile double d = -123.75;
    if ((int)d != -123) return 12;

    int dst[3];
    if (add_restricted(dst, arr3, 3) != 9) return 13;
    return 0;
}
"#,
    );
}

#[test]
fn c17_strict_diagnostics_and_macro_redef() {
    let w = WorkDir::new("strict_diag_gaps");

    // Identical macro redefinition with different whitespace is allowed.
    let ok_redef = w.write(
        "ok_redef.c",
        "#define M(a, b) (a + b)\n#define M(a,b)   (a  +  b)\nint f(void){return M(1,2);}\n",
    );
    let r = run_c17(&[
        "--strict",
        "-pedantic-errors",
        "-fsyntax-only",
        &s(&ok_redef),
    ]);
    assert!(r.success && r.stderr.is_empty(), "{}", r.stderr);

    // Parameter name change is incompatible and must be diagnosed.
    let bad_redef = w.write(
        "bad_redef.c",
        "#define M(a, b) (a + b)\n#define M(x, y) (x + y)\nint f(void){return M(1,2);}\n",
    );
    let r = run_c17(&["--strict", "-fsyntax-only", &s(&bad_redef)]);
    assert!(
        !r.stderr.is_empty(),
        "expected macro redefinition diagnostic"
    );

    // Forbidden UCN (\u0041 = 'A', basic source char not in $/@/`) in an
    // included header names that header.
    w.write("bad_ucn.h", "int x = '\\u0041';\n");
    let ucn_user = w.write("ucn_user.c", "#include \"bad_ucn.h\"\n");
    let r = run_c17(&["--strict", "-fsyntax-only", &s(&ucn_user)]);
    assert!(
        !r.stderr.is_empty() && r.stderr.contains("bad_ucn.h"),
        "{}",
        r.stderr
    );

    // sizeof(struct Incomplete) and invalid _Atomic targets are rejected.
    for bad in [
        "struct S; int f(void) { return sizeof(struct S); }\n",
        "_Atomic(int[2]) arr;\n",
        "_Atomic(int(void)) fn;\n",
    ] {
        let f = w.write("bad_type.c", bad);
        let r = run_c17(&["--strict", "-fsyntax-only", &s(&f)]);
        assert!(!r.success && !r.stderr.is_empty(), "should reject: {bad}");
    }

    // Inline function referencing file-scope static is diagnosed in both modes;
    // static inline referencing file-scope static is valid.
    let bad_inline = w.write(
        "bad_inline.c",
        "static int secret = 1;\ninline int leak(void) { return secret; }\n",
    );
    for mode in [&[][..], &["--strict"][..]] {
        let mut args = mode.to_vec();
        let path = s(&bad_inline);
        args.extend(["-fsyntax-only", &path]);
        let r = run_c17(&args);
        assert!(
            !r.stderr.is_empty(),
            "expected inline static diagnostic in {mode:?}"
        );
    }
    let ok_inline = w.write(
        "ok_inline.c",
        "static int secret = 1;\nstatic inline int ok(void) { return secret; }\nint use(void){return ok();}\n",
    );
    let r = run_c17(&[
        "--strict",
        "-pedantic-errors",
        "-fsyntax-only",
        &s(&ok_inline),
    ]);
    assert!(r.success && r.stderr.is_empty(), "{}", r.stderr);

    // GNU __extension__ suppresses pedantic extension diagnostics across file
    // scope, struct members, block declarations, for-init, and unary
    // expressions (needed for system headers such as glibc's _Complex_I),
    // without leaking suppression past the marked construct.
    let ext_ok = w.write(
        "ext_ok.c",
        concat!(
            "__extension__ int z[0];\n",
            "struct ExtS { int a; __extension__ int tail[0]; };\n",
            "int f(void) {\n",
            "    __extension__ int local[0];\n",
            "    (void)local;\n",
            "    int acc = 0;\n",
            "    for (__extension__ int i = 0b0; i < 1; i++) {\n",
            "        acc += __extension__ ({ 1; }) + (int)__extension__ 0b10;\n",
            "    }\n",
            "    return acc;\n",
            "}\n",
        ),
    );
    let r = run_c17(&["--strict", "-pedantic-errors", "-fsyntax-only", &s(&ext_ok)]);
    assert!(r.success && r.stderr.is_empty(), "{}", r.stderr);

    let ext_leak = w.write("ext_leak.c", "__extension__ int ok[0];\nint bad[0];\n");
    let r = run_c17(&[
        "--strict",
        "-pedantic-errors",
        "-fsyntax-only",
        &s(&ext_leak),
    ]);
    assert!(
        !r.success && !r.stderr.is_empty(),
        "__extension__ suppression must not leak to following declarations"
    );
}

#[cfg(target_os = "linux")]
#[test]
fn c17_hosted_headers_mixed_and_library_fallbacks() {
    let w = WorkDir::new("mixed_headers");
    let headers = [
        "assert",
        "complex",
        "ctype",
        "errno",
        "fenv",
        "float",
        "inttypes",
        "iso646",
        "limits",
        "locale",
        "math",
        "setjmp",
        "signal",
        "stdalign",
        "stdarg",
        "stdatomic",
        "stdbool",
        "stddef",
        "stdint",
        "stdio",
        "stdlib",
        "stdnoreturn",
        "string",
        "tgmath",
        "time",
        "uchar",
        "wchar",
        "wctype",
    ];
    for rev in [false, true] {
        let mut src = String::new();
        let iter: Vec<_> = if rev {
            headers.iter().rev().copied().collect()
        } else {
            headers.to_vec()
        };
        for h in iter {
            src.push_str(&format!("#include <{h}.h>\n"));
        }
        src.push_str(
            "#if defined(linux) || defined(unix)\n#error unreserved macro leaked\n#endif\nint ok;\n",
        );
        let path = w.write(if rev { "rev.c" } else { "fwd.c" }, &src);
        let r = run_c17(&["--strict", "-pedantic-errors", "-fsyntax-only", &s(&path)]);
        assert!(r.success && r.stderr.is_empty(), "rev={rev}: {}", r.stderr);
    }

    // Macro-suppressed library calls, stdio error/EOF flags, tgmath precisions.
    let runtime_src = r#"
#include <complex.h>
#include <ctype.h>
#include <math.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <tgmath.h>

int main(void) {
    char buf[8] = "hello";
    char dst[8] = {0};
    (memcpy)(dst, buf, 6);
    if ((strlen)(dst) != 5) return 1;
    if ((abs)(-9) != 9) return 2;
    if ((toupper)('z') != 'Z' || !(isspace)(' ')) return 3;
    if ((sqrt)(81.0) != 9.0) return 4;

    /* tgmath dispatch across float, double, long double, and complex */
    float sf = sqrt(4.0f);
    double sd = sqrt(9.0);
    long double sl = sqrt(16.0L);
    double complex sc = sqrt(-4.0 + 0.0 * I);
    if (sf != 2.0f || sd != 3.0 || sl != 4.0L) return 5;
    if (fabs(creal(sc)) > 1e-9 || fabs(cimag(sc) - 2.0) > 1e-9) return 6;

    /* stdio feof / ferror / clearerr */
    FILE *fp = tmpfile();
    if (!fp) return 7;
    if (fgetc(fp) != EOF || !feof(fp)) { fclose(fp); return 8; }
    clearerr(fp);
    if (feof(fp) || ferror(fp)) { fclose(fp); return 9; }
    fclose(fp);
    return 0;
}
"#;
    assert_eq!(
        compile_and_run_c17_only(
            "c17_library_fallbacks",
            runtime_src,
            &["--strict".into(), "-pedantic-errors".into(), "-lm".into()]
        ),
        0
    );
}

#[cfg(target_os = "linux")]
#[test]
fn c17_threads_tls_and_atomics() {
    let w = WorkDir::new("threads_atomics");
    let src = w.write(
        "mt.c",
        r#"
#include <stdatomic.h>
#include <stdbool.h>
#include <stdint.h>

_Static_assert(ATOMIC_INT_LOCK_FREE >= 1, "int atomics lock-free claim");

static _Thread_local int tls_val = 100;
static atomic_int counter = 0;
static atomic_int ready = 0;
static int published = 0;

#ifndef __STDC_NO_THREADS__
#include <threads.h>

static mtx_t lock;
static cnd_t cond;
static once_flag once = ONCE_FLAG_INIT;
static tss_t tss_key;
static int once_calls = 0;
static int signaled = 0;
static int guarded_sum = 0;

static void init_once(void) { once_calls++; }

static int worker(void *arg) {
    int id = *(int *)arg;
    call_once(&once, init_once);
    tls_val += id;
    tss_set(tss_key, (void *)(intptr_t)(id * 10));
    if ((intptr_t)tss_get(tss_key) != id * 10) return 1;
    if (tls_val != 100 + id) return 2;

    for (int i = 0; i < 1000; i++) {
        atomic_fetch_add_explicit(&counter, 1, memory_order_relaxed);
    }

    mtx_lock(&lock);
    guarded_sum += id;
    if (id == 1) {
        published = 77;
        atomic_store_explicit(&ready, 1, memory_order_release);
        signaled = 1;
        cnd_signal(&cond);
    } else {
        while (!signaled) cnd_wait(&cond, &lock);
    }
    mtx_unlock(&lock);

    if (atomic_load_explicit(&ready, memory_order_acquire) != 1) return 3;
    if (published != 77) return 4;
    return 0;
}

int main(void) {
    if (!atomic_is_lock_free(&counter)) return 10;
    if (mtx_init(&lock, mtx_plain) != thrd_success) return 11;
    if (cnd_init(&cond) != thrd_success) return 12;
    if (tss_create(&tss_key, 0) != thrd_success) return 13;

    thrd_t t1, t2;
    int id1 = 1, id2 = 2, r1 = -1, r2 = -1;
    if (thrd_create(&t1, worker, &id1) != thrd_success) return 14;
    if (thrd_create(&t2, worker, &id2) != thrd_success) return 15;
    if (thrd_join(t1, &r1) != thrd_success || r1 != 0) return 16;
    if (thrd_join(t2, &r2) != thrd_success || r2 != 0) return 17;

    int total = atomic_load_explicit(&counter, memory_order_seq_cst);
    tss_delete(tss_key);
    cnd_destroy(&cond);
    mtx_destroy(&lock);

    if (tls_val != 100) return 18;
    if (once_calls != 1) return 19;
    if (guarded_sum != 3 || total != 2000) return 20;
    return 0;
}
#else
int main(void) {
    atomic_fetch_add_explicit(&counter, 5, memory_order_seq_cst);
    return atomic_load(&counter) != 5 || tls_val != 100;
}
#endif
"#,
    );
    let exe = w.join("mt");
    let r = run_c17(&[
        "--strict",
        "-pedantic-errors",
        "-O2",
        &s(&src),
        "-lpthread",
        "-o",
        &s(&exe),
    ]);
    assert!(r.success, "{}", r.stderr);
    assert_eq!(run_exe(&exe), 0);
}
