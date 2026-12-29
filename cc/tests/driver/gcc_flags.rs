//
// Copyright (c) 2025-2026 Jeff Garzik
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//
// gcc driver flags real build systems pass, each of which used to stop c17
// before it compiled anything: `-pedantic`, `-ansi`, `-x LANG`, the `-g`
// levels and formats, and the `-m` flags that choose or tune for a CPU.
// Also the `__PIC__`/`__PIE__` macros, which describe the code generated.
//

use crate::common::{preprocess_text, run_c17};
use std::path::{Path, PathBuf};

/// A scratch directory holding `name` with `content`.
fn scratch(name: &str, content: &str) -> (plib::tmp::TempDir, PathBuf) {
    let dir = plib::tmp::Builder::new()
        .prefix("c17_gcc_flags_")
        .tempdir()
        .expect("tempdir");
    let path = dir.path().join(name);
    std::fs::write(&path, content).expect("write");
    (dir, path)
}

const MAIN: &str = "int main(void) { return 0; }\n";

/// Compile `src` (written as `name`) to an object with `flags`.
fn compile_with(name: &str, src: &str, flags: &[&str]) -> crate::common::C17Run {
    let (dir, path) = scratch(name, src);
    let obj = dir.path().join("out.o");
    let mut args: Vec<&str> = flags.to_vec();
    args.extend(["-c", "-o", obj.to_str().unwrap(), path.to_str().unwrap()]);
    run_c17(&args)
}

#[test]
fn gcc_flags_pedantic_and_ansi_are_accepted() {
    for flags in [
        &["-pedantic"][..],
        &["-pedantic-errors"],
        &["-pedantic", "-pedantic-errors"],
        &["-Wpedantic"],
    ] {
        let r = compile_with("ped.c", MAIN, flags);
        assert!(r.success, "{flags:?}: {}", r.stderr);
    }
    // `-ansi` is `-std=c90`, reported as any older revision is.
    let r = compile_with("ansi.c", MAIN, &["-ansi"]);
    assert!(r.success, "{}", r.stderr);
    assert!(r.stderr.contains("'-std=c90' ignored"), "{}", r.stderr);
}

#[test]
fn gcc_flags_x_selects_the_language() {
    // A header compiled as C.
    let r = compile_with("hdr.h", MAIN, &["-x", "c"]);
    assert!(r.success, "{}", r.stderr);
    let r = compile_with("hdr.h", MAIN, &["-xc"]);
    assert!(r.success, "{}", r.stderr);

    // Assembly that needs the preprocessor, under a suffix that says neither.
    let r = compile_with(
        "code.asm",
        "#define NAME c17_x_sym\n.globl NAME\nNAME:\n    ret\n",
        &["-x", "assembler-with-cpp"],
    );
    assert!(r.success, "{}", r.stderr);

    // `-x none` goes back to suffixes, so a later `.h` is a header again,
    // which gcc would precompile and c17 refuses.
    let (dir, path) = scratch("later.h", MAIN);
    let c = dir.path().join("first.c");
    std::fs::write(&c, MAIN).unwrap();
    let obj = dir.path().join("o.o");
    let r = run_c17(&[
        "-x",
        "c",
        c.to_str().unwrap(),
        "-x",
        "none",
        path.to_str().unwrap(),
        "-c",
        "-o",
        obj.to_str().unwrap(),
    ]);
    assert!(!r.success, "{}", r.stderr);
    assert!(
        r.stderr.contains("c17 does not write precompiled headers"),
        "{}",
        r.stderr
    );

    // A language c17 does not compile is an error, not a guess.
    let r = compile_with("c.c", MAIN, &["-x", "c++"]);
    assert!(!r.success);
    assert!(
        r.stderr.contains("language not recognized: c++"),
        "{}",
        r.stderr
    );
}

/// The debug levels, on an ELF and a Mach-O target: the section is
/// `.debug_info` in ELF and `__DWARF,__debug_info` in Mach-O, which the
/// test once took for "no debug information" on macOS.
#[test]
fn gcc_flags_debug_levels() {
    let (dir, path) = scratch("dbg.c", "int f(int x) { return x + 1; }\n");
    let asm = dir.path().join("dbg.s");
    for (target, section) in [
        ("--target=x86_64-unknown-linux-gnu", ".section .debug_info"),
        (
            "--target=aarch64-apple-darwin",
            ".section __DWARF,__debug_info",
        ),
    ] {
        for (flags, want_debug) in [
            (&["-g3"][..], true),
            (&["-ggdb"], true),
            (&["-gdwarf-4"], true),
            (&["-g2", "-gsplit-dwarf"], true),
            (&["-g", "-g0"], false),
            (&["-g0", "-g1"], true),
        ] {
            let mut args = vec![target];
            args.extend(flags);
            args.extend(["-S", "-o", asm.to_str().unwrap(), path.to_str().unwrap()]);
            let r = run_c17(&args);
            assert!(r.success, "{target} {flags:?}: {}", r.stderr);
            let text = std::fs::read_to_string(&asm).unwrap();
            assert_eq!(text.contains(section), want_debug, "{target} {flags:?}");
        }
    }
}

#[test]
fn gcc_flags_cpu_selection_is_accepted() {
    let mut flags = vec!["-march=native", "-mtune=generic", "-mcpu=native"];
    if cfg!(target_arch = "x86_64") {
        flags.extend([
            "-m64",
            "-march=x86-64",
            "-march=x86-64-v2",
            "-msse2",
            "-mfpmath=sse",
        ]);
    }
    for flag in flags {
        let r = compile_with("cpu.c", MAIN, &[flag]);
        assert!(r.success, "{flag}: {}", r.stderr);
    }
    // An ABI change is still refused. (The instruction-set options are
    // `isa_flags.rs`'s, and a kernel's `kernel_flags.rs`'s.)
    for flag in ["-mabi=ms", "-mx32"] {
        let r = compile_with("cpu.c", MAIN, &[flag]);
        assert!(!r.success, "{flag} accepted");
        assert!(
            r.stderr.contains("unsupported machine flag"),
            "{}",
            r.stderr
        );
    }
}

/// gcc's x86-64 floating-point and TLS options are taken where they ask
/// for what c17 does and refused where they would change it: c17's `long
/// double` is the x87 80-bit format, its arithmetic is SSE's, and it reaches
/// a dynamic thread-local through a TLS descriptor (`gnu2`), so
/// `-mlong-double-80`, `-mfpmath=sse` and `-mtls-dialect=gnu2` change
/// nothing. `-mtls-dialect=gnu`, gcc's default, is taken as well: the
/// descriptor sequence links and runs wherever `__tls_get_addr`'s does.
/// `long double` as `double` or as binary128 and x87 arithmetic are not what
/// c17 generates. glibc's configure and tests pass all of these.
#[test]
fn gcc_flags_x86_64_fp_and_tls_options() {
    let x86 = "--target=x86_64-unknown-linux-gnu";
    let src = "__thread int tv;\nint *addr(void) { return &tv; }\n\
               long double ld(long double x) { return x * 2; }\n";
    let plain = crate::common::asm_for_at("c17_fptls_", src, &[x86, "-fPIC"]);
    assert!(plain.contains("tv@TLSDESC(%rip)"), "{plain}");
    for flag in [
        "-mlong-double-80",
        "-mfpmath=sse",
        "-mtls-dialect=gnu2",
        "-mtls-dialect=gnu",
        "-mprefer-vector-width=128",
    ] {
        let asm = crate::common::asm_for_at("c17_fptls_", src, &[x86, "-fPIC", flag]);
        let strip = |s: &str| -> String {
            s.lines()
                .filter(|l| !l.contains("c17_fptls_"))
                .collect::<Vec<_>>()
                .join("\n")
        };
        assert_eq!(strip(&asm), strip(&plain), "{flag}");
    }
    let (_dir, path) = scratch("fptls.c", src);
    for flag in [
        "-mlong-double-64",
        "-mlong-double-128",
        "-mfpmath=387",
        "-mfpmath=both",
        "-mfpmath=sse+387",
    ] {
        let r = run_c17(&[x86, flag, "-S", "-o", "/dev/null", path.to_str().unwrap()]);
        assert!(!r.success, "{flag} accepted");
        assert_eq!(
            r.stderr,
            format!("c17: unsupported machine flag: {flag}\n"),
            "{flag}"
        );
    }
    // None is an aarch64 option.
    for flag in ["-mlong-double-80", "-mtls-dialect=gnu2"] {
        let r = run_c17(&[
            "--target=aarch64-unknown-linux-gnu",
            flag,
            "-S",
            "-o",
            "/dev/null",
            path.to_str().unwrap(),
        ]);
        assert!(!r.success, "aarch64 {flag} accepted");
    }
}

/// `-mtls-dialect=` names each architecture's own pair, as gcc's does: x86-64
/// takes `gnu` and `gnu2`, aarch64 `desc` and `trad`. c17 reaches a dynamic
/// thread-local through a TLS descriptor on both, so `desc` changes nothing;
/// aarch64's `trad` asks for `__tls_get_addr` calls c17 does not generate,
/// and is refused. Any other value -- the other architecture's included --
/// is refused in gcc's words, with the valid ones listed. aarch64's `desc`
/// was refused as an unsupported machine flag.
#[test]
fn gcc_flags_tls_dialect_per_architecture() {
    let a64 = "--target=aarch64-unknown-linux-gnu";
    let x86 = "--target=x86_64-unknown-linux-gnu";
    let src = "__thread int tv;\nint *addr(void) { return &tv; }\n";
    let plain = crate::common::asm_for_at("c17_tlsd_", src, &[a64, "-fPIC"]);
    assert!(plain.contains(":tlsdesc:tv"), "{plain}");
    let asm = crate::common::asm_for_at("c17_tlsd_", src, &[a64, "-fPIC", "-mtls-dialect=desc"]);
    let strip = |s: &str| -> String {
        s.lines()
            .filter(|l| !l.contains("c17_tlsd_"))
            .collect::<Vec<_>>()
            .join("\n")
    };
    assert_eq!(strip(&asm), strip(&plain));

    let (_dir, path) = scratch("tlsd.c", src);
    let path = path.to_str().unwrap();
    let r = run_c17(&[a64, "-mtls-dialect=trad", "-S", "-o", "/dev/null", path]);
    assert!(!r.success, "trad accepted");
    assert_eq!(
        r.stderr,
        "c17: unsupported machine flag: -mtls-dialect=trad\n"
    );
    for (target, value, valid) in [
        (x86, "desc", "gnu gnu2"),
        (x86, "bogus", "gnu gnu2"),
        (a64, "gnu", "desc trad"),
        (a64, "gnu2", "desc trad"),
    ] {
        let flag = format!("-mtls-dialect={value}");
        let r = run_c17(&[target, &flag, "-S", "-o", "/dev/null", path]);
        assert!(!r.success, "{target} {flag} accepted");
        assert_eq!(
            r.stderr,
            format!(
                "c17: error: unrecognized argument in option '{flag}'\n\
                 c17: note: valid arguments to '-mtls-dialect=' are: {valid}\n"
            ),
            "{target} {flag}"
        );
    }
}

/// The `-fpic` family -- `-fpic`, `-fPIC`, `-fpie`, `-fPIE` and their four
/// `-fno-` forms -- is one option: the last one given wins, and any `-fno-`
/// form turns position independence off altogether, PIE included. The
/// `__PIC__`/`__pic__` and `__PIE__`/`__pie__` macros say what it chose: 1
/// for the lower-case spellings, 2 for the upper-case ones and for the PIE
/// default. `-pie`, `-no-pie`, `-static-pie` and `-shared` are link options
/// and change none of them. Every row is gcc 13's answer.
///
/// `-fno-pic` was refused as an unrecognized option, and `-fPIC -fno-pie`
/// still claimed `__PIC__`.
#[test]
fn gcc_flags_pic_family_last_one_wins() {
    let probe = "PIC=__PIC__ pic=__pic__ PIE=__PIE__ pie=__pie__\n";
    let defined = |flags: &[&str]| {
        let r = preprocess_text("pic_probe", probe, flags);
        assert!(r.success, "{flags:?}: {}", r.stderr);
        assert!(r.stderr.is_empty(), "{flags:?}: {}", r.stderr);
        r.stdout
    };
    const NONE: &str = "PIC=__PIC__ pic=__pic__ PIE=__PIE__ pie=__pie__";
    const PIC1: &str = "PIC=1 pic=1 PIE=__PIE__ pie=__pie__";
    const PIC2: &str = "PIC=2 pic=2 PIE=__PIE__ pie=__pie__";
    const PIE1: &str = "PIC=1 pic=1 PIE=1 pie=1";
    const PIE2: &str = "PIC=2 pic=2 PIE=2 pie=2";
    if cfg!(target_os = "linux") {
        for (flags, want) in [
            (&[][..], PIE2),
            (&["-fpic"], PIC1),
            (&["-fPIC"], PIC2),
            (&["-fpie"], PIE1),
            (&["-fPIE"], PIE2),
            (&["-fno-pic"], NONE),
            (&["-fno-PIC"], NONE),
            (&["-fno-pie"], NONE),
            (&["-fno-PIE"], NONE),
            (&["-fPIC", "-fno-pie"], NONE),
            (&["-fpie", "-fno-pic"], NONE),
            (&["-fno-pic", "-fpie"], PIE1),
            (&["-fPIC", "-fpie"], PIE1),
            (&["-fpie", "-fPIC"], PIC2),
            (&["-fno-pie", "-fPIC"], PIC2),
            (&["-fpic", "-fPIE"], PIE2),
            (&["-pie"], PIE2),
            (&["-no-pie"], PIE2),
            (&["-static-pie"], PIE2),
            (&["-shared"], PIE2),
            (&["-fno-pic", "-pie"], NONE),
            (&["-shared", "-fno-pic"], NONE),
        ] {
            let out = defined(flags);
            assert!(out.contains(want), "{flags:?}: want {want}, got {out}");
        }
    }
    if cfg!(target_os = "macos") {
        // Mach-O code is position independent whatever was asked, and
        // clang says so.
        for flag in ["-fno-pic", "-fno-pie"] {
            let out = defined(&[flag]);
            assert!(out.contains("PIC=2 pic=2"), "{flag}: {out}");
        }
    }
}

/// Code built with `-fno-pic` links into a fixed-address executable and
/// runs: a global defined in the unit is reached directly, one defined in
/// the other unit through a copy relocation, as gcc's code reaches it.
#[cfg(target_os = "linux")]
#[test]
fn gcc_flags_fno_pic_links_into_a_no_pie_executable() {
    let dir = plib::tmp::Builder::new()
        .prefix("c17_nopic_")
        .tempdir()
        .expect("tempdir");
    let p = |name: &str| dir.path().join(name).to_string_lossy().into_owned();
    std::fs::write(
        p("a.c"),
        "extern int other; extern int (*other_fn)(int);\n\
         static int local = 5; int mine = 7;\n\
         int twice(int x) { return 2 * x; }\n\
         int (*pick(int x))(int) { return x ? twice : other_fn; }\n\
         int main(void) { int *p = &mine; return pick(1)(other) + local + *p + pick(0)(1); }\n",
    )
    .unwrap();
    std::fs::write(
        p("b.c"),
        "int other = 10;\nstatic int three(int x) { return x + 2; }\n\
         int (*other_fn)(int) = three;\n",
    )
    .unwrap();
    for flags in [
        &["-fno-pic"][..],
        &["-fno-PIE", "-O2"],
        &["-fPIC", "-fno-pic"],
    ] {
        for unit in ["a", "b"] {
            let mut args = flags.to_vec();
            let (obj, src) = (p(&format!("{unit}.o")), p(&format!("{unit}.c")));
            args.extend(["-c", "-o", &obj, &src]);
            let r = run_c17(&args);
            assert!(r.success, "{flags:?}: {}", r.stderr);
            assert!(r.stderr.is_empty(), "{flags:?}: {}", r.stderr);
        }
        let r = run_c17(&["-no-pie", "-o", &p("prog"), &p("a.o"), &p("b.o")]);
        assert!(r.success, "{flags:?}: {}", r.stderr);
        assert_eq!(elf_linkage(Path::new(&p("prog"))).e_type, 2, "{flags:?}");
        let status = std::process::Command::new(p("prog")).status().unwrap();
        assert_eq!(status.code(), Some(20 + 5 + 7 + 3), "{flags:?}");
    }
}

/// `-Wl,...` reaches the linker as written and where it was written. It was
/// split at its commas and moved to the end of the link line, so
/// `-Wl,--whole-archive` arrived as a driver option the host `cc` rejects,
/// `-Wl,-soname,x` as two unrelated words, and nothing kept its place
/// relative to the archive it governs.
#[cfg(target_os = "linux")]
#[test]
fn gcc_flags_linker_flags_keep_form_and_position() {
    let dir = plib::tmp::Builder::new()
        .prefix("c17_wl_")
        .tempdir()
        .expect("tempdir");
    let p = |name: &str| dir.path().join(name).to_string_lossy().into_owned();

    // A member nothing references: only `--whole-archive` brings it in, and
    // its constructor then sets the exit status main returns.
    std::fs::write(
        p("member.c"),
        "extern int c17_flag;\n__attribute__((constructor)) static void init(void) { c17_flag = 42; }\n",
    )
    .unwrap();
    let r = run_c17(&["-c", "-o", &p("member.o"), &p("member.c")]);
    assert!(r.success, "{}", r.stderr);
    let status = std::process::Command::new("ar")
        .args(["rcs", &p("libmember.a"), &p("member.o")])
        .status()
        .expect("ar");
    assert!(status.success());
    std::fs::write(
        p("main.c"),
        "int c17_flag;\nint main(void) { return c17_flag; }\n",
    )
    .unwrap();

    let r = run_c17(&[
        "-o",
        &p("whole"),
        &p("main.c"),
        "-Wl,--whole-archive",
        &p("libmember.a"),
        "-Wl,--no-whole-archive",
        "-Wl,--as-needed",
        "-Xlinker",
        "-z",
        "-Xlinker",
        "now",
    ]);
    assert!(r.success, "{}", r.stderr);
    let code = std::process::Command::new(p("whole"))
        .status()
        .unwrap()
        .code();
    assert_eq!(code, Some(42), "the archive member was not linked whole");

    // Without the flag the member stays out.
    let r = run_c17(&["-o", &p("plain"), &p("main.c"), &p("libmember.a")]);
    assert!(r.success, "{}", r.stderr);
    let code = std::process::Command::new(p("plain"))
        .status()
        .unwrap()
        .code();
    assert_eq!(code, Some(0));

    // A shared object named through `-Wl,-soname,...`.
    std::fs::write(p("lib.c"), "int c17_lib(void) { return 7; }\n").unwrap();
    let r = run_c17(&[
        "-shared",
        "-fPIC",
        "-o",
        &p("libsoname.so"),
        "-Wl,-soname,libc17test.so.1",
        &p("lib.c"),
    ]);
    assert!(r.success, "{}", r.stderr);
    let dynamic = std::process::Command::new("readelf")
        .args(["-d", &p("libsoname.so")])
        .output();
    if let Ok(out) = dynamic {
        let text = String::from_utf8_lossy(&out.stdout);
        assert!(text.contains("libc17test.so.1"), "{text}");
    }
}

/// `-fvisibility=hidden` keeps a shared object's own functions to itself: a
/// call inside it binds to its own definition even when the executable
/// exports one of the same name. It was ignored, so the library's symbols
/// were exported and the call bound, through the PLT, to the executable's --
/// which is how a CPython extension carrying its own parser ran the
/// interpreter's instead (test_peg_generator).
#[cfg(target_os = "linux")]
#[test]
fn gcc_flags_fvisibility_hidden_binds_locally() {
    let dir = plib::tmp::Builder::new()
        .prefix("c17_vis_")
        .tempdir()
        .expect("tempdir");
    let p = |name: &str| dir.path().join(name).to_string_lossy().into_owned();
    std::fs::write(
        p("lib.c"),
        "int helper(void) { return 1; }\n\
         __attribute__((visibility(\"default\"))) int lib_entry(void) { return helper(); }\n",
    )
    .unwrap();
    std::fs::write(
        p("main.c"),
        "int helper(void) { return 2; }\nint lib_entry(void);\n\
         int main(void) { return lib_entry() * 10 + helper(); }\n",
    )
    .unwrap();
    let r = run_c17(&[
        "-shared",
        "-fPIC",
        "-fvisibility=hidden",
        "-o",
        &p("libvis.so"),
        &p("lib.c"),
    ]);
    assert!(r.success, "{}", r.stderr);
    let r = run_c17(&[
        "-rdynamic",
        "-o",
        &p("main"),
        &p("main.c"),
        &p("libvis.so"),
        &format!("-Wl,-rpath,{}", dir.path().display()),
    ]);
    assert!(r.success, "{}", r.stderr);
    let code = std::process::Command::new(p("main"))
        .status()
        .unwrap()
        .code();
    assert_eq!(code, Some(12), "the library called the executable's helper");

    if let Ok(out) = std::process::Command::new("nm")
        .args(["-D", "--defined-only", &p("libvis.so")])
        .output()
    {
        let text = String::from_utf8_lossy(&out.stdout);
        assert!(text.contains("lib_entry"), "{text}");
        assert!(!text.contains("helper"), "{text}");
    }

    let r = compile_with("vis.c", MAIN, &["-fvisibility=bogus"]);
    assert!(!r.success);
    assert!(
        r.stderr.contains("unrecognized visibility value"),
        "{}",
        r.stderr
    );
}

/// Under `-fvisibility=hidden` an object keeps the visibility its `extern`
/// declaration gave it: CPython declares every exported object
/// `PyAPI_DATA(...)`, `visibility("default")`, and defines it without the
/// attribute. Without this its extension modules could not find
/// `PyFloat_Type`.
#[cfg(target_os = "linux")]
#[test]
fn gcc_flags_object_visibility_comes_from_its_declaration() {
    let (dir, path) = scratch(
        "objvis.c",
        "extern __attribute__((visibility(\"default\"))) int pub_obj;\nint pub_obj = 1;\n\
         int hid_obj = 2;\nint late = 3;\nextern int late __attribute__((visibility(\"default\")));\n",
    );
    let asm = dir.path().join("objvis.s");
    let r = run_c17(&[
        "-fvisibility=hidden",
        "-S",
        "-o",
        asm.to_str().unwrap(),
        path.to_str().unwrap(),
    ]);
    assert!(r.success, "{}", r.stderr);
    let text = std::fs::read_to_string(&asm).unwrap();
    assert!(text.contains(".hidden hid_obj"), "{text}");
    assert!(!text.contains(".hidden pub_obj"), "{text}");
    assert!(!text.contains(".hidden late"), "{text}");
}

/// `-msse3` .. `-msse4.2`, `-mpopcnt` and `-march=x86-64-v2` define the
/// feature macros gcc's do, each level implying the ones below it -- and
/// gcc's `-msse4.2` implying POPCNT. Without them, only the SSE2 baseline.
#[cfg(target_arch = "x86_64")]
#[test]
fn gcc_flags_x86_simd_levels_define_feature_macros() {
    let probe = "s3=__SSE3__ ss3=__SSSE3__ s41=__SSE4_1__ s42=__SSE4_2__ pc=__POPCNT__\n";
    let defined = |flags: &[&str]| {
        let r = preprocess_text("isa_probe", probe, flags);
        assert!(r.success, "{}", r.stderr);
        r.stdout
    };
    let none = "s3=__SSE3__ ss3=__SSSE3__ s41=__SSE4_1__ s42=__SSE4_2__ pc=__POPCNT__";
    assert!(defined(&[]).contains(none));
    assert!(defined(&["-msse3"]).contains("s3=1 ss3=__SSSE3__"));
    assert!(defined(&["-msse4.1"]).contains("s3=1 ss3=1 s41=1 s42=__SSE4_2__ pc=__POPCNT__"));
    let all = "s3=1 ss3=1 s41=1 s42=1 pc=1";
    assert!(defined(&["-msse4.2"]).contains(all));
    assert!(defined(&["-march=x86-64-v2"]).contains(all));
    assert!(defined(&["-mpopcnt"])
        .contains("s3=__SSE3__ ss3=__SSSE3__ s41=__SSE4_1__ s42=__SSE4_2__ pc=1"));
}

/// The last `-march=` wins, and `-m`/`-mno-` options apply on top of it
/// in command-line order wherever they stand -- the macros gcc 13 defines.
#[cfg(target_arch = "x86_64")]
#[test]
fn gcc_flags_x86_march_last_wins_and_mno_applies() {
    let probe = "s3=__SSE3__ ss3=__SSSE3__ s41=__SSE4_1__ s42=__SSE4_2__ pc=__POPCNT__\n";
    let defined = |flags: &[&str]| {
        let r = preprocess_text("isa_order_probe", probe, flags);
        assert!(r.success, "{flags:?}: {}", r.stderr);
        r.stdout
    };
    let none = "s3=__SSE3__ ss3=__SSSE3__ s41=__SSE4_1__ s42=__SSE4_2__ pc=__POPCNT__";
    let all = "s3=1 ss3=1 s41=1 s42=1 pc=1";
    let cases: &[(&[&str], &str)] = &[
        (&["-march=x86-64-v2", "-march=x86-64"], none),
        (&["-march=x86-64", "-march=x86-64-v2"], all),
        (&["-march=haswell"], all),
        (&["-msse4.2", "-march=x86-64"], all),
        (
            &["-mno-sse4.2", "-march=x86-64-v2"],
            "s3=1 ss3=1 s41=1 s42=__SSE4_2__ pc=1",
        ),
        (
            &["-march=x86-64-v2", "-mno-popcnt"],
            "s3=1 ss3=1 s41=1 s42=1 pc=__POPCNT__",
        ),
        (
            &["-msse4.2", "-mno-sse4.1"],
            "s3=1 ss3=1 s41=__SSE4_1__ s42=__SSE4_2__ pc=__POPCNT__",
        ),
        (&["-mno-sse4.1", "-msse4.2"], all),
        (&["-msse4.2", "-mno-sse4.2"], none),
    ];
    for (flags, want) in cases {
        let got = defined(flags);
        assert!(got.contains(want), "{flags:?}: {got}");
    }
}

// ---------------------------------------------------------------------------
// Static links
// ---------------------------------------------------------------------------

/// What an ELF executable's headers say about how it was linked.
#[cfg(target_os = "linux")]
struct ElfLinkage {
    /// `e_type`: 2 for a fixed-address executable, 3 for a PIE or shared object.
    e_type: u16,
    /// Whether a `PT_INTERP` program header names a dynamic loader.
    has_interp: bool,
}

/// Read `e_type` and look for `PT_INTERP` in a native-endian ELF64 file.
#[cfg(target_os = "linux")]
fn elf_linkage(path: &std::path::Path) -> ElfLinkage {
    const PT_INTERP: u32 = 3;
    let b = std::fs::read(path).expect("read executable");
    assert_eq!(&b[..4], b"\x7fELF", "not an ELF file");
    let u16_at = |o: usize| u16::from_ne_bytes(b[o..o + 2].try_into().unwrap());
    let u32_at = |o: usize| u32::from_ne_bytes(b[o..o + 4].try_into().unwrap());
    let u64_at = |o: usize| u64::from_ne_bytes(b[o..o + 8].try_into().unwrap());
    let phoff = u64_at(32) as usize;
    let phentsize = u16_at(54) as usize;
    let phnum = u16_at(56) as usize;
    let has_interp = (0..phnum).any(|i| u32_at(phoff + i * phentsize) == PT_INTERP);
    ElfLinkage {
        e_type: u16_at(16),
        has_interp,
    }
}

/// `-static` (or gcc's `--static`) links a program with no dynamic loader
/// that runs, whatever PIE request came before it -- gcc's answer to `-pie
/// -static` is a static, fixed-address executable -- and `-static-pie`
/// links a static PIE.
#[cfg(target_os = "linux")]
#[test]
fn gcc_flags_static_links_without_an_interpreter() {
    let (dir, path) = scratch("st.c", "int main(void) { return 7; }\n");
    let exe = dir.path().join("st");
    for (flags, e_type) in [
        (&["-static"][..], 2u16),
        (&["--static"], 2),
        (&["-pie", "-static"], 2),
        (&["-static", "-pie"], 2),
        (&["-static-pie"], 3),
    ] {
        let _ = std::fs::remove_file(&exe);
        let mut args = flags.to_vec();
        args.extend(["-o", exe.to_str().unwrap(), path.to_str().unwrap()]);
        let r = run_c17(&args);
        assert!(r.success, "{flags:?}: {}", r.stderr);
        let elf = elf_linkage(&exe);
        assert!(!elf.has_interp, "{flags:?}: has a PT_INTERP");
        assert_eq!(elf.e_type, e_type, "{flags:?}: e_type");
        let status = std::process::Command::new(&exe).status().expect("run");
        assert_eq!(status.code(), Some(7), "{flags:?}");
    }
}

/// `-r` links the objects into one relocatable object, as gcc's does: no
/// startup files, no libraries and no `-pie`, so the result still has
/// `main` and the other unit's function to itself, and links into a program
/// that runs. binutils' ld tests build their inputs this way.
#[cfg(target_os = "linux")]
#[test]
fn gcc_flags_r_links_a_relocatable_object() {
    let (dir, path) = scratch(
        "main.c",
        "int other(void);
int main(void) { return other(); }
",
    );
    let other = dir.path().join("other.c");
    std::fs::write(
        &other,
        "int other(void) { return 9; }
",
    )
    .unwrap();
    let combined = dir.path().join("combined.o");
    let r = run_c17(&[
        "-r",
        "-o",
        combined.to_str().unwrap(),
        path.to_str().unwrap(),
        other.to_str().unwrap(),
    ]);
    assert!(r.success, "{}", r.stderr);
    let elf = elf_linkage(&combined);
    assert_eq!(elf.e_type, 1, "not ET_REL");
    let exe = dir.path().join("prog");
    let r = run_c17(&["-o", exe.to_str().unwrap(), combined.to_str().unwrap()]);
    assert!(r.success, "{}", r.stderr);
    let status = std::process::Command::new(&exe).status().expect("run");
    assert_eq!(status.code(), Some(9));
}

// ---------------------------------------------------------------------------
// Leaf frame pointers
// ---------------------------------------------------------------------------

/// `-m[no-]omit-leaf-frame-pointer` is accepted on both architectures
/// (Ubuntu 24.04's default CFLAGS pass `-mno-omit-leaf-frame-pointer`), and
/// the negative forms retain the leaf frame at -O2.
#[test]
fn gcc_flags_leaf_frame_pointer_flags_are_accepted() {
    let src = "int leaf(int x) { return x + 1; }\n";
    for (target, frame_setup) in [
        ("--target=x86_64-unknown-linux-gnu", "movq %rsp, %rbp"),
        ("--target=aarch64-unknown-linux-gnu", "mov x29, sp"),
    ] {
        for flag in [
            "-mno-omit-leaf-frame-pointer",
            "-momit-leaf-frame-pointer",
            "-fno-omit-frame-pointer",
            "-fomit-frame-pointer",
        ] {
            let asm = crate::common::asm_for_at("c17_leaf_fp_", src, &[target, "-O2", flag]);
            assert_eq!(
                asm.contains(frame_setup),
                flag.contains("no-omit"),
                "{target} {flag}:\n{asm}"
            );
        }
    }
    // And on the host, all the way to an object.
    let r = compile_with("leaf.c", src, &["-mno-omit-leaf-frame-pointer"]);
    assert!(r.success, "{}", r.stderr);
}

// ---------------------------------------------------------------------------
// gcc driver queries
// ---------------------------------------------------------------------------

/// The host's triple in gcc's spelling.
fn host_gcc_triple() -> &'static str {
    if cfg!(all(target_os = "linux", target_arch = "x86_64")) {
        "x86_64-linux-gnu"
    } else if cfg!(all(target_os = "linux", target_arch = "aarch64")) {
        "aarch64-linux-gnu"
    } else if cfg!(all(target_os = "macos", target_arch = "aarch64")) {
        "arm64-apple-darwin"
    } else if cfg!(all(target_os = "macos", target_arch = "x86_64")) {
        "x86_64-apple-darwin"
    } else if cfg!(all(target_os = "freebsd", target_arch = "x86_64")) {
        "x86_64-unknown-freebsd"
    } else {
        "aarch64-unknown-freebsd"
    }
}

#[test]
fn gcc_flags_dumpmachine_names_the_target() {
    let r = run_c17(&["-dumpmachine"]);
    assert!(r.success, "{}", r.stderr);
    assert_eq!(r.stdout, format!("{}\n", host_gcc_triple()));

    for (target, want) in [
        ("--target=aarch64-unknown-linux-gnu", "aarch64-linux-gnu\n"),
        ("--target=x86_64-unknown-linux-gnu", "x86_64-linux-gnu\n"),
        ("--target=aarch64-apple-darwin", "arm64-apple-darwin\n"),
        ("--target=x86_64-apple-darwin", "x86_64-apple-darwin\n"),
        (
            "--target=x86_64-unknown-freebsd",
            "x86_64-unknown-freebsd\n",
        ),
    ] {
        // Before and after the query, and in both spellings of `--target`.
        let r = run_c17(&[target, "-dumpmachine"]);
        assert!(r.success, "{target}: {}", r.stderr);
        assert_eq!(r.stdout, want, "{target}");
        let r = run_c17(&["-dumpmachine", target]);
        assert_eq!(r.stdout, want, "{target}");
        let (flag, value) = target.split_once('=').unwrap();
        let r = run_c17(&["-dumpmachine", flag, value]);
        assert_eq!(r.stdout, want, "{target}");
    }

    let r = run_c17(&["--target=sparc-sun-solaris", "-dumpmachine"]);
    assert!(!r.success);
    assert!(r.stderr.contains("unsupported target"), "{}", r.stderr);
}

/// `-dumpversion` and `-dumpfullversion` agree with `__GNUC__`,
/// `__GNUC_MINOR__` and `__GNUC_PATCHLEVEL__`: configure scripts compare the
/// two, and a version from one that the macros contradict picks code paths
/// for a compiler that is not there.
#[test]
fn gcc_flags_dumpversion_agrees_with_the_gnuc_macros() {
    let macros = preprocess_text(
        "gnuc_ver",
        "__GNUC__.__GNUC_MINOR__.__GNUC_PATCHLEVEL__\n",
        &["-P"],
    );
    assert!(macros.success, "{}", macros.stderr);
    let full = macros.stdout.split_whitespace().collect::<String>();
    let major = full.split('.').next().unwrap().to_string();

    let r = run_c17(&["-dumpversion"]);
    assert!(r.success, "{}", r.stderr);
    assert_eq!(r.stdout, format!("{major}\n"));

    let r = run_c17(&["-dumpfullversion"]);
    assert!(r.success, "{}", r.stderr);
    assert_eq!(r.stdout, format!("{full}\n"));
}

/// c17 claims gcc 12.4: the highest release whose version-gated paths in
/// glibc and the gate's packages it supports. 12 turns on glibc's
/// `_FORTIFY_SOURCE=3`, which `__builtin_dynamic_object_size` serves; the
/// minor is at least 1 because gnulib's `careadlinkat.c` emits two
/// `#warning`s when optimizing for any gcc from 10.1 to 12.0 -- a `-Werror`
/// build fails -- and takes a pragma from 12.1 on. 13 adds nothing c17 can
/// reach in C17 mode but glibc's C2x `<tgmath.h>` path, which the bundled
/// `<tgmath.h>` shadows.
#[test]
fn gcc_flags_claims_gcc_12_4() {
    let r = run_c17(&["-dumpfullversion"]);
    assert!(r.success, "{}", r.stderr);
    assert_eq!(r.stdout, "12.4.0\n");
    let gate = preprocess_text(
        "gnuc_gates",
        "#if __GNUC__ == 12 && __GNUC_MINOR__ >= 1\nclaim_ok\n#endif\n\
         #if (__GNUC__ > 10 || (__GNUC__ == 10 && __GNUC_MINOR__ >= 1)) \
         && (__GNUC__ < 12 || (__GNUC__ == 12 && __GNUC_MINOR__ < 1))\n\
         careadlinkat_warns\n#endif\n",
        &["-P"],
    );
    assert!(gate.success, "{}", gate.stderr);
    assert!(gate.stdout.contains("claim_ok"), "{}", gate.stdout);
    assert!(
        !gate.stdout.contains("careadlinkat_warns"),
        "{}",
        gate.stdout
    );
}

/// gcc spells it with one dash; c17 already knew the two-dash form.
#[test]
fn gcc_flags_print_multiarch_single_dash() {
    let two = run_c17(&["--print-multiarch"]);
    let one = run_c17(&["-print-multiarch"]);
    assert!(one.success, "{}", one.stderr);
    assert_eq!(one.stdout, two.stdout);
    if cfg!(target_os = "linux") {
        assert_eq!(one.stdout, format!("{}\n", host_gcc_triple()));
    }
}

/// The queries about the link step are the host driver's to answer, since it
/// is the host driver that links: c17 prints exactly what `cc` prints.
#[test]
fn gcc_flags_link_queries_are_forwarded_to_the_host_driver() {
    for (query, host) in [
        ("-print-file-name=", "-print-file-name="),
        ("--print-file-name=", "-print-file-name="),
        ("-print-file-name=libc.a", "-print-file-name=libc.a"),
        (
            "-print-file-name=no-such-c17-file",
            "-print-file-name=no-such-c17-file",
        ),
        ("-print-search-dirs", "-print-search-dirs"),
        ("-print-libgcc-file-name", "-print-libgcc-file-name"),
        ("--print-search-dirs", "-print-search-dirs"),
        ("-print-multi-os-directory", "-print-multi-os-directory"),
        ("--print-multi-os-directory", "-print-multi-os-directory"),
        ("--print-libgcc-file-name", "-print-libgcc-file-name"),
        // gcc names its own programs by their full path; libtool and gcc's
        // configure (AIX) ask for collect2.
        ("-print-prog-name=collect2", "-print-prog-name=collect2"),
        ("-print-prog-name=ld", "-print-prog-name=ld"),
        ("--print-prog-name=ld", "-print-prog-name=ld"),
        ("-print-prog-name=cc1", "-print-prog-name=cc1"),
    ] {
        let want = std::process::Command::new("cc")
            .arg(host)
            .output()
            .expect("run host cc");
        let r = run_c17(&[query]);
        assert_eq!(r.success, want.status.success(), "{query}: {}", r.stderr);
        assert_eq!(r.stdout, String::from_utf8_lossy(&want.stdout), "{query}");
    }
}

/// gcc takes `--print-prog-name` and `--print-file-name` with their
/// argument in the next word as well. gcc-14's configure asks
/// `--print-prog-name liblto_plugin.so` for ar's `--plugin`, and refused,
/// left `RANLIB="ranlib --plugin "` dangling. With no next word it is
/// gcc's "missing argument".
#[test]
fn gcc_flags_two_dash_queries_take_the_next_word() {
    for (query, value, host) in [
        (
            "--print-prog-name",
            "liblto_plugin.so",
            "-print-prog-name=liblto_plugin.so",
        ),
        ("--print-prog-name", "ld", "-print-prog-name=ld"),
        ("--print-file-name", "libc.so", "-print-file-name=libc.so"),
    ] {
        let want = std::process::Command::new("cc")
            .arg(host)
            .output()
            .expect("run host cc");
        let r = run_c17(&[query, value]);
        assert!(r.success, "{query} {value}: {}", r.stderr);
        assert_eq!(r.stdout, String::from_utf8_lossy(&want.stdout), "{query}");
    }
    for query in ["--print-prog-name", "--print-file-name"] {
        let r = run_c17(&[query]);
        assert!(!r.success, "{query}");
        assert_eq!(
            r.stderr,
            format!("c17: error: missing argument to '{query}'\n"),
            "{query}"
        );
    }
}

/// The multilib queries describe the one library layout c17 compiles for:
/// it takes no `-m32` or `-mx32`, so there is only the default, which gcc
/// names `.`. glibc's configure sets its csu `multidir` from
/// `-print-multi-directory`; with nothing there, the crt1.o rule died in a
/// shell syntax error.
#[test]
fn gcc_flags_multilib_queries_name_the_default_layout() {
    for (query, want) in [
        ("-print-multi-directory", ".\n"),
        ("--print-multi-directory", ".\n"),
        ("-print-multi-lib", ".;\n"),
        ("--print-multi-lib", ".;\n"),
    ] {
        let r = run_c17(&[query]);
        assert!(r.success, "{query}: {}", r.stderr);
        assert_eq!(r.stdout, want, "{query}");
    }
}

/// `-print-sysroot` prints the `--sysroot` in force, the last one given, in
/// either spelling and wherever it stands; with none, it prints nothing at
/// all, not even a newline, as gcc built without a sysroot does.
#[test]
fn gcc_flags_print_sysroot_names_the_sysroot() {
    for (args, want) in [
        (&["-print-sysroot"][..], ""),
        (&["--print-sysroot"], ""),
        (
            &["--sysroot=/opt/c17root", "-print-sysroot"],
            "/opt/c17root\n",
        ),
        (
            &["-print-sysroot", "--sysroot", "/opt/c17root"],
            "/opt/c17root\n",
        ),
        (&["--sysroot=/a", "-print-sysroot", "--sysroot=/b"], "/b\n"),
    ] {
        let r = run_c17(args);
        assert!(r.success, "{args:?}: {}", r.stderr);
        assert_eq!(r.stdout, want, "{args:?}");
    }
}

/// Bare `-v` is gcc's version banner on stderr, which libtool and autoconf
/// run and log; with operands it is still c17's verbose compile.
#[test]
fn gcc_flags_bare_v_prints_a_version_banner() {
    let r = run_c17(&["-v"]);
    assert!(r.success, "{}", r.stderr);
    assert!(r.stdout.is_empty(), "{}", r.stdout);
    assert!(
        r.stderr
            .contains(&format!("c17 version {}", env!("CARGO_PKG_VERSION"))),
        "{}",
        r.stderr
    );
    assert!(
        r.stderr
            .contains(&format!("Target: {}\n", host_gcc_triple())),
        "{}",
        r.stderr
    );
    let full = run_c17(&["-dumpfullversion"]).stdout;
    assert!(
        r.stderr.contains(&format!("gcc version {} ", full.trim())),
        "{}",
        r.stderr
    );

    let r = run_c17(&["--target=aarch64-unknown-linux-gnu", "-v"]);
    assert!(
        r.stderr.contains("Target: aarch64-linux-gnu\n"),
        "{}",
        r.stderr
    );

    // With an operand, `-v` keeps its verbose meaning and compiles.
    let r = compile_with("v.c", MAIN, &["-v"]);
    assert!(r.success, "{}", r.stderr);
}

/// The directories between `start` and gcc's "End of search list." line of a
/// `-v` stderr, one per line, as perl's h2ph and CMake read them.
fn search_list<'a>(stderr: &'a str, start: &str) -> Vec<&'a str> {
    stderr
        .lines()
        .skip_while(|l| *l != start)
        .skip(1)
        .take_while(|l| l.starts_with(' '))
        .map(str::trim)
        .collect()
}

/// `-v` with an operand to preprocess prints gcc's include search list on
/// stderr. perl's h2ph runs `cc -v -E - </dev/null` and converts the headers
/// it finds in those directories; with no list it converted only
/// /usr/include, so Debian's perl shipped a syslog.ph requiring a stdarg.ph
/// nothing had made. The bundled headers' slot names the directory c17
/// answers for `-print-file-name=include`.
#[test]
fn gcc_flags_v_prints_the_include_search_list() {
    let (dir, src) = scratch("empty.c", "");
    let quote = dir.path().join("q");
    let angle = dir.path().join("a");
    std::fs::create_dir(&quote).unwrap();
    std::fs::create_dir(&angle).unwrap();
    let r = run_c17(&[
        "-v",
        "-E",
        "-iquote",
        quote.to_str().unwrap(),
        "-I",
        angle.to_str().unwrap(),
        src.to_str().unwrap(),
    ]);
    assert!(r.success, "{}", r.stderr);
    assert!(r.stderr.contains("End of search list.\n"), "{}", r.stderr);
    let quoted = search_list(&r.stderr, "#include \"...\" search starts here:");
    assert_eq!(quoted, [quote.to_str().unwrap()], "{}", r.stderr);
    let system = search_list(&r.stderr, "#include <...> search starts here:");
    assert_eq!(
        system.first(),
        Some(&angle.to_str().unwrap()),
        "{}",
        r.stderr
    );

    let include = run_c17(&["-print-file-name=include"]).stdout;
    let include = include.trim();
    let bundled = Path::new(include).is_absolute() && Path::new(include).is_dir();
    assert_eq!(system.contains(&include), bundled, "{}", r.stderr);
    if cfg!(target_os = "linux") {
        // The bundled headers come ahead of the system's, as c17 searches.
        assert_eq!(system.last(), Some(&"/usr/include"), "{}", r.stderr);
        if bundled {
            assert!(system[1..].starts_with(&[include]), "{}", r.stderr);
        }
    }

    // -nostdinc drops the bundled headers and the target's directories, and
    // the list says so.
    let r = run_c17(&["-v", "-E", "-nostdinc", src.to_str().unwrap()]);
    assert!(r.success, "{}", r.stderr);
    let system = search_list(&r.stderr, "#include <...> search starts here:");
    assert!(system.is_empty(), "{}", r.stderr);
}

// ---------------------------------------------------------------------------
// Response files
// ---------------------------------------------------------------------------

/// `@file` reads arguments from `file` with gcc's quoting rules, expands
/// nested `@file`s, and leaves an unreadable one as a literal argument.
#[test]
fn gcc_flags_response_files_are_expanded() {
    let (dir, src) = scratch("rsp.c", "A B C D\n");
    let inner = dir.path().join("inner.rsp");
    std::fs::write(&inner, "-DC=3\n").unwrap();
    let outer = dir.path().join("outer.rsp");
    std::fs::write(
        &outer,
        format!(
            "-DA=1 '-DB=two  words'\n  \"-DD=a\\\"q\\\"\"\t@{}\n",
            inner.display()
        ),
    )
    .unwrap();
    let outer_arg = format!("@{}", outer.display());
    let r = run_c17(&["-E", "-P", &outer_arg, src.to_str().unwrap()]);
    assert!(r.success, "{}", r.stderr);
    assert_eq!(
        r.stdout.split_whitespace().collect::<Vec<_>>(),
        ["1", "two", "words", "3", "a\"q\""],
        "{}",
        r.stdout
    );

    // Backslash escapes outside quotes: an escaped space joins words.
    std::fs::write(&outer, "-DA=x\\ y\n").unwrap();
    let r = run_c17(&["-E", "-P", &outer_arg, src.to_str().unwrap()]);
    assert!(r.success, "{}", r.stderr);
    assert!(r.stdout.starts_with("x y B"), "{}", r.stdout);

    // A file that cannot be read stays a literal operand, reported as one:
    // a linker input that does not exist, which is an error as in gcc.
    let missing = format!("@{}", dir.path().join("missing.rsp").display());
    let r = run_c17(&["-E", &missing, src.to_str().unwrap()]);
    assert!(!r.success, "{}", r.stderr);
    assert!(
        r.stderr
            .contains(&format!("{missing}: linker input file not found")),
        "{}",
        r.stderr
    );

    // A response file that includes itself is refused, not followed forever.
    let cycle = dir.path().join("cycle.rsp");
    std::fs::write(&cycle, format!("-DA=1 @{}\n", cycle.display())).unwrap();
    let cycle_arg = format!("@{}", cycle.display());
    let r = run_c17(&["-E", &cycle_arg, src.to_str().unwrap()]);
    assert!(!r.success);
    assert!(r.stderr.contains("response file"), "{}", r.stderr);
}

/// The link line is read from the expanded arguments too: the operands and
/// the `-l` order in a response file reach the link step.
#[test]
fn gcc_flags_response_file_drives_a_link() {
    let (dir, src) = scratch(
        "rsplink.c",
        "#include <math.h>\nint main(void) { return (int)sqrt(49.0); }\n",
    );
    let exe = dir.path().join("rsplink");
    let rsp = dir.path().join("link.rsp");
    std::fs::write(
        &rsp,
        format!("-o '{}' '{}' -lm\n", exe.display(), src.display()),
    )
    .unwrap();
    let r = run_c17(&[&format!("@{}", rsp.display())]);
    assert!(r.success, "{}", r.stderr);
    let status = std::process::Command::new(&exe).status().expect("run");
    assert_eq!(status.code(), Some(7));
}

/// An input c17 does not compile is a linker input, and one that does not
/// exist is an error even when nothing is linked, as in gcc ("linker input
/// file not found"): a build that names a file it never made must fail,
/// not succeed with a warning. One that exists is only unused.
#[test]
fn gcc_flags_missing_linker_input_is_an_error_without_linking() {
    let (dir, src) = scratch("t.c", MAIN);
    let missing = dir.path().join("nofile.zz");
    let present = dir.path().join("present.zz");
    std::fs::write(&present, "").expect("write");
    let obj = dir.path().join("t.o");
    let (src, obj) = (src.to_str().unwrap(), obj.to_str().unwrap());
    for mode in [&["-c", "-o", obj][..], &["-E"]] {
        let mut args = mode.to_vec();
        args.extend([missing.to_str().unwrap(), src]);
        let run = run_c17(&args);
        assert!(!run.success, "{mode:?}: {}", run.stderr);
        assert!(
            run.stderr.contains("linker input file not found"),
            "{mode:?}: {}",
            run.stderr
        );
        let mut args = mode.to_vec();
        args.extend([present.to_str().unwrap(), src]);
        let run = run_c17(&args);
        assert!(run.success, "{mode:?} existing: {}", run.stderr);
    }
}

/// A missing object or archive is the same error when nothing is linked,
/// under every mode that stops short of the link; the source operands are
/// still compiled, as in gcc.
#[test]
fn gcc_flags_missing_object_is_an_error_without_linking() {
    let (dir, src) = scratch("t.c", MAIN);
    let out = dir.path().join("t.out");
    let (src, out) = (src.to_str().unwrap(), out.to_str().unwrap());
    for name in ["gone.o", "libgone.a"] {
        let missing = dir.path().join(name);
        let missing = missing.to_str().unwrap();
        for mode in ["-c", "-S", "-E"] {
            let run = run_c17(&[mode, "-o", out, missing, src]);
            assert!(!run.success, "{mode} {name}: {}", run.stderr);
            assert!(
                run.stderr.contains(&format!(
                    "error: {missing}: linker input file not found: No such file or directory"
                )),
                "{mode} {name}: {}",
                run.stderr
            );
            assert!(
                Path::new(out).exists(),
                "{mode} {name}: source not compiled"
            );
            std::fs::remove_file(out).expect("remove");
        }
    }
}

/// Compile `src` (written as `name`) to assembly with `flags`: a target
/// other than the host's needs no assembler.
fn assemble_with(name: &str, src: &str, flags: &[&str]) -> crate::common::C17Run {
    let (dir, path) = scratch(name, src);
    let out = dir.path().join("out.s");
    let mut args: Vec<&str> = flags.to_vec();
    args.extend(["-S", "-o", out.to_str().unwrap(), path.to_str().unwrap()]);
    run_c17(&args)
}

const X86_64_LINUX: &str = "--target=x86_64-unknown-linux-gnu";

/// `-fcf-protection` is honoured, not ignored: every level gcc has is
/// accepted without the "unrecognized option" warning, as is
/// `-fno-cf-protection`, and a level gcc does not have is an error in its
/// words.
#[test]
fn gcc_flags_cf_protection() {
    for flag in [
        "-fcf-protection",
        "-fcf-protection=full",
        "-fcf-protection=branch",
        "-fcf-protection=return",
        "-fcf-protection=none",
        "-fcf-protection=check",
        "-fno-cf-protection",
    ] {
        let r = assemble_with("cet.c", MAIN, &[X86_64_LINUX, flag]);
        assert!(r.success, "{flag}: {}", r.stderr);
        assert!(!r.stderr.contains("unrecognized"), "{flag}: {}", r.stderr);
    }
    let r = compile_with("cet.c", MAIN, &["-fcf-protection=bogus"]);
    assert!(!r.success);
    assert!(
        r.stderr
            .contains("unknown Control-Flow Protection Level: bogus"),
        "{}",
        r.stderr
    );
}

/// CET is x86-64's, and its note ELF's: on aarch64 and on Darwin a level
/// that asks for a protection is an error in gcc's words, the bare flag
/// being `full`, even for `-E`. `none` and `check` ask for none, and are
/// accepted.
#[test]
fn gcc_flags_cf_protection_needs_cet() {
    for target in [
        "--target=aarch64-unknown-linux-gnu",
        "--target=aarch64-apple-darwin",
        "--target=x86_64-apple-darwin",
    ] {
        for (flag, level) in [
            ("-fcf-protection", "full"),
            ("-fcf-protection=full", "full"),
            ("-fcf-protection=branch", "branch"),
            ("-fcf-protection=return", "return"),
        ] {
            let r = assemble_with("cet.c", MAIN, &[target, flag]);
            assert!(!r.success, "{target} {flag}");
            let msg = format!("error: '-fcf-protection={level}' is not supported for this target");
            assert!(r.stderr.contains(&msg), "{target} {flag}: {}", r.stderr);
            let r = preprocess_text("cet", MAIN, &[target, flag]);
            assert!(!r.success, "{target} {flag} -E");
        }
        for flag in ["-fcf-protection=none", "-fcf-protection=check"] {
            let r = assemble_with("cet.c", MAIN, &[target, flag]);
            assert!(r.success, "{target} {flag}: {}", r.stderr);
        }
    }
}

/// gcc's `__CET__`, for C and for a `.S` alike: 1 for branch protection, 2
/// for return protection, 3 for both and 8 for `check`; nothing for `none`,
/// nor on a target without CET.
#[test]
fn gcc_flags_cet_macro() {
    let src = "#ifdef __CET__\ncet __CET__\n#else\nno cet\n#endif\n";
    for (flag, want) in [
        ("-fcf-protection", "cet 3"),
        ("-fcf-protection=full", "cet 3"),
        ("-fcf-protection=branch", "cet 1"),
        ("-fcf-protection=return", "cet 2"),
        ("-fcf-protection=check", "cet 8"),
        ("-fcf-protection=none", "no cet"),
        ("-fno-cf-protection", "no cet"),
    ] {
        let r = preprocess_text("cet", src, &[X86_64_LINUX, flag]);
        assert!(r.success, "{flag}: {}", r.stderr);
        assert!(r.stdout.contains(want), "{flag}: {}", r.stdout);
        let r = preprocess_text(
            "cet",
            src,
            &[X86_64_LINUX, flag, "-x", "assembler-with-cpp"],
        );
        assert!(r.success, "{flag} .S: {}", r.stderr);
        assert!(r.stdout.contains(want), "{flag} .S: {}", r.stdout);
    }
    let r = preprocess_text("cet", src, &[X86_64_LINUX]);
    assert!(r.stdout.contains("no cet"), "default: {}", r.stdout);
    let r = preprocess_text(
        "cet",
        src,
        &[
            "--target=aarch64-unknown-linux-gnu",
            "-fcf-protection=check",
        ],
    );
    assert!(r.stdout.contains("no cet"), "aarch64: {}", r.stdout);
}

/// `-pg` refuses what gcc refuses: a frame pointer omitted by the last of
/// `-f[no-]omit-frame-pointer` (but not for `-E`), and Darwin, where clang
/// has no `-pg` either. `-mnop-mcount` is refused in position-independent
/// code, the PIE default included, with or without `-pg`. The `-m` options
/// that reshape the call are x86-64's.
#[test]
fn gcc_flags_pg_refusals() {
    let incompatible = "error: -pg and -fomit-frame-pointer are incompatible";
    let r = assemble_with("pg.c", MAIN, &[X86_64_LINUX, "-pg", "-fomit-frame-pointer"]);
    assert!(
        !r.success && r.stderr.contains(incompatible),
        "{}",
        r.stderr
    );
    let r = assemble_with("pg.c", MAIN, &["-fomit-frame-pointer", X86_64_LINUX, "-p"]);
    assert!(
        !r.success && r.stderr.contains(incompatible),
        "{}",
        r.stderr
    );
    let r = assemble_with(
        "pg.c",
        MAIN,
        &[
            X86_64_LINUX,
            "-pg",
            "-fomit-frame-pointer",
            "-fno-omit-frame-pointer",
        ],
    );
    assert!(r.success, "{}", r.stderr);
    let r = preprocess_text("pg", MAIN, &[X86_64_LINUX, "-pg", "-fomit-frame-pointer"]);
    assert!(r.success, "-E: {}", r.stderr);
    let r = assemble_with("pg.c", MAIN, &["-fomit-frame-pointer"]);
    assert!(r.success, "no -pg: {}", r.stderr);

    for target in [
        "--target=aarch64-apple-darwin",
        "--target=x86_64-apple-darwin",
    ] {
        let r = assemble_with("pg.c", MAIN, &[target, "-pg"]);
        assert!(!r.success, "{target}");
        assert!(
            r.stderr
                .contains("error: '-pg' is not supported for this target"),
            "{target}: {}",
            r.stderr
        );
    }

    let nop = "error: '-mnop-mcount' is not implemented for '-fPIC'";
    for flags in [
        &[X86_64_LINUX, "-pg", "-mnop-mcount"][..],
        &[X86_64_LINUX, "-pg", "-mnop-mcount", "-fPIC"],
        &[X86_64_LINUX, "-mnop-mcount", "-fpie"],
    ] {
        let r = assemble_with("pg.c", MAIN, flags);
        assert!(
            !r.success && r.stderr.contains(nop),
            "{flags:?}: {}",
            r.stderr
        );
    }
    for flags in [
        &[X86_64_LINUX, "-pg", "-mnop-mcount", "-fno-pic"][..],
        &[X86_64_LINUX, "-pg", "-mfentry", "-mrecord-mcount", "-fPIC"],
        &[
            X86_64_LINUX,
            "-mfentry",
            "-mno-fentry",
            "-mno-record-mcount",
            "-mno-nop-mcount",
        ],
    ] {
        let r = assemble_with("pg.c", MAIN, flags);
        assert!(r.success, "{flags:?}: {}", r.stderr);
    }
    let r = assemble_with(
        "pg.c",
        MAIN,
        &["--target=aarch64-unknown-linux-gnu", "-pg", "-mfentry"],
    );
    assert!(
        !r.success && r.stderr.contains("unsupported machine flag: -mfentry"),
        "{}",
        r.stderr
    );
    let r = assemble_with("pg.c", MAIN, &["--target=aarch64-unknown-linux-gnu", "-pg"]);
    assert!(r.success, "{}", r.stderr);
}

/// `-ftls-model=` takes gcc's four model names, and refuses anything else in
/// gcc's words. It was ignored with a warning.
#[test]
fn gcc_flags_tls_model() {
    let src = "_Thread_local int t;\nint main(void) { return t; }\n";
    for model in [
        "global-dynamic",
        "local-dynamic",
        "initial-exec",
        "local-exec",
    ] {
        let flag = format!("-ftls-model={model}");
        let r = compile_with("tls.c", src, &[&flag]);
        assert!(r.success, "{flag}: {}", r.stderr);
        assert!(r.stderr.is_empty(), "{flag}: {}", r.stderr);
    }
    let r = compile_with("tls.c", src, &["-ftls-model=bogus"]);
    assert!(!r.success);
    assert!(
        r.stderr.contains("error: unknown TLS model 'bogus'")
            && r.stderr.contains(
                "note: valid arguments to '-ftls-model=' are: \
                 global-dynamic initial-exec local-dynamic local-exec"
            ),
        "{}",
        r.stderr
    );
    let r = compile_with("tls.c", src, &["-ftls-model="]);
    assert!(!r.success);
    assert!(
        r.stderr
            .contains("error: missing argument to '-ftls-model='"),
        "{}",
        r.stderr
    );
}

/// An option c17 does not know is refused as gcc refuses it, under c17's
/// name and naming the option as it was written: configure's `-qversion`
/// probe came back as clap's `error: unexpected argument '-q' found`, with a
/// usage block and no `c17:` to say which program spoke.
#[test]
fn gcc_flags_unknown_option_is_refused_in_gccs_words() {
    for (args, culprit) in [
        (&["-qversion"][..], "-qversion"),
        (&["-version"], "-version"),
        (&["--no-such-c17-option"], "--no-such-c17-option"),
        // The culprit is the argument that held the unknown letter, wherever
        // it stands, not a value that happens to contain it.
        (&["-I/q", "-c", "-no-gcc", "x.c"], "-no-gcc"),
    ] {
        let r = run_c17(args);
        assert!(!r.success, "{args:?}");
        assert_eq!(
            r.stderr,
            format!("c17: error: unrecognized command-line option '{culprit}'\n"),
            "{args:?}"
        );
    }
    // A missing value, in gcc's words too.
    let r = run_c17(&["x.c", "-o"]);
    assert!(!r.success);
    assert_eq!(r.stderr, "c17: error: missing argument to '-o'\n");
    // Nothing to compile.
    let r = run_c17(&["-c"]);
    assert!(!r.success);
    assert_eq!(r.stderr, "c17: fatal error: no input files\n");
    // Every other refusal from the parser still says who is speaking.
    let r = run_c17(&["-Obogus", "x.c"]);
    assert!(!r.success);
    assert!(r.stderr.starts_with("c17: error: "), "{}", r.stderr);
    assert!(!r.stderr.contains("Usage:"), "{}", r.stderr);
}

/// An option that takes an argument takes the next word as it, even one that
/// begins with `-` (POSIX.2024 XBD 12.2, Utility Syntax Guidelines 6 and 7;
/// gcc does the same). zstd's educational decoder passes `-I -I/common` when
/// a Makefile variable is empty: a directory named `-I/common`, not a missing
/// argument.
#[test]
fn gcc_flags_option_argument_may_begin_with_a_hyphen() {
    // -I and -L: a directory that happens to start with '-'.
    let c = compile_with("hy_i.c", MAIN, &["-I", "-I/common"]);
    assert!(c.success, "{}", c.stderr);
    let c = compile_with("hy_l.c", MAIN, &["-L", "-Lnowhere"]);
    assert!(c.success, "{}", c.stderr);
    // -D: the next word is the macro definition, whatever it looks like;
    // `-DX` is not a valid macro name, so that is the complaint, as in gcc,
    // not a missing argument.
    let pp = preprocess_text("hy_d.c", "int v;\n", &["-D", "-DX"]);
    assert!(!pp.stderr.contains("missing argument"), "{}", pp.stderr);
    // -o: the output file may be named "-out".
    let (dir, path) = scratch("hy_o.c", MAIN);
    let out = dir.path().join("-out");
    let r = run_c17(&["-c", "-o", out.to_str().unwrap(), path.to_str().unwrap()]);
    assert!(r.success && out.exists(), "{}", r.stderr);
    let r = std::process::Command::new(env!("CARGO_BIN_EXE_c17"))
        .current_dir(dir.path())
        .args(["-c", "-o", "-out2", path.to_str().unwrap()])
        .output()
        .expect("run c17");
    assert!(
        r.status.success() && dir.path().join("-out2").exists(),
        "{}",
        String::from_utf8_lossy(&r.stderr)
    );
}

/// The header options and `-l` take a hyphen-led argument too: a directory
/// `-inc`, a file `-pre.h`, a library `-lfoo`.
#[test]
fn gcc_flags_header_and_library_options_take_a_hyphen_argument() {
    let (dir, path) = scratch(
        "hy_h.c",
        "#include \"h.h\"\nint main(void) { return V + W; }\n",
    );
    std::fs::create_dir(dir.path().join("-inc")).unwrap();
    std::fs::write(dir.path().join("-inc/h.h"), "#define V 0\n").unwrap();
    std::fs::write(dir.path().join("-pre.h"), "#define W 0\n").unwrap();
    let c17 = |args: &[&str]| {
        let r = std::process::Command::new(env!("CARGO_BIN_EXE_c17"))
            .current_dir(dir.path())
            .args(args)
            .output()
            .expect("run c17");
        (
            r.status.success(),
            String::from_utf8_lossy(&r.stderr).into_owned(),
        )
    };
    let src = path.to_str().unwrap();
    for opt in ["-I", "-iquote", "-isystem", "-idirafter"] {
        let (ok, stderr) = c17(&[opt, "-inc", "-include", "-pre.h", "-c", "-o", "o.o", src]);
        assert!(ok, "{opt}: {stderr}");
    }
    // The library `-lc17nosuch` is looked for and not found; the complaint
    // is the linker's, not a missing argument.
    let (ok, stderr) = c17(&[
        "-I",
        "-inc",
        "-include",
        "-pre.h",
        src,
        "-o",
        "a.out",
        "-l",
        "-lc17nosuch",
    ]);
    assert!(!ok);
    assert!(!stderr.contains("missing argument"), "{stderr}");
    assert!(stderr.contains("-lc17nosuch"), "{stderr}");
}

/// An option left without its argument at the end of the line is named as
/// the user wrote it. c17 passes some to its parser under an internal
/// spelling, and reported `-MF` as "missing argument to '--MF'".
///
/// Nor may the dangling option take as its argument what c17 appends to
/// the line: `-g ... -I` compiled without a word, and `-fsignaling-nans
/// ... -o` wrote its object to a file named `-D`.
#[test]
fn gcc_flags_missing_argument_names_the_option_as_written() {
    let (dir, path) = scratch("dangle.c", MAIN);
    let src = path.to_str().unwrap();
    let c17 = |args: &[&str]| {
        std::process::Command::new(env!("CARGO_BIN_EXE_c17"))
            .current_dir(dir.path())
            .args(args)
            .output()
            .expect("run c17")
    };
    let opts = [
        "-MF",
        "-MT",
        "-include",
        "-iquote",
        "-isystem",
        "-idirafter",
        "-aux-info",
        "--sysroot",
        "-I",
        "-D",
        "-U",
        "-o",
        "-L",
        "-l",
        "-Xlinker",
    ];
    for opt in opts {
        for before in [&[][..], &["-g", "-fsignaling-nans", "-fstack-protector"]] {
            let mut args = before.to_vec();
            args.extend(["-c", src, opt]);
            let r = c17(&args);
            assert_eq!(r.status.code(), Some(1), "{args:?}");
            assert_eq!(
                String::from_utf8_lossy(&r.stderr),
                format!("c17: error: missing argument to '{opt}'\n"),
                "{args:?}"
            );
        }
    }
    assert!(!dir.path().join("-D").exists(), "-o took an appended -D");
}

/// `-z keyword`, gcc's option for the linker, as binutils' own testsuite
/// passes it (`-z noexecstack`), and its joined spelling. c17 refused it as
/// an unknown option. Like every linker option it is ignored under `-c`,
/// and it needs its argument.
#[cfg(target_os = "linux")]
#[test]
fn z_options_reach_the_linker() {
    let dir = plib::tmp::Builder::new()
        .prefix("c17_z_option_")
        .tempdir()
        .unwrap();
    let p = |name: &str| dir.path().join(name).to_string_lossy().into_owned();
    std::fs::write(p("m.c"), "int main(void) { return 0; }\n").unwrap();
    let stack = |exe: &str| {
        let out = std::process::Command::new("readelf")
            .args(["-lW", exe])
            .output()
            .expect("readelf");
        String::from_utf8_lossy(&out.stdout)
            .lines()
            .find(|l| l.contains("GNU_STACK"))
            .map(|l| l.contains("RWE"))
            .expect("a GNU_STACK header")
    };
    let r = run_c17(&["-o", &p("exec"), &p("m.c"), "-z", "execstack"]);
    assert!(r.success, "{}", r.stderr);
    assert!(stack(&p("exec")), "-z execstack did not reach the linker");
    let r = run_c17(&[
        "-o",
        &p("noexec"),
        &p("m.c"),
        "-znoexecstack",
        "-z",
        "relro",
    ]);
    assert!(r.success, "{}", r.stderr);
    assert!(!stack(&p("noexec")));
    let r = run_c17(&["-c", "-o", &p("m.o"), &p("m.c"), "-z", "noexecstack"]);
    assert!(r.success, "{}", r.stderr);
    let r = run_c17(&[&p("m.c"), "-z"]);
    assert!(
        !r.success && r.stderr.contains("missing argument to '-z'"),
        "{}",
        r.stderr
    );
}

/// `-o` naming an input file (same `(dev, ino)`) must be refused before
/// opening or truncating any output in `-E`, `-S`, `-c`, and link modes (DRIVER-1).
#[test]
fn driver_rejects_output_same_as_input() {
    let dir = plib::tmp::Builder::new()
        .prefix("c17_same_io_")
        .tempdir()
        .unwrap();
    let original = "int main(void) { return 0; }\n";
    let src = dir.path().join("m.c");
    std::fs::write(&src, original).unwrap();
    let src_s = src.to_str().unwrap();

    for args in [
        vec![src_s, "-o", src_s],
        vec!["-S", src_s, "-o", src_s],
        vec!["-c", src_s, "-o", src_s],
        vec!["-E", src_s, "-o", src_s],
    ] {
        let r = run_c17(&args);
        assert!(!r.success, "{args:?} must fail");
        assert!(
            r.stderr.contains("same as output file"),
            "{args:?}: {}",
            r.stderr
        );
        assert_eq!(
            std::fs::read_to_string(&src).unwrap(),
            original,
            "{args:?} destroyed the source file"
        );
    }
}

/// POSIX `-g` clustering (`-gc`, `-go`), unknown `-gfoo` refusal, `-trigraphs`,
/// and `-O4` clamping to `-O3` (DRIVER-2).
#[test]
fn driver_g_clustering_trigraphs_and_o4() {
    let dir = plib::tmp::Builder::new()
        .prefix("c17_drv2_")
        .tempdir()
        .unwrap();
    let src = dir.path().join("m.c");
    std::fs::write(&src, "int main(void) { return 0; }\n").unwrap();
    let src_s = src.to_str().unwrap();

    // `-gc` means `-g -c` (produces m.o in cwd, does not link a.out).
    let out = std::process::Command::new(env!("CARGO_BIN_EXE_c17"))
        .current_dir(dir.path())
        .args(["-gc", src_s])
        .output()
        .unwrap();
    assert!(
        out.status.success(),
        "-gc failed: {}",
        String::from_utf8_lossy(&out.stderr)
    );
    assert!(dir.path().join("m.o").exists(), "-gc should produce m.o");
    assert!(!dir.path().join("a.out").exists(), "-gc must not link");

    // `-go prog` means `-g -o prog`.
    let prog = dir.path().join("prog");
    let r = run_c17(&["-go", prog.to_str().unwrap(), src_s]);
    assert!(r.success, "-go failed: {}", r.stderr);
    assert!(prog.exists(), "-go should produce prog");

    // `-gfoo` is an unknown option error, not an ignored warning.
    let r = run_c17(&["-gfoo", "-c", src_s]);
    assert!(!r.success, "-gfoo must fail");
    assert!(
        r.stderr
            .contains("unrecognized command-line option '-gfoo'"),
        "{}",
        r.stderr
    );

    // `-trigraphs` (one dash, gcc spelling) is accepted.
    let tg = dir.path().join("tg.c");
    std::fs::write(&tg, "int f(void) ??< return 0; ??>\n").unwrap();
    let r = run_c17(&["-trigraphs", "-fsyntax-only", tg.to_str().unwrap()]);
    assert!(r.success, "-trigraphs failed: {}", r.stderr);

    // `-O4` clamps to `-O3`, as in gcc.
    let obj4 = dir.path().join("o4.o");
    let r = run_c17(&["-O4", "-c", src_s, "-o", obj4.to_str().unwrap()]);
    assert!(r.success, "-O4 failed: {}", r.stderr);
}

/// `-E -v` writes preprocessed text to stdout, never a token dump (DRIVER-9).
#[test]
fn driver_e_with_v_writes_preprocessed_text_not_tokens() {
    let dir = plib::tmp::Builder::new()
        .prefix("c17_ev_")
        .tempdir()
        .unwrap();
    let src = dir.path().join("t.c");
    std::fs::write(&src, "int x = 1;\n").unwrap();
    let r = run_c17(&["-E", "-v", src.to_str().unwrap()]);
    assert!(r.success, "{}", r.stderr);
    assert!(
        r.stdout.contains("int x = 1;"),
        "expected preprocessed C on stdout, got:\n{}",
        r.stdout
    );
    assert!(
        !r.stdout.contains("STREAM_BEGIN"),
        "-E -v must not write a token dump:\n{}",
        r.stdout
    );
}

/// Cross `--target` refuses assembling or linking with the host toolchain
/// instead of producing a mis-targeted binary or host-assembler garbage (DRIVER-11).
#[test]
fn driver_cross_target_refuses_host_assemble_and_link() {
    let dir = plib::tmp::Builder::new()
        .prefix("c17_xtarget_")
        .tempdir()
        .unwrap();
    let src = dir.path().join("t.c");
    std::fs::write(&src, "int main(void) { return 0; }\n").unwrap();
    let src_s = src.to_str().unwrap();

    let foreign = if cfg!(target_os = "freebsd") {
        "x86_64-unknown-linux-gnu"
    } else {
        "x86_64-unknown-freebsd"
    };
    let out = dir.path().join("out");
    let r = run_c17(&[
        &format!("--target={foreign}"),
        src_s,
        "-o",
        out.to_str().unwrap(),
    ]);
    assert!(!r.success, "cross-target link must fail");
    assert!(
        r.stderr.contains("cannot") && r.stderr.contains("-S"),
        "expected clear cross-target error, got:\n{}",
        r.stderr
    );
    assert!(!out.exists(), "must not emit a mis-targeted binary");
}

/// Apple driver options (`-isysroot`, `-arch`, `-framework`, `-F`,
/// `-dynamiclib`, `-bundle`, `-undefined`, `-install_name`,
/// `-mmacosx-version-min=`) and Linux linker options (`-T`, `-u`, `-e`)
/// are accepted (DRIVER-12).
#[test]
fn driver_apple_and_gnu_linker_options() {
    let dir = plib::tmp::Builder::new()
        .prefix("c17_apple_opts_")
        .tempdir()
        .unwrap();
    let sdk_inc = dir.path().join("usr/include");
    std::fs::create_dir_all(&sdk_inc).unwrap();
    std::fs::write(sdk_inc.join("sdk_probe.h"), "#define FROM_SDK 42\n").unwrap();
    let src = dir.path().join("m.c");
    std::fs::write(
        &src,
        "#include <sdk_probe.h>\nint f(void) { return FROM_SDK; }\n",
    )
    .unwrap();
    let src_s = src.to_str().unwrap();
    let sdk_s = dir.path().to_str().unwrap();
    let asm_out = dir.path().join("m.s");

    let r = run_c17(&[
        "--target=aarch64-apple-darwin",
        "-S",
        "-isysroot",
        sdk_s,
        "-arch",
        "arm64",
        "-framework",
        "CoreFoundation",
        "-F",
        sdk_s,
        "-dynamiclib",
        "-undefined",
        "dynamic_lookup",
        "-install_name",
        "@rpath/libfoo.dylib",
        "-mmacosx-version-min=11.0",
        src_s,
        "-o",
        asm_out.to_str().unwrap(),
    ]);
    assert!(r.success, "Apple driver flags failed:\n{}", r.stderr);

    // Mismatched `-arch` is rejected.
    let r = run_c17(&[
        "--target=aarch64-apple-darwin",
        "-S",
        "-arch",
        "x86_64",
        src_s,
        "-o",
        asm_out.to_str().unwrap(),
    ]);
    assert!(!r.success, "mismatched -arch must fail");

    // Linux/GNU `-T`, `-u`, `-e` are accepted.
    let r = run_c17(&[
        "-S",
        "-T",
        "custom.ld",
        "-u",
        "needed_sym",
        "-e",
        "custom_entry",
        "-isysroot",
        sdk_s,
        src_s,
        "-o",
        asm_out.to_str().unwrap(),
    ]);
    assert!(r.success, "GNU -T/-u/-e failed:\n{}", r.stderr);
}

/// Missing `as` or `C17_HOST_CC` names the program that failed, never the
/// input source file (DRIVER-13).
#[test]
fn driver_missing_subprogram_names_program_not_source() {
    let dir = plib::tmp::Builder::new()
        .prefix("c17_subprog_err_")
        .tempdir()
        .unwrap();
    let src = dir.path().join("m.c");
    std::fs::write(&src, "int main(void) { return 0; }\n").unwrap();
    let src_s = src.to_str().unwrap();
    let obj = dir.path().join("m.o");

    let out = std::process::Command::new(env!("CARGO_BIN_EXE_c17"))
        .env("PATH", "/nonexistent")
        .args(["-c", src_s, "-o", obj.to_str().unwrap()])
        .output()
        .unwrap();
    assert!(!out.status.success());
    let stderr = String::from_utf8_lossy(&out.stderr);
    assert!(
        stderr.contains("as:") && !stderr.contains("m.c:"),
        "missing `as` should name `as`, not `m.c`:\n{stderr}"
    );

    let exe = dir.path().join("m");
    let out = std::process::Command::new(env!("CARGO_BIN_EXE_c17"))
        .env("C17_HOST_CC", "/nonexistent/cc")
        .args([src_s, "-o", exe.to_str().unwrap()])
        .output()
        .unwrap();
    assert!(!out.status.success());
    let stderr = String::from_utf8_lossy(&out.stderr);
    assert!(
        stderr.contains("/nonexistent/cc:"),
        "missing host driver should name `/nonexistent/cc`:\n{stderr}"
    );
}

/// On SIGINT / SIGTERM, `c17` cleans up its scratch directory before dying (DRIVER-8).
#[cfg(unix)]
#[test]
fn driver_cleans_up_scratch_dir_on_sigterm() {
    use std::os::unix::fs::PermissionsExt;

    let dir = plib::tmp::Builder::new()
        .prefix("c17_sigclean_")
        .tempdir()
        .unwrap();
    let tmp_root = dir.path().join("tmp");
    std::fs::create_dir(&tmp_root).unwrap();
    let src = dir.path().join("m.c");
    std::fs::write(&src, "int main(void) { return 0; }\n").unwrap();
    let slow_cc = dir.path().join("slowcc");
    let marker = dir.path().join("ready");
    std::fs::write(
        &slow_cc,
        format!(
            "#!/bin/sh\ntouch '{}'\ni=0\nwhile [ \"$i\" -lt 300 ] && kill -0 \"$PPID\" 2>/dev/null; do sleep 0.1; i=$((i+1)); done\n",
            marker.display()
        ),
    )
    .unwrap();
    std::fs::set_permissions(&slow_cc, std::fs::Permissions::from_mode(0o755)).unwrap();

    let mut child = std::process::Command::new(env!("CARGO_BIN_EXE_c17"))
        .env("TMPDIR", &tmp_root)
        .env("C17_HOST_CC", &slow_cc)
        .args([
            src.to_str().unwrap(),
            "-o",
            dir.path().join("m").to_str().unwrap(),
        ])
        .spawn()
        .unwrap();

    // Wait until the slow linker script starts (so the scratch dir and temp .o exist).
    for _ in 0..200 {
        if marker.exists() {
            break;
        }
        std::thread::sleep(std::time::Duration::from_millis(25));
    }
    assert!(marker.exists(), "slow host driver did not start in time");

    // Send SIGTERM to c17 and wait for it to exit.
    unsafe {
        libc::kill(child.id() as libc::pid_t, libc::SIGTERM);
    }
    let status = child.wait().unwrap();
    assert!(!status.success());

    let leftover: Vec<_> = std::fs::read_dir(&tmp_root)
        .unwrap()
        .map(|e| e.unwrap().path())
        .collect();
    assert!(
        leftover.is_empty(),
        "scratch directory left behind after SIGTERM: {leftover:?}"
    );
}
