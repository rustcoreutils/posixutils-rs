//
// Copyright (c) 2025-2026 Jeff Garzik
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//
// POSIX conformance tests for the c17 driver's operand handling.
//
// Every other suite compiles exactly one source through `compile_and_run`,
// which is why multi-translation-unit compilation issues went unnoticed. These
// drive the binary with a raw argument vector instead.
//

use super::{run_exe, s, WorkDir};
use crate::common::{create_c_file, run_c17};
use std::path::PathBuf;
use std::process::Command;

const CALLER: &str = "int helper(void);\nint main(void){return helper();}\n";
const HELPER_7: &str = "int helper(void){return 7;}\n";

// ============================================================================
// operands are combined into a single link
// ============================================================================

/// Two `.c` operands must produce one executable, not two isolated links.
#[test]
fn driver_links_multiple_sources() {
    let w = WorkDir::new("multisrc");
    let a = w.write("m1.c", CALLER);
    let b = w.write("m2.c", HELPER_7);
    let exe = w.join("mA");

    let r = run_c17(&[&s(&a), &s(&b), "-o", &s(&exe)]);
    assert!(
        r.success,
        "c17 m1.c m2.c -o mA failed: {}{}",
        r.stdout, r.stderr
    );
    assert!(exe.exists(), "no executable produced");
    assert_eq!(run_exe(&exe), 7, "linked program returned the wrong value");
}

/// Spec EXAMPLE 1: `c17 foo.c bar.o`.
#[test]
fn driver_links_source_with_object_operand() {
    let w = WorkDir::new("srcobj");
    let a = w.write("m1.c", CALLER);
    let b = w.write("m2.c", HELPER_7);
    let obj = w.join("m2.o");
    let exe = w.join("mB");

    let r = run_c17(&["-c", &s(&b), "-o", &s(&obj)]);
    assert!(r.success, "failed to build m2.o: {}", r.stderr);

    let r = run_c17(&[&s(&a), &s(&obj), "-o", &s(&exe)]);
    assert!(r.success, "c17 m1.c m2.o -o mB failed: {}", r.stderr);
    assert_eq!(run_exe(&exe), 7);
}

/// An object operand may precede the source operand.
#[test]
fn driver_object_operand_may_come_first() {
    let w = WorkDir::new("objfirst");
    let a = w.write("m1.c", CALLER);
    let b = w.write("m2.c", HELPER_7);
    let obj = w.join("m2.o");
    let exe = w.join("mC");

    assert!(run_c17(&["-c", &s(&b), "-o", &s(&obj)]).success);

    let r = run_c17(&[&s(&obj), &s(&a), "-o", &s(&exe)]);
    assert!(r.success, "c17 m2.o m1.c -o mC failed: {}", r.stderr);
    assert_eq!(run_exe(&exe), 7);
}

/// Objects alone, with no `-o`, link to `a.out` like any other invocation.
/// This previously required `-o` and silently did nothing without it.
#[test]
fn driver_links_objects_without_dash_o() {
    let w = WorkDir::new("aout");
    let src = w.write("solo.c", "int main(void){return 3;}\n");
    let obj = w.join("solo.o");
    assert!(run_c17(&["-c", &s(&src), "-o", &s(&obj)]).success);

    // `a.out` lands in the current directory, so run from the work dir.
    let out = Command::new(env!("CARGO_BIN_EXE_c17"))
        .arg(&obj)
        .current_dir(w.path())
        .output()
        .expect("failed to run c17");
    assert!(
        out.status.success(),
        "c17 solo.o failed: {}",
        String::from_utf8_lossy(&out.stderr)
    );

    let aout = w.join("a.out");
    assert!(aout.exists(), "no a.out produced");
    assert_eq!(run_exe(&aout), 3);
}

// ============================================================================
// a failing operand must not abort the remaining ones
// ============================================================================

/// POSIX c17, CONSEQUENCES OF ERRORS: diagnose, keep compiling the other
/// operands, do not link, exit non-zero.
#[test]
fn driver_continues_past_a_failing_operand() {
    let w = WorkDir::new("continue");
    let bad = w.write("bad.c", "int bad(void){ return undefined_thing; }\n");
    let good = w.write("good.c", "int good(void){ return 1; }\n");

    let out = Command::new(env!("CARGO_BIN_EXE_c17"))
        .args(["-c"])
        .arg(&bad)
        .arg(&good)
        .current_dir(w.path())
        .output()
        .expect("failed to run c17");

    assert!(
        !out.status.success(),
        "a compile error must yield a non-zero exit status"
    );
    assert!(
        w.join("good.o").exists(),
        "good.c must still be compiled after bad.c fails; stderr was:\n{}",
        String::from_utf8_lossy(&out.stderr)
    );
    assert!(
        !w.join("bad.o").exists(),
        "bad.c must not produce an object file"
    );
}

/// The error state is global; make sure it does not leak from one operand to
/// the next and fail a file that is actually fine.
#[test]
fn driver_error_state_does_not_leak_between_operands() {
    let w = WorkDir::new("noleak");
    let a = w.write("ok1.c", "int a(void){return 1;}\n");
    let b = w.write("ok2.c", "int b(void){return 2;}\n");

    let out = Command::new(env!("CARGO_BIN_EXE_c17"))
        .args(["-c"])
        .arg(&a)
        .arg(&b)
        .current_dir(w.path())
        .output()
        .expect("failed to run c17");

    assert!(
        out.status.success(),
        "two clean sources must compile: {}",
        String::from_utf8_lossy(&out.stderr)
    );
    assert!(w.join("ok1.o").exists() && w.join("ok2.o").exists());
}

// ============================================================================
// `-c -o` with several sources
// ============================================================================

/// The spec leaves this unspecified (POSIX c17, RATIONALE), so the behavior is
/// not a defect — but it must not be silent.
#[test]
fn driver_warns_on_dash_c_dash_o_with_multiple_sources() {
    let w = WorkDir::new("cowarn");
    let a = w.write("w1.c", "int a(void){return 1;}\n");
    let b = w.write("w2.c", "int b(void){return 2;}\n");
    let obj = w.join("combined.o");

    let r = run_c17(&["-c", &s(&a), &s(&b), "-o", &s(&obj)]);
    assert!(r.success, "compilation should still succeed: {}", r.stderr);
    assert!(
        r.stderr.contains("warning") && r.stderr.contains("-o"),
        "expected a warning about -o with multiple sources, got:\n{}",
        r.stderr
    );
}

// ============================================================================
// Regressions guarding the restructure
// ============================================================================

/// `-c` without `-o` still writes $(basename operand .c).o per source.
#[test]
fn driver_dash_c_names_one_object_per_source() {
    let w = WorkDir::new("percomp");
    let a = w.write("p1.c", "int a(void){return 1;}\n");
    let b = w.write("p2.c", "int b(void){return 2;}\n");

    let out = Command::new(env!("CARGO_BIN_EXE_c17"))
        .args(["-c"])
        .arg(&a)
        .arg(&b)
        .current_dir(w.path())
        .output()
        .expect("failed to run c17");
    assert!(out.status.success());
    assert!(w.join("p1.o").exists(), "p1.o missing");
    assert!(w.join("p2.o").exists(), "p2.o missing");
}

/// Early-exit modes produce no object and attempt no link.
#[test]
fn driver_early_exit_modes_do_not_link() {
    let w = WorkDir::new("earlyexit");
    // No main, so a link would fail — proving none is attempted.
    let src = w.write("frag.c", "int frag(void){return 1;}\n");

    let r = run_c17(&["-E", &s(&src)]);
    assert!(r.success, "-E failed: {}", r.stderr);
    assert!(r.stdout.contains("frag"), "-E produced no output");

    let asm = w.join("frag.s");
    let r = run_c17(&["-S", &s(&src), "-o", &s(&asm)]);
    assert!(r.success, "-S failed: {}", r.stderr);
    assert!(asm.exists(), "-S produced no assembly");

    assert!(
        !w.join("a.out").exists(),
        "an early-exit mode must not link"
    );
}

/// `-E` used to accept `-o` and then discard it: the preprocessed text went to
/// stdout, no file appeared, and the exit status was 0. POSIX leaves the
/// combination unspecified (POSIX c17, OPTIONS, -o), but silently ignoring an
/// option is not one of the available readings, and every build system running
/// `cc -E -o foo.i foo.c` assumes the gcc/clang behavior.
#[test]
fn driver_preprocess_honors_dash_o() {
    let w = WorkDir::new("eout");
    let src = w.write("pp.c", "#define N 7\nint frag(void){return N;}\n");
    let out = w.join("pp.i");

    let r = run_c17(&["-E", &s(&src), "-o", &s(&out)]);
    assert!(r.success, "-E -o failed: {}{}", r.stdout, r.stderr);
    assert!(out.exists(), "-E -o produced no file");
    assert!(
        r.stdout.is_empty(),
        "-E -o must not also write to stdout:\n{}",
        r.stdout
    );

    let body = std::fs::read_to_string(&out).unwrap();
    assert!(body.contains("frag"), "no preprocessed text in the file");
    assert!(body.contains("7"), "the macro was not expanded");
    // POSIX c17, STDOUT: the mandated line marker must survive the rerouting.
    assert!(
        body.contains("# 1 \""),
        "no line marker in the file:\n{}",
        body
    );
}

/// `-o -` is stdout, matching the spelling `-S` already used.
#[test]
fn driver_preprocess_dash_o_dash_is_stdout() {
    let w = WorkDir::new("edash");
    let src = w.write("pp.c", "int frag(void){return 1;}\n");

    let r = run_c17(&["-E", &s(&src), "-o", "-"]);
    assert!(r.success, "-E -o - failed: {}", r.stderr);
    assert!(r.stdout.contains("frag"), "-E -o - produced no output");
    assert!(
        !w.join("-").exists(),
        "-o - must not create a file named '-'"
    );
}

/// Several sources share one `-E` sink, so they concatenate rather than each
/// truncating the last — the same thing they already did on stdout.
#[test]
fn driver_preprocess_dash_o_collects_every_source() {
    let w = WorkDir::new("emulti");
    let a = w.write("p1.c", "int one(void){return 1;}\n");
    let b = w.write("p2.c", "int two(void){return 2;}\n");
    let out = w.join("both.i");

    let r = run_c17(&["-E", &s(&a), &s(&b), "-o", &s(&out)]);
    assert!(r.success, "-E of two sources failed: {}", r.stderr);
    assert!(
        r.stderr.contains("warning") && r.stderr.contains("-o"),
        "expected a warning about -o with several sources, got:\n{}",
        r.stderr
    );

    let body = std::fs::read_to_string(&out).unwrap();
    assert!(
        body.contains("one") && body.contains("two"),
        "one source overwrote the other:\n{}",
        body
    );
}

/// POSIX c17, OPTIONS: with `-E`, "no compilation shall be performed". An
/// assembler operand was dispatched to `as` regardless of the mode, so
/// `c17 -E foo.s` assembled it and left a foo.o behind.
#[test]
fn driver_preprocess_does_not_assemble() {
    let w = WorkDir::new("easm");
    let asm = w.write("bare.s", ".text\n.globl bare\nbare: ret\n");

    let r = run_c17(&["-E", &s(&asm)]);
    assert!(r.success, "-E of an .s operand failed: {}", r.stderr);
    assert!(
        !w.join("bare.o").exists(),
        "-E must not assemble an .s operand"
    );
}

/// An `__asm__` label names a symbol the assembler and linker will see, so the
/// bytes have to be the source's. The label is a string literal, whose payload
/// holds one `char` per source byte; reading it as if it were already Rust
/// text turned `caf\u{e9}` into `caf\u{c3}\u{a9}`, and the reference no longer
/// matched a symbol of that name.
///
/// Proven by resolving against a symbol defined in assembly, so a mangled
/// label fails the link rather than agreeing with itself.
///
/// Linux-only: the fixture spells ELF directives, and Mach-O's symbol naming
/// for asm labels is not something this can check from here.
#[cfg(target_os = "linux")]
#[test]
fn driver_asm_label_keeps_source_bytes() {
    let w = WorkDir::new("asmlabel");
    let asm = w.write(
        "sym.S",
        "\t.data\n\
         \t.globl café\n\
         café:\n\
         \t.long 7\n",
    );
    let src = w.write(
        "use.c",
        "extern int v __asm__(\"café\");\nint main(void){ return v - 7; }\n",
    );
    let exe = w.join("prog");

    let r = run_c17(&[&s(&asm), &s(&src), "-o", &s(&exe)]);
    assert!(
        r.success,
        "link with a UTF-8 asm label failed:\n{}",
        r.stderr
    );
    assert_eq!(run_exe(&exe), 0, "the label did not resolve to the symbol");
}

/// `-fno-inline` turns general inlining off without turning optimization off,
/// and `__attribute__((always_inline))` still fires -- GCC's behaviour, and
/// what glibc's `__fortify_function` depends on.
///
/// The flag used to be swallowed by the `-f*` catch-all and do nothing at all.
#[test]
fn driver_fno_inline_stops_general_inlining_only() {
    let w = WorkDir::new("noinline");
    let src = w.write(
        "t.c",
        "static int helper(int x) { return x + 1; }\n\
         __attribute__((always_inline)) static inline int forced(int x) { return x + 2; }\n\
         int main(void) { return helper(1) + forced(2); }\n",
    );

    // (flags, helper is called, forced is called)
    for (flags, helper_called) in [
        (vec!["-O2"], false),
        (vec!["-O2", "-fno-inline"], true),
        // Last one wins, as in GCC.
        (vec!["-O2", "-fno-inline", "-finline"], false),
        // A *different* flag: it governs functions not declared `inline`,
        // and must not be mistaken for -fno-inline.
        (vec!["-O2", "-fno-inline-functions"], false),
        (vec!["-O0"], true),
    ] {
        let mut argv = flags.clone();
        argv.push("-S");
        let src_s = s(&src);
        let out = w.join("t.s");
        let out_s = s(&out);
        argv.extend_from_slice(&[&src_s, "-o", &out_s]);
        let r = run_c17(&argv);
        assert!(r.success, "{flags:?} failed:\n{}", r.stderr);

        let asm = std::fs::read_to_string(&out).unwrap();
        assert_eq!(
            asm.contains("helper"),
            helper_called,
            "{flags:?}: helper should {} be called\n{asm}",
            if helper_called { "" } else { "not" }
        );
        // always_inline is honoured whatever the flags say.
        assert!(
            !asm.contains("call\tforced") && !asm.contains("bl\tforced"),
            "{flags:?}: always_inline must still fire\n{asm}"
        );
    }
}

/// Every `-O` spelling GCC and Clang accept must be answered, not crashed on.
///
/// `is_valid_opt_level` claimed `s`, `z`, `fast` and `g` and forwarded them to
/// a `u32` argument, so `-Os` died with clap's "invalid value 's' for '-O
/// [<level>]': invalid digit found in string" -- a message about an
/// implementation detail, for a flag every distro build system passes.
#[test]
fn driver_accepts_the_optimization_levels_it_claims() {
    let w = WorkDir::new("optlevel");
    let src = w.write("t.c", "int main(void){ return 0; }\n");

    for flag in ["-O0", "-O", "-O1", "-O2", "-O3", "-Og", "-Os"] {
        let r = run_c17(&[flag, "-c", &s(&src), "-o", &s(&w.join("t.o"))]);
        assert!(r.success, "{flag} should be accepted:\n{}", r.stderr);
    }

    // `-Ofast` and `-Oz` name an extra c17 does not have, not a level it
    // cannot reach, so each compiles at the nearest level it does have and
    // says on stderr what it did not do. Refusing them failed builds over a
    // flag that could only ever have bought speed -- and disagreed with c17's
    // own handling of `-ffast-math`, which is accepted and ignored.
    for (flag, needle) in [("-Ofast", "-O3"), ("-Oz", "-Os")] {
        let r = run_c17(&[flag, "-c", &s(&src), "-o", &s(&w.join("t.o"))]);
        assert!(r.success, "{flag} should be accepted:\n{}", r.stderr);
        assert!(
            r.stderr.contains(flag) && r.stderr.contains(needle),
            "{flag}: the note should name the flag and the level used, got:\n{}",
            r.stderr
        );
    }

    // Numeric levels >= 4 clamp to -O3, as in gcc.
    for flag in ["-O4", "-O9"] {
        let r = run_c17(&[flag, "-c", &s(&src), "-o", &s(&w.join("t.o"))]);
        assert!(r.success, "{flag} should be accepted:\n{}", r.stderr);
    }

    // A level that is not a level at all.
    assert!(!run_c17(&["-Obogus", "-c", &s(&src), "-o", &s(&w.join("t.o"))]).success);
}

/// POSIX allows the level as a separate operand, and GCC lets the last `-O`
/// win. Neither may be disturbed by the spellings above.
#[test]
fn driver_optimization_level_separate_and_last_wins() {
    let w = WorkDir::new("optlast");
    let src = w.write("t.c", "int main(void){ return 0; }\n");
    let obj = w.join("t.o");

    assert!(run_c17(&["-O", "2", "-c", &s(&src), "-o", &s(&obj)]).success);
    assert!(run_c17(&["-O", "s", "-c", &s(&src), "-o", &s(&obj)]).success);
    assert!(run_c17(&["-O2", "-O0", "-c", &s(&src), "-o", &s(&obj)]).success);
    assert!(run_c17(&["-O0", "-Os", "-c", &s(&src), "-o", &s(&obj)]).success);

    // `-O` with a following operand that is not a level leaves the operand
    // alone -- it is the source file.
    let r = run_c17(&["-O", "-c", &s(&src), "-o", &s(&obj)]);
    assert!(r.success, "bare -O before other flags:\n{}", r.stderr);
}

/// An apostrophe in an assembly comment is prose, not the start of a literal.
/// Lexing it as C did swallowed the rest of the line, so a `.S` file whose
/// comment said "don't" either assembled to the wrong bytes or made `as` fail
/// with "junk at end of line". `#` there introduces a comment too, and warning
/// about each one as an unknown directive buried real diagnostics.
///
/// Only directives, so the fixture is neither arch- nor object-format-specific.
#[test]
fn driver_asm_apostrophe_in_comment() {
    let w = WorkDir::new("asmquote");
    let asm = w.write(
        "quoted.S",
        "# don't panic, this is a comment\n\
         /* it's a block comment */\n\
         \t.data\n\
         \t.byte 7 // that's seven\n",
    );
    let obj = w.join("quoted.o");

    let r = run_c17(&["-c", &s(&asm), "-o", &s(&obj)]);
    assert!(r.success, "assembling quoted.S failed:\n{}", r.stderr);
    assert!(obj.exists(), "no object produced for quoted.S");
    assert!(
        !r.stderr.contains("missing terminating"),
        "an apostrophe in a comment opened a literal:\n{}",
        r.stderr
    );
    assert!(
        !r.stderr.contains("invalid preprocessing directive"),
        "a `#` comment was reported as a directive:\n{}",
        r.stderr
    );
}

/// `-o` belongs to the compile or link output in every other mode. `-E` is the
/// only one that may open it, and opening it eagerly would truncate the
/// executable a normal compile is about to write.
#[test]
fn driver_dash_o_is_untouched_without_dash_e() {
    let w = WorkDir::new("noeout");
    let a = w.write("m1.c", CALLER);
    let b = w.write("m2.c", HELPER_7);
    let exe = w.join("prog");

    let r = run_c17(&[&s(&a), &s(&b), "-o", &s(&exe)]);
    assert!(r.success, "link failed: {}{}", r.stdout, r.stderr);
    assert_eq!(run_exe(&exe), 7, "the executable was clobbered");
}

// ============================================================================
// -L/-l order relative to the operands is significant
// ============================================================================

/// Build two archives that define the same symbol with different values, so
/// the link order is observable in the program's exit status.
fn build_rival_archives(w: &WorkDir) -> PathBuf {
    let libdir = w.join("libdir");
    std::fs::create_dir_all(&libdir).unwrap();

    for (name, value) in [("Q", 1), ("P", 2)] {
        let src = w.write(
            &format!("{}.c", name),
            &format!("int which(void){{return {};}}\n", value),
        );
        let obj = w.join(&format!("{}.o", name));
        assert!(run_c17(&["-c", &s(&src), "-o", &s(&obj)]).success);
        let ar = Command::new("ar")
            .arg("rcs")
            .arg(libdir.join(format!("lib{}.a", name)))
            .arg(&obj)
            .status()
            .expect("failed to run ar");
        assert!(ar.success(), "ar failed for lib{}", name);
    }
    libdir
}

/// "A library shall be searched when its name is encountered" — so the first
/// `-l` naming a definition wins, and swapping the two changes the result.
#[test]
fn driver_library_order_is_significant() {
    let w = WorkDir::new("liborder");
    let libdir = build_rival_archives(&w);
    let user = w.write(
        "usr.c",
        "int which(void);\nint main(void){return which();}\n",
    );
    let ldir = format!("-L{}", libdir.to_string_lossy());

    let exe1 = w.join("ord1");
    let r = run_c17(&[&s(&user), &ldir, "-lQ", "-lP", "-o", &s(&exe1)]);
    assert!(r.success, "-lQ -lP link failed: {}", r.stderr);
    assert_eq!(run_exe(&exe1), 1, "-lQ came first, so libQ must win");

    let exe2 = w.join("ord2");
    let r = run_c17(&[&s(&user), &ldir, "-lP", "-lQ", "-o", &s(&exe2)]);
    assert!(r.success, "-lP -lQ link failed: {}", r.stderr);
    assert_eq!(run_exe(&exe2), 2, "-lP came first, so libP must win");
}

/// An archive named *before* the object that references it is searched too
/// early to satisfy that reference. This is the observable consequence of
/// honoring position, and it fails only if ordering is really preserved.
///
/// Linux only. The negative half of this pair depends on the *linker's*
/// one-pass archive semantics, which is a GNU ld property, not a POSIX
/// guarantee: Apple's linker resolves across every archive it is given
/// regardless of order, so naming a library early still satisfies a later
/// reference. `driver_library_order_is_significant` covers the positive
/// direction — that c17 preserves the order it was given — everywhere.
#[cfg(target_os = "linux")]
#[test]
fn driver_library_named_before_its_user_does_not_resolve() {
    let w = WorkDir::new("libearly");
    let libdir = build_rival_archives(&w);
    let user = w.write(
        "usr.c",
        "int which(void);\nint main(void){return which();}\n",
    );
    let ldir = format!("-L{}", libdir.to_string_lossy());
    let exe = w.join("early");

    let r = run_c17(&[&ldir, "-lQ", &s(&user), "-o", &s(&exe)]);
    assert!(
        !r.success,
        "a library searched before its user must leave the reference unresolved"
    );
}

// ============================================================================
// the seven standard libraries shall be found
// ============================================================================

/// POSIX c17, Standard Libraries: `c`, `l`, `m`, `pthread`, `rt`, `xnet` and
/// `y` *shall be found* when named as a `-l` option-argument, and — except for
/// the shared C library — "need not exist as regular files".
///
/// `xnet` and `y` exist on no glibc system and no macOS; their interfaces are
/// in libc. c17 used to forward the name to the host linker, which answered
/// `cannot find -lxnet` and failed the link.
#[test]
fn driver_finds_every_standard_library() {
    let w = WorkDir::new("stdlibs");
    let src = w.write("t.c", "int main(void){return 0;}\n");

    for lib in ["c", "l", "m", "pthread", "rt", "xnet", "y"] {
        let exe = w.join(&format!("std_{}", lib));
        let r = run_c17(&[&s(&src), "-l", lib, "-o", &s(&exe)]);
        assert!(
            r.success,
            "-l {} failed to link: {}{}",
            lib, r.stdout, r.stderr
        );
        assert!(exe.exists(), "-l {} produced no executable", lib);
        assert_eq!(run_exe(&exe), 0);
    }
}

/// Dropping is confined to the seven names. A library the user named and the
/// host does not have must still be a link error, or a typo becomes silence.
#[test]
fn driver_still_fails_on_a_missing_ordinary_library() {
    let w = WorkDir::new("nolib");
    let src = w.write("t.c", "int main(void){return 0;}\n");
    let exe = w.join("t.out");

    let r = run_c17(&[&s(&src), "-l", "c17nosuchlibrary", "-o", &s(&exe)]);
    assert!(!r.success, "a missing ordinary library must fail the link");
}

/// A standard name the host *does* provide is forwarded, not dropped — and one
/// the user supplies under `-L` counts as providing it. Here `libm.a` in the
/// scratch directory defines the symbol `main` calls, so the program can only
/// link, and only return 42, if the `-l m` really reached the linker.
#[test]
fn driver_prefers_a_supplied_standard_library() {
    let w = WorkDir::new("ownlibm");
    let libdir = w.join("libdir");
    std::fs::create_dir_all(&libdir).unwrap();

    let src = w.write("m_impl.c", "int c17_probe(void){return 42;}\n");
    let obj = w.join("m_impl.o");
    assert!(run_c17(&["-c", &s(&src), "-o", &s(&obj)]).success);
    let ar = Command::new("ar")
        .arg("rcs")
        .arg(libdir.join("libm.a"))
        .arg(&obj)
        .status()
        .expect("failed to run ar");
    assert!(ar.success(), "ar failed for libm.a");

    let user = w.write(
        "u.c",
        "int c17_probe(void);\nint main(void){return c17_probe();}\n",
    );
    let exe = w.join("ownm");
    let ldir = format!("-L{}", libdir.to_string_lossy());
    let r = run_c17(&[&s(&user), &ldir, "-l", "m", "-o", &s(&exe)]);
    assert!(r.success, "-L dir -l m failed: {}{}", r.stdout, r.stderr);
    assert_eq!(
        run_exe(&exe),
        42,
        "the -L directory's libm.a was not searched"
    );
}

// ============================================================================
// the four previously missing mandated options
// ============================================================================

#[test]
fn driver_accepts_mandated_options() {
    let w = WorkDir::new("u4opts");
    let src = w.write("t.c", "int main(void){return 0;}\n");

    for opts in [
        vec!["-B", "dynamic"],
        vec!["-B", "static"],
        vec!["-R", "/tmp"],
        vec!["-s"],
    ] {
        let exe = w.join(&format!("t_{}", opts.join("_").replace('/', "_")));
        let mut argv: Vec<&str> = opts.clone();
        let src_s = s(&src);
        let exe_s = s(&exe);
        argv.extend(["-o", &exe_s, &src_s]);
        let r = run_c17(&argv);
        assert!(r.success, "{:?} rejected: {}", opts, r.stderr);
        assert!(exe.exists(), "{:?} produced no executable", opts);
        assert_eq!(run_exe(&exe), 0);
    }
}

/// `-B` binds only for the two modes the spec names; any other value is
/// gcc's program prefix, which gcc accepts whether or not it exists.
#[test]
fn driver_other_b_value_is_a_program_prefix() {
    let w = WorkDir::new("badbind");
    let src = w.write("t.c", "int main(void){return 0;}\n");
    let exe = w.join("t.out");

    let r = run_c17(&["-B", "bogus", &s(&src), "-o", &s(&exe)]);
    assert!(r.success, "-B bogus is a prefix, as in gcc: {}", r.stderr);
    assert_eq!(run_exe(&exe), 0);
}

/// `-s` strips the symbol table.
#[test]
fn driver_dash_s_strips_symbols() {
    let w = WorkDir::new("strip");
    let src = w.write(
        "t.c",
        "int helper_symbol(void){return 1;}\nint main(void){return helper_symbol()-1;}\n",
    );
    let plain = w.join("plain");
    let stripped = w.join("stripped");

    assert!(run_c17(&[&s(&src), "-o", &s(&plain)]).success);
    assert!(run_c17(&["-s", &s(&src), "-o", &s(&stripped)]).success);

    // Asked of the symbol table itself: the file size is no measure, since
    // Mach-O pads an executable to 16 KiB pages and a few symbols fit in
    // the padding.
    let has_helper = |exe: &std::path::Path| {
        let out = std::process::Command::new("nm")
            .arg(exe)
            .output()
            .expect("nm runs");
        String::from_utf8_lossy(&out.stdout).contains("helper_symbol")
    };
    assert!(
        has_helper(&plain),
        "an unstripped binary lists helper_symbol"
    );
    assert!(!has_helper(&stripped), "-s must remove helper_symbol");
    assert_eq!(run_exe(&stripped), 0, "stripped binary must still run");
}

// ============================================================================
// TMPDIR and scratch-file hygiene
// ============================================================================

/// Intermediates go under `TMPDIR` (POSIX c17, ENVIRONMENT VARIABLES, XSI) and
/// leave nothing behind.
#[test]
fn driver_honors_tmpdir_and_cleans_up() {
    let w = WorkDir::new("tmpdir");
    let tmp = w.join("mytmp");
    std::fs::create_dir_all(&tmp).unwrap();
    let src = w.write("t.c", "int main(void){return 0;}\n");
    let exe = w.join("t.out");

    let out = Command::new(env!("CARGO_BIN_EXE_c17"))
        .env("TMPDIR", &tmp)
        .arg(&src)
        .args(["-o"])
        .arg(&exe)
        .output()
        .expect("failed to run c17");
    assert!(
        out.status.success(),
        "compile under TMPDIR failed: {}",
        String::from_utf8_lossy(&out.stderr)
    );
    assert!(exe.exists());

    let leftovers: Vec<_> = std::fs::read_dir(&tmp).unwrap().collect();
    assert!(
        leftovers.is_empty(),
        "c17 left {} entries in TMPDIR",
        leftovers.len()
    );
}

/// Compiling several sources in one process must not let them collide over a
/// shared scratch filename.
#[test]
fn driver_multiple_sources_do_not_share_temp_files() {
    let w = WorkDir::new("tempcollide");
    let a = w.write("t1.c", "int one(void){return 11;}\n");
    let b = w.write("t2.c", "int two(void){return 22;}\n");
    let c = w.write(
        "t3.c",
        "int one(void); int two(void);\nint main(void){return one()+two()-33;}\n",
    );
    let exe = w.join("tri");

    let r = run_c17(&[&s(&a), &s(&b), &s(&c), "-o", &s(&exe)]);
    assert!(r.success, "three-source link failed: {}", r.stderr);
    assert_eq!(run_exe(&exe), 0);
}

/// Operands are compiled into one shared scratch directory now that the link
/// happens once. Naming each object after the source's *stem* means
/// `a/util.c` and `b/util.c` both become `util.o`: the second overwrites the
/// first, and the link line then names that one object twice.
#[test]
fn driver_distinguishes_operands_with_the_same_basename() {
    let w = WorkDir::new("samestem");
    std::fs::create_dir_all(w.join("a")).unwrap();
    std::fs::create_dir_all(w.join("b")).unwrap();
    let main = w.write(
        "m.c",
        "int fa(void);int fb(void);int main(void){return fa()+fb();}\n",
    );
    let a = w.write("a/util.c", "int fa(void){return 3;}\n");
    let b = w.write("b/util.c", "int fb(void){return 4;}\n");
    let exe = w.join("same");

    let r = run_c17(&[&s(&main), &s(&a), &s(&b), "-o", &s(&exe)]);
    assert!(
        r.success,
        "two operands sharing a basename must not collide: {}{}",
        r.stdout, r.stderr
    );
    assert_eq!(run_exe(&exe), 7, "wrong object linked");
}

/// The same collision, but between a source and an object operand that share
/// a stem — the object must not be overwritten by the compile of the source.
#[test]
fn driver_source_does_not_clobber_a_like_named_object_operand() {
    let w = WorkDir::new("stemobj");
    std::fs::create_dir_all(w.join("sub")).unwrap();
    let helper = w.write("sub/util.c", "int fb(void){return 4;}\n");
    let obj = w.join("util.o");
    let r = run_c17(&["-c", &s(&helper), "-o", &s(&obj)]);
    assert!(
        r.success,
        "compiling the helper failed: {}{}",
        r.stdout, r.stderr
    );

    let main = w.write("util.c", "int fb(void);int main(void){return fb()+3;}\n");
    let exe = w.join("mixed");
    let r = run_c17(&[&s(&main), &s(&obj), "-o", &s(&exe)]);
    assert!(
        r.success,
        "source and object sharing a stem must not collide: {}{}",
        r.stdout, r.stderr
    );
    assert_eq!(run_exe(&exe), 7);
}

// ============================================================================
// a `.i` operand is not preprocessed a second time
//
// POSIX c17, OPERANDS: a `.i` is "a text file containing the output of c17 -E",
// and "the processing already performed by c17 -E when the file was produced
// shall not be repeated when the file is compiled."
//
// That is not a wholesale skip of translation phase 4. GCC keeps a five-entry
// allowlist -- `#define`, `#undef`, `#pragma`, `#ident`, `#sccs` -- plus the
// null `#` and linemarkers; everything else leaves a stray `#`. These pin both
// halves, because dropping the allowlist would silently lose `#pragma pack`.
// ============================================================================

/// Compile `body` as a `.i` and return (success, combined output).
fn compile_dot_i(name: &str, body: &str, extra: &[&str]) -> (bool, String) {
    let w = WorkDir::new(name);
    let src = w.write("t.i", body);
    let obj = w.join("t.o");
    let mut args: Vec<String> = extra.iter().map(|s| s.to_string()).collect();
    args.extend(["-c".to_string(), s(&src), "-o".to_string(), s(&obj)]);
    let argv: Vec<&str> = args.iter().map(String::as_str).collect();
    let r = run_c17(&argv);
    (r.success, format!("{}{}", r.stdout, r.stderr))
}

/// A macro defined in a `.i` is recorded but never substituted.
///
/// This is the headline case: c17 re-ran phase 4 and expanded `X`, so the
/// program returned 1 where gcc rejects the source outright.
#[test]
fn driver_dot_i_does_not_expand_macros() {
    let (ok, out) = compile_dot_i("i_nomacro", "#define X 1\nint main(void){return X;}\n", &[]);
    assert!(
        !ok,
        "a `.i` was preprocessed again -- `X` must stay undeclared:\n{out}"
    );
    assert!(out.contains("X"), "expected a diagnostic naming X:\n{out}");
}

/// `-D` on the command line is phase-4 processing and does not reach a `.i`.
#[test]
fn driver_dot_i_ignores_command_line_defines() {
    let (ok, out) = compile_dot_i("i_nodef", "int main(void){return X;}\n", &["-D", "X=0"]);
    assert!(!ok, "-D reached a `.i` operand:\n{out}");
}

/// Predefined macros are spent too -- `c17 -E` already replaced them.
#[test]
fn driver_dot_i_does_not_expand_predefined_macros() {
    for m in ["__LINE__", "__STDC__", "__FILE__"] {
        let (ok, out) = compile_dot_i(
            "i_nopredef",
            &format!("int f(void){{return sizeof {m};}}\n"),
            &[],
        );
        assert!(!ok, "{m} was expanded inside a `.i`:\n{out}");
    }
}

/// The allowlist: these directives still run in a `.i`.
#[test]
fn driver_dot_i_keeps_the_allowlisted_directives() {
    for (what, body) in [
        ("#define", "#define X 1\nint main(void){return 0;}\n"),
        ("#undef", "#undef NOPE\nint main(void){return 0;}\n"),
        (
            "#pragma",
            "#pragma GCC unknown_to_everyone\nint main(void){return 0;}\n",
        ),
        ("#ident", "#ident \"x\"\nint main(void){return 0;}\n"),
        ("null #", "#\nint main(void){return 0;}\n"),
    ] {
        let (ok, out) = compile_dot_i("i_allow", body, &[]);
        assert!(ok, "{what} must survive in a `.i`:\n{out}");
    }
}

/// Everything outside the allowlist leaves a stray `#`.
///
/// `#if 0` is the one that matters most: its body must be *kept*, because the
/// conditional was already resolved when the `.i` was produced.
#[test]
fn driver_dot_i_rejects_directives_outside_the_allowlist() {
    for (what, body) in [
        (
            "#include",
            "#include <stdio.h>\nint main(void){return 0;}\n",
        ),
        ("#if", "#if 0\n#endif\nint main(void){return 0;}\n"),
        ("#ifdef", "#ifdef NOPE\n#endif\nint main(void){return 0;}\n"),
        ("#error", "#error boom\nint main(void){return 0;}\n"),
        ("#line", "#line 100 \"fake.c\"\nint main(void){return 0;}\n"),
    ] {
        let (ok, out) = compile_dot_i("i_reject", body, &[]);
        assert!(!ok, "{what} was processed inside a `.i`:\n{out}");
        assert!(
            out.contains("stray '#'"),
            "{what} should leave a stray `#`:\n{out}"
        );
    }
}

/// `#pragma pack` must still take effect, or a preprocessed file silently
/// loses its layout -- the reason the allowlist exists rather than a blanket
/// skip of every `#` line.
#[test]
fn driver_dot_i_still_honors_pragma_pack() {
    let w = WorkDir::new("i_pack");
    let src = w.write(
        "t.i",
        "#pragma pack(1)\nstruct S{char c;int i;};\n\
         int main(void){return sizeof(struct S)==5?0:1;}\n",
    );
    let exe = w.join("t");
    let r = run_c17(&[&s(&src), "-o", &s(&exe)]);
    assert!(r.success, "{}{}", r.stdout, r.stderr);
    assert_eq!(run_exe(&exe), 0, "#pragma pack was dropped inside a `.i`");
}

/// `_Pragma` is a phase-4 operator, and `c17 -E` has already lowered it.
#[test]
fn driver_dot_i_does_not_process_the_pragma_operator() {
    let w = WorkDir::new("i_pragma_op");
    let src = w.write(
        "t.i",
        "_Pragma(\"pack(1)\")\nstruct S{char c;int i;};\n\
         int main(void){return sizeof(struct S)==5?0:1;}\n",
    );
    let r = run_c17(&[&s(&src), "-o", &s(&w.join("t"))]);
    assert!(!r.success, "_Pragma was executed inside a `.i`");
}

/// Phases 1 and 2 do not run again either.
#[test]
fn driver_dot_i_skips_trigraphs_and_line_splicing() {
    // Phase 1: a trigraph stays three characters even with --trigraphs.
    let (ok, out) = compile_dot_i(
        "i_trigraph",
        "int main(void){return sizeof(\"??=\")==4?0:1;}\n",
        &["--trigraphs"],
    );
    assert!(ok, "{out}");
    let w = WorkDir::new("i_trigraph_run");
    let src = w.write("t.i", "int main(void){return sizeof(\"??=\")==4?0:1;}\n");
    let exe = w.join("t");
    let r = run_c17(&["--trigraphs", &s(&src), "-o", &s(&exe)]);
    assert!(r.success, "{}{}", r.stdout, r.stderr);
    assert_eq!(run_exe(&exe), 0, "a trigraph was folded inside a `.i`");

    // Phase 2: a backslash-newline is text, not a splice.
    let (ok, out) = compile_dot_i(
        "i_splice",
        "int a\\\nb = 0;\nint main(void){return 0;}\n",
        &[],
    );
    assert!(!ok, "a `.i` was line-spliced again:\n{out}");
}

/// Phases 5 and 6 are the compiler's, not the preprocessor's, and still run.
#[test]
fn driver_dot_i_still_runs_the_later_phases() {
    let w = WorkDir::new("i_late");
    let src = w.write(
        "t.i",
        "int main(void){return sizeof(\"a\" \"b\")==3 && sizeof(\"\\x41\\101\")==3 ? 0 : 1;}\n",
    );
    let exe = w.join("t");
    let r = run_c17(&[&s(&src), "-o", &s(&exe)]);
    assert!(r.success, "{}{}", r.stdout, r.stderr);
    assert_eq!(
        run_exe(&exe),
        0,
        "string concatenation or escapes stopped working"
    );
}

/// A `.c` holding the same text is still fully preprocessed -- the gate is the
/// suffix, and nothing about the normal path changed.
#[test]
fn driver_dot_c_is_still_preprocessed() {
    let w = WorkDir::new("i_control");
    let src = w.write("t.c", "#define X 0\nint main(void){return X;}\n");
    let exe = w.join("t");
    let r = run_c17(&[&s(&src), "-o", &s(&exe)]);
    assert!(r.success, "{}{}", r.stdout, r.stderr);
    assert_eq!(run_exe(&exe), 0);
}

// ============================================================================
// `-E` output must be C, not the internal pragma marker
// ============================================================================

/// A `#pragma pack` must survive `-E` as a directive.
///
/// It reaches the parser as a marker token carrying an internal payload, and
/// `show_token` spells that payload `<PRAGMA pack:set:1>` -- a debug form, not
/// C. The `-E` writer filtered the other internal markers but not this one, so
/// `c17 -E` on any source using the pragma produced a file that neither c17
/// nor gcc would compile. POSIX c17, OPERANDS, makes that output a `.i`
/// operand, so this made the whole `.i` form unreachable for such a source.
#[test]
fn driver_preprocess_writes_pragma_pack_as_a_directive() {
    let w = WorkDir::new("pp_pragma");
    let src = w.write(
        "q.c",
        "#pragma pack(1)\nstruct S{char c;int i;};\n\
         int main(void){return sizeof(struct S)==5?0:1;}\n",
    );
    let i = w.join("q.i");
    let r = run_c17(&["-E", &s(&src), "-o", &s(&i)]);
    assert!(r.success, "{}{}", r.stdout, r.stderr);

    let body = std::fs::read_to_string(&i).unwrap();
    assert!(
        !body.contains("<PRAGMA"),
        "the internal marker reached the output:\n{body}"
    );
    assert!(
        body.contains("#pragma pack(1)"),
        "the pragma was dropped instead of written back:\n{body}"
    );

    // And the round trip has to keep the packing, not merely parse.
    let exe = w.join("q");
    let r = run_c17(&[&s(&i), "-o", &s(&exe)]);
    assert!(
        r.success,
        "-E output did not compile: {}{}",
        r.stdout, r.stderr
    );
    assert_eq!(run_exe(&exe), 0, "the packing was lost across -E");
}

/// Every `#pragma pack` form round-trips, not just the one with a number.
#[test]
fn driver_preprocess_writes_every_pragma_pack_form() {
    let w = WorkDir::new("pp_pragma_forms");
    let src = w.write(
        "f.c",
        "#pragma pack(push, 1)\nstruct A{char c;int i;};\n\
         #pragma pack(pop)\nstruct B{char c;int i;};\n\
         #pragma pack()\nstruct C{char c;int i;};\n\
         int main(void){return sizeof(struct A)==5 && sizeof(struct B)==8 ? 0 : 1;}\n",
    );
    let i = w.join("f.i");
    let r = run_c17(&["-E", &s(&src), "-o", &s(&i)]);
    assert!(r.success, "{}{}", r.stdout, r.stderr);

    let body = std::fs::read_to_string(&i).unwrap();
    assert!(!body.contains("<PRAGMA"), "internal marker leaked:\n{body}");
    for want in [
        "#pragma pack(push, 1)",
        "#pragma pack(pop)",
        "#pragma pack()",
    ] {
        assert!(body.contains(want), "missing {want}:\n{body}");
    }

    let exe = w.join("f");
    let r = run_c17(&[&s(&i), "-o", &s(&exe)]);
    assert!(r.success, "{}{}", r.stdout, r.stderr);
    assert_eq!(run_exe(&exe), 0, "push/pop did not survive -E");
}

/// Preprocessing preprocessed text again, as C (`-x c`), stays correct. (A
/// `.i` read as what it is, under `-E`, is passed over, as gcc does.)
///
/// Each pass attributes the text to the file the linemarkers name, not to
/// the `.i` it is reading, and every generation still compiles and runs.
/// Each pass adds its own markers ahead of the text, as gcc's does.
#[test]
fn driver_preprocess_of_a_dot_i_is_stable() {
    let w = WorkDir::new("pp_idem");
    let src = w.write(
        "q.c",
        "#pragma pack(1)\nstruct S{char c;int i;};\n\
         int main(void){return sizeof(struct S)==5?0:1;}\n",
    );
    let one = w.join("q1.i");
    let two = w.join("q2.i");
    let three = w.join("q3.i");
    assert!(run_c17(&["-E", &s(&src), "-o", &s(&one)]).success);
    assert!(run_c17(&["-E", "-x", "c", &s(&one), "-o", &s(&two)]).success);
    assert!(run_c17(&["-E", "-x", "c", &s(&two), "-o", &s(&three)]).success);

    // The second-generation file names the original source, not the `.i`.
    let body = std::fs::read_to_string(&two).unwrap();
    assert!(
        body.contains("q.c\""),
        "lost the original file name:\n{body}"
    );

    for f in [&one, &two, &three] {
        let exe = w.join("out");
        let r = run_c17(&[&s(f), "-o", &s(&exe)]);
        assert!(
            r.success,
            "{} did not compile: {}{}",
            s(f),
            r.stdout,
            r.stderr
        );
        assert_eq!(run_exe(&exe), 0, "{} lost the packing", s(f));
    }
}

/// A search-path option must not be mistaken for a pathname operand.
///
/// `VALUE_OPTIONS` tells the link-order scan which options swallow the word
/// after them. `-isystem` and `-idirafter` were listed under their single-dash
/// gcc spellings, but `preprocess_args_from` rewrites those to double-dash
/// before clap sees them and the scan runs on the rewritten vector -- so the
/// entries never matched, the directory was read as a pathname operand, and
/// `ordering_recovered` went false. The link line then silently fell back to
/// its unordered shape.
///
/// The observable is which of two rival archives wins, as in
/// `driver_library_order_is_significant`: that is a property of the order c17
/// hands the linker, so it holds everywhere. The sharper negative -- a library
/// named before its user failing to resolve -- is GNU ld's one-pass archive
/// semantics rather than a POSIX guarantee, and lives in the Linux-only test
/// below.
#[test]
fn driver_isystem_does_not_disturb_library_ordering() {
    let w = WorkDir::new("isystem_order");
    let libdir = build_rival_archives(&w);
    std::fs::create_dir_all(w.join("inc")).unwrap();
    let user = w.write(
        "usr.c",
        "int which(void);\nint main(void){return which();}\n",
    );
    let ldir = format!("-L{}", libdir.to_string_lossy());
    let incdir = s(&w.join("inc"));

    for opt in ["-isystem", "-idirafter"] {
        let exe1 = w.join("ord1");
        let r = run_c17(&[
            opt,
            &incdir,
            &s(&user),
            &ldir,
            "-lQ",
            "-lP",
            "-o",
            &s(&exe1),
        ]);
        assert!(r.success, "{opt} broke the link: {}{}", r.stdout, r.stderr);
        assert_eq!(
            run_exe(&exe1),
            1,
            "{opt} disturbed ordering: -lQ came first, so libQ must win"
        );

        let exe2 = w.join("ord2");
        let r = run_c17(&[
            opt,
            &incdir,
            &s(&user),
            &ldir,
            "-lP",
            "-lQ",
            "-o",
            &s(&exe2),
        ]);
        assert!(r.success, "{opt} broke the link: {}{}", r.stdout, r.stderr);
        assert_eq!(
            run_exe(&exe2),
            2,
            "{opt} disturbed ordering: -lP came first, so libP must win"
        );
    }
}

/// The negative half of the pair above: with a search-path option present, a
/// library named before its user must still fail to resolve.
///
/// Linux only, for the reason given on
/// `driver_library_named_before_its_user_does_not_resolve`: Apple's linker
/// resolves across every archive regardless of order, so the failure this
/// looks for cannot be produced there.
#[cfg(target_os = "linux")]
#[test]
fn driver_isystem_does_not_recover_a_library_named_too_early() {
    let w = WorkDir::new("isystem_early");
    let libdir = build_rival_archives(&w);
    std::fs::create_dir_all(w.join("inc")).unwrap();
    let user = w.write(
        "usr.c",
        "int which(void);\nint main(void){return which();}\n",
    );
    let ldir = format!("-L{}", libdir.to_string_lossy());
    let incdir = s(&w.join("inc"));

    // The baseline, without the option.
    let before = run_c17(&[&ldir, "-lQ", &s(&user), "-o", &s(&w.join("a"))]);
    assert!(
        !before.success,
        "an archive named before its user must not resolve: {}{}",
        before.stdout, before.stderr
    );

    // Adding a search-path option must not change that.
    for opt in ["-isystem", "-idirafter"] {
        let r = run_c17(&[
            opt,
            &incdir,
            &ldir,
            "-lQ",
            &s(&user),
            "-o",
            &s(&w.join("b")),
        ]);
        assert!(
            !r.success,
            "{opt} made link ordering fall back to its unordered shape: {}{}",
            r.stdout, r.stderr
        );
    }
}

/// A diagnostic from inside a directive is attributed like every other.
///
/// A directive handler pulls its own tokens, so they never pass the
/// linemarker remap in the main loop. `#pragma pack` captured its position
/// before remapping and handed it to `parse_pack_body`, which reports five
/// diagnostics from it -- so a malformed pragma cited the `.i` while the error
/// on the very next line cited the original file. Two diagnostics about one
/// file disagreeing on which file it is.
#[test]
fn driver_dot_i_attributes_pragma_diagnostics_to_the_original_file() {
    let w = WorkDir::new("i_pragma_diag");
    let src = w.write(
        "pp.i",
        "# 50 \"orig.c\"\n#pragma pack(bogus)\nint main(void){ return nope; }\n",
    );
    let r = run_c17(&["-c", &s(&src), "-o", &s(&w.join("pp.o"))]);
    assert!(
        !r.success,
        "the undeclared identifier should fail the compile"
    );

    assert!(
        r.stderr.contains("orig.c:50:"),
        "the pragma diagnostic was not attributed to orig.c:50:\n{}",
        r.stderr
    );
    assert!(
        r.stderr.contains("orig.c:51:"),
        "the following error was not attributed to orig.c:51:\n{}",
        r.stderr
    );
    // The physical positions in the preprocessed text must not survive.
    assert!(
        !r.stderr.contains("pp.i:2:") && !r.stderr.contains("pp.i:3:"),
        "a diagnostic still cites the position in the preprocessed text:\n{}",
        r.stderr
    );
}

/// `#ident` and `#sccs` are directives c17 knows, in both modes.
///
/// Both were named in the `.i` allowlist while having no dispatch arm, so
/// they fell through to the unknown-directive arm and warned -- in a `.c` as
/// well as a `.i`. gcc is silent about both. An allowlist that names a
/// directive the dispatcher does not handle claims support that is not there.
#[test]
fn driver_ident_and_sccs_are_accepted_quietly() {
    for (name, body) in [
        (
            "ident",
            "#ident \"version string\"\nint main(void){return 0;}\n",
        ),
        (
            "sccs",
            "#sccs \"version string\"\nint main(void){return 0;}\n",
        ),
    ] {
        for suffix in ["c", "i"] {
            let w = WorkDir::new(&format!("{name}_{suffix}"));
            let src = w.write(&format!("t.{suffix}"), body);
            let r = run_c17(&["-c", &s(&src), "-o", &s(&w.join("t.o"))]);
            assert!(
                r.success,
                "#{name} in a .{suffix} was rejected: {}{}",
                r.stdout, r.stderr
            );
            assert!(
                r.stderr.is_empty(),
                "#{name} in a .{suffix} produced a diagnostic:\n{}",
                r.stderr
            );
        }
    }
}

/// `-P` asks for the preprocessed text with no `# <line> "<file>"` markers.
/// It is what things that are not C compilers want — linker scripts, generated
/// headers, assembler input.
#[test]
fn driver_dash_p_suppresses_line_markers() {
    let w = WorkDir::new("dash_p");
    let src = w.write("p.c", "#define X 1\n\n\nint v = X;\n");
    let r = run_c17(&["-E", "-P", &s(&src)]);
    assert!(r.success, "-E -P failed: {}", r.stderr);
    assert!(
        !r.stdout.contains('#'),
        "-P output must carry no markers:\n{}",
        r.stdout
    );
    assert!(
        r.stdout.contains("int v = 1;"),
        "the text survives:\n{}",
        r.stdout
    );
    // Byte-for-byte what gcc produces for this input.
    assert_eq!(
        r.stdout, "int v = 1;\n",
        "unexpected layout: {:?}",
        r.stdout
    );
}

/// Without `-P` the markers are still mandated, so the two must not have been
/// conflated.
#[test]
fn driver_without_dash_p_line_markers_remain() {
    let w = WorkDir::new("no_dash_p");
    let src = w.write("q.c", "int v = 1;\n");
    let r = run_c17(&["-E", &s(&src)]);
    assert!(r.success, "-E failed: {}", r.stderr);
    assert!(
        r.stdout.contains("# 1 \""),
        "expected a marker:\n{}",
        r.stdout
    );
}

/// `-include <file>` processes the file as if `#include "<file>"` were the
/// first line of the source: after `-D`/`-U`, before the source, in order.
#[test]
fn driver_dash_include_injects_a_header() {
    let w = WorkDir::new("dash_include");
    w.write("one.h", "int one_thing = 1;\n");
    w.write("two.h", "int two_thing = 2;\n");
    let src = w.write("m.c", "int main(void) { return one_thing + two_thing; }\n");

    let r = run_c17(&[
        "-E",
        "-P",
        "-include",
        &s(&w.join("one.h")),
        "-include",
        &s(&w.join("two.h")),
        &s(&src),
    ]);
    assert!(r.success, "-E failed: {}", r.stderr);
    let one = r
        .stdout
        .find("one_thing = 1")
        .expect("first -include missing");
    let two = r
        .stdout
        .find("two_thing = 2")
        .expect("second -include missing");
    let main = r
        .stdout
        .find("int main")
        .expect("the source itself missing");
    assert!(one < two && two < main, "wrong order:\n{}", r.stdout);
}

/// The injected header has to reach the compiler, not just `-E` — the two
/// paths share a token vector, and getting the stream markers wrong breaks
/// only the one that parses.
#[test]
fn driver_dash_include_reaches_the_compiler() {
    let w = WorkDir::new("dash_include_compile");
    w.write("pre.h", "int from_header = 7;\n");
    let src = w.write("m.c", "int main(void) { return from_header; }\n");
    let exe = w.join("m.bin");

    let r = run_c17(&["-include", &s(&w.join("pre.h")), &s(&src), "-o", &s(&exe)]);
    assert!(r.success, "compile failed: {}", r.stderr);
    assert_eq!(run_exe(&exe), 7, "the injected header did not take effect");
}

/// A `-include` naming a file that is not there is an error, not silence.
#[test]
fn driver_dash_include_missing_file_is_an_error() {
    let w = WorkDir::new("dash_include_missing");
    let src = w.write("m.c", "int main(void) { return 0; }\n");
    let r = run_c17(&["-E", "-include", "no_such_header.h", &s(&src)]);
    assert!(!r.success, "a missing -include must fail:\n{}", r.stdout);
    assert!(
        r.stderr.contains("file not found"),
        "expected a not-found diagnostic, got:\n{}",
        r.stderr
    );
}

/// `-dM` dumps every macro in force as the `#define` that would make it,
/// instead of the preprocessed text.
#[test]
fn driver_dash_dm_dumps_macro_definitions() {
    let w = WorkDir::new("dash_dm");
    let src = w.write(
        "m.c",
        "#define OBJ 1\n#define FN(a,b) ((a)+(b))\n#define EMPTY\n\
         #define VAR(...) f(__VA_ARGS__)\n#define STR(x) #x\n#define CAT(a,b) a##b\n\
         #define GNU(a, rest...) g(rest)\n\
         #define OPT(a,...) a __VA_OPT__(, __VA_ARGS__)\n\
         #define OPTP(...) __VA_OPT__(f(a,b)) end\n\
         #define OPTS(...) #__VA_OPT__(q)\nint v;\n",
    );
    let r = run_c17(&["-dM", "-E", &s(&src)]);
    assert!(r.success, "-dM failed: {}", r.stderr);

    for want in [
        "#define OBJ 1",
        "#define FN(a,b) ((a)+(b))",
        "#define VAR(...) f(__VA_ARGS__)",
        // The `#` and `##` operators are put back, and parameters are named
        // rather than shown as the indices the body actually stores.
        "#define STR(x) #x",
        "#define CAT(a,b) a##b",
        // The GNU named-variadic spelling round-trips as itself.
        "#define GNU(a,rest...) g(rest)",
        // The group markers are flat -- one token for `__VA_OPT__(` and one
        // for `)` -- so without arms of their own they fell to the catch-all
        // and printed `<ident?>` at each end.
        "#define OPT(a,...) a __VA_OPT__(, __VA_ARGS__)",
        "#define OPTP(...) __VA_OPT__(f(a,b)) end",
        "#define OPTS(...) #__VA_OPT__(q)",
    ] {
        assert!(
            r.stdout.contains(want),
            "expected {:?} in:\n{}",
            want,
            r.stdout
        );
    }
    assert!(
        r.stdout.lines().any(|l| l.trim_end() == "#define EMPTY"),
        "an empty replacement list still gets a line:\n{}",
        r.stdout
    );

    // The source's own text is not the output.
    assert!(
        !r.stdout.contains("int v;"),
        "-dM replaces the text:\n{}",
        r.stdout
    );

    // Predefines are in there too, which is what `-dM` is usually asked for.
    assert!(
        r.stdout.contains("#define __STDC__ 1"),
        "missing predefines"
    );

    // The dynamic builtins have no replacement list to print; gcc omits them.
    for absent in [
        "#define __FILE__",
        "#define __LINE__",
        "#define __COUNTER__",
    ] {
        assert!(!r.stdout.contains(absent), "{} should be omitted", absent);
    }
}

/// The macro table is a `HashMap`, whose iteration order differs per process.
/// `-dM` sorts, or its output would differ run to run.
#[test]
fn driver_dash_dm_output_is_deterministic() {
    let w = WorkDir::new("dash_dm_det");
    let src = w.write("m.c", "#define B 2\n#define A 1\n#define C 3\nint v;\n");
    let first = run_c17(&["-dM", "-E", &s(&src)]);
    let second = run_c17(&["-dM", "-E", &s(&src)]);
    assert!(first.success && second.success);
    assert_eq!(first.stdout, second.stdout, "-dM output must not vary");

    let names: Vec<&str> = first
        .stdout
        .lines()
        .filter_map(|l| l.strip_prefix("#define "))
        .map(|l| l.split(['(', ' ']).next().unwrap_or(""))
        .collect();
    let mut sorted = names.clone();
    sorted.sort_unstable();
    assert_eq!(names, sorted, "-dM output must be sorted by name");
}

/// `-M` and `-MM` write a make rule naming what the source depends on, instead
/// of compiling it. This is how a make-based build tracks header changes, and
/// c17 had no way to produce one.
#[test]
fn driver_dash_mm_writes_a_dependency_rule() {
    let w = WorkDir::new("dash_mm");
    w.write("local.h", "int local_thing;\n");
    let src = w.write(
        "d.c",
        "#include \"local.h\"\n#include <stdio.h>\nint main(void){return 0;}\n",
    );

    let r = run_c17(&["-MM", &s(&src)]);
    assert!(r.success, "-MM failed: {}", r.stderr);
    let rule = r.stdout.trim_end();
    assert!(
        rule.starts_with("d.o:"),
        "target should be the source renamed .o: {:?}",
        rule
    );
    assert!(
        rule.contains("local.h"),
        "the user header is a prerequisite: {:?}",
        rule
    );
    // `-MM` leaves out headers found on a system path. The `<>` vs `""`
    // spelling is not the test — where it resolved is.
    assert!(
        !rule.contains("stdio.h"),
        "-MM omits system headers: {:?}",
        rule
    );

    // Nothing was compiled.
    assert!(!w.join("d.o").exists(), "-MM must not produce an object");
}

/// A header found through `-I` is the project's own, so `-MM` lists it,
/// however it was spelled. Every directory on the `<...>` chain used to count
/// as a system one, and `-MM` dropped `-I` headers along with `<stdio.h>`.
#[test]
fn driver_dash_mm_lists_dash_i_headers() {
    let w = WorkDir::new("dash_mm_dash_i");
    std::fs::create_dir(w.join("inc")).unwrap();
    std::fs::write(w.join("inc/mine.h"), "int mine;\n").unwrap();
    let src = w.write(
        "d.c",
        "#include <mine.h>\n#include <stdio.h>\nint main(void){return 0;}\n",
    );

    let inc = s(&w.join("inc"));
    let r = run_c17(&["-MM", "-I", &inc, &s(&src)]);
    assert!(r.success, "-MM failed: {}", r.stderr);
    assert!(
        r.stdout.contains("mine.h"),
        "-I header missing: {:?}",
        r.stdout
    );
    assert!(
        !r.stdout.contains("stdio.h"),
        "system header listed: {:?}",
        r.stdout
    );
}

/// `-M` keeps the system headers `-MM` drops.
#[test]
fn driver_dash_m_includes_system_headers() {
    let w = WorkDir::new("dash_m");
    let src = w.write("d.c", "#include <stdio.h>\nint main(void){return 0;}\n");
    let r = run_c17(&["-M", &s(&src)]);
    assert!(r.success, "-M failed: {}", r.stderr);
    assert!(
        r.stdout.contains("stdio.h"),
        "-M lists system headers:\n{}",
        r.stdout
    );
}

/// `-MT` names the target; `-MP` adds a bare rule per header so that deleting
/// one does not break the build before the makefile is regenerated.
#[test]
fn driver_dependency_rule_target_and_phony() {
    let w = WorkDir::new("dash_mt");
    w.write("local.h", "int local_thing;\n");
    let src = w.write("d.c", "#include \"local.h\"\nint main(void){return 0;}\n");

    let r = run_c17(&["-MM", "-MT", "obj/d.o", &s(&src)]);
    assert!(r.success, "-MT failed: {}", r.stderr);
    assert!(
        r.stdout.starts_with("obj/d.o:"),
        "-MT names the target:\n{}",
        r.stdout
    );

    let r = run_c17(&["-MM", "-MP", &s(&src)]);
    assert!(r.success, "-MP failed: {}", r.stderr);
    let phony: Vec<&str> = r.stdout.lines().filter(|l| l.ends_with(':')).collect();
    assert_eq!(
        phony.len(),
        1,
        "one bare rule, for the header only:\n{}",
        r.stdout
    );
    assert!(
        phony[0].contains("local.h"),
        "the bare rule names the header:\n{}",
        r.stdout
    );
}

/// `-MD` and `-MMD` are side outputs: the rule goes to a file *and* the source
/// is still compiled. Putting them in the `-E` branch would have lost that.
#[test]
fn driver_dash_mmd_writes_the_rule_and_still_compiles() {
    let w = WorkDir::new("dash_mmd");
    w.write("local.h", "int local_thing;\n");
    let src = w.write("d.c", "#include \"local.h\"\nint main(void){return 0;}\n");
    let obj = w.join("d.o");

    let r = run_c17(&["-MMD", "-c", &s(&src), "-o", &s(&obj)]);
    assert!(r.success, "-MMD failed: {}", r.stderr);
    assert!(obj.exists(), "-MMD must still compile");

    // The `.d` is `-o`'s path with the suffix replaced. It happens to equal
    // the source renamed `.d` here only because the object shares the source's
    // stem and directory; `driver_dependency_rule_follows_dash_o` is the one
    // that tells the two rules apart.
    let dep = w.join("d.d");
    assert!(dep.exists(), "-MMD writes a .d named from -o");
    let rule = std::fs::read_to_string(&dep).unwrap();
    assert!(rule.contains("local.h"), "unexpected rule: {:?}", rule);
}

/// `-MF` says where the rule goes, and then nothing goes to stdout.
#[test]
fn driver_dash_mf_redirects_the_rule() {
    let w = WorkDir::new("dash_mf");
    w.write("local.h", "int local_thing;\n");
    let src = w.write("d.c", "#include \"local.h\"\nint main(void){return 0;}\n");
    let out = w.join("custom.d");

    let r = run_c17(&["-MM", "-MF", &s(&out), &s(&src)]);
    assert!(r.success, "-MF failed: {}", r.stderr);
    assert!(
        r.stdout.is_empty(),
        "-MF means nothing on stdout: {:?}",
        r.stdout
    );
    let rule = std::fs::read_to_string(&out).unwrap();
    assert!(rule.contains("local.h"), "unexpected rule: {:?}", rule);
}

/// A header reached twice is one prerequisite, not two — and an include guard
/// skipping the second read must not lose it either.
#[test]
fn driver_dependency_rule_lists_each_header_once() {
    let w = WorkDir::new("dash_mm_once");
    w.write("g.h", "#ifndef G_H\n#define G_H\nint g;\n#endif\n");
    let src = w.write(
        "d.c",
        "#include \"g.h\"\n#include \"g.h\"\nint main(void){return 0;}\n",
    );
    let r = run_c17(&["-MM", &s(&src)]);
    assert!(r.success, "-MM failed: {}", r.stderr);
    assert_eq!(
        r.stdout.matches("g.h").count(),
        1,
        "a header included twice is one prerequisite:\n{}",
        r.stdout
    );
}

/// `-include` of a bundled header has to name the header and pass its text,
/// not the other way round. Reversed, the filename was tokenized as the source
/// and the header body became the stream's name.
#[test]
fn driver_dash_include_finds_a_bundled_header() {
    let w = WorkDir::new("dash_include_builtin");
    let src = w.write("m.c", "int main(void) { return (int)true - 1; }\n");
    let exe = w.join("m.bin");
    let r = run_c17(&["-include", "stdbool.h", &s(&src), "-o", &s(&exe)]);
    assert!(r.success, "compile failed: {}", r.stderr);
    assert_eq!(run_exe(&exe), 0, "`true` should have expanded to 1");
}

/// A dependency rule built from a translation unit that did not preprocess is
/// incomplete, and exiting 0 would have a makefile record it as authoritative.
#[test]
fn driver_dependency_rule_fails_when_preprocessing_did() {
    let w = WorkDir::new("dep_exit");
    let src = w.write("d.c", "#include \"no_such_header.h\"\nint v;\n");
    let r = run_c17(&["-MM", &s(&src)]);
    assert!(
        !r.success,
        "a missing header must fail the rule:\n{}",
        r.stdout
    );
    assert!(
        r.stderr.contains("file not found"),
        "expected the not-found diagnostic, got:\n{}",
        r.stderr
    );
}

/// The `.d` file and the rule's target both come from `-o` for the compiling
/// forms. Deriving them from the *source* wrote `./sub/dep.d` naming `dep.o`
/// for an object the build had asked to put in `build/`, so every out-of-tree
/// `-MMD -o $@` build lost its dependency tracking and littered the tree.
#[test]
fn driver_dependency_rule_follows_dash_o() {
    let w = WorkDir::new("dep_dash_o");
    std::fs::create_dir(w.join("build")).unwrap();
    std::fs::create_dir(w.join("sub")).unwrap();
    std::fs::write(w.join("sub/dep.c"), "int v;\n").unwrap();
    let src = s(&w.join("sub/dep.c"));
    let obj = s(&w.join("build/foo.o"));

    let r = run_c17(&["-MMD", "-c", &src, "-o", &obj]);
    assert!(r.success, "-MMD failed: {}", r.stderr);

    let dep = w.join("build/foo.d");
    assert!(dep.exists(), "the .d is named from -o, not from the source");
    assert!(!w.join("sub/dep.d").exists(), "nothing beside the source");
    let rule = std::fs::read_to_string(&dep).unwrap();
    assert!(
        rule.starts_with(&format!("{}:", obj)),
        "the target is -o verbatim, got: {:?}",
        rule
    );
}

/// Without `-o` the `.d` and the target come from the source's *basename*, in
/// the working directory — the same rule `-c` uses for the object file.
#[test]
fn driver_dependency_rule_without_dash_o_uses_the_basename() {
    let w = WorkDir::new("dep_no_dash_o");
    std::fs::create_dir(w.join("sub")).unwrap();
    std::fs::write(w.join("sub/dep.c"), "int v;\n").unwrap();

    let out = std::process::Command::new(env!("CARGO_BIN_EXE_c17"))
        .args(["-MMD", "-c", "sub/dep.c"])
        .current_dir(w.path())
        .output()
        .expect("failed to run c17");
    assert!(
        out.status.success(),
        "-MMD failed: {}",
        String::from_utf8_lossy(&out.stderr)
    );

    assert!(
        w.join("dep.d").exists(),
        "the .d lands in the working directory"
    );
    let rule = std::fs::read_to_string(w.join("dep.d")).unwrap();
    assert!(
        rule.starts_with("dep.o:"),
        "target is the basename: {:?}",
        rule
    );
}

/// For `-M`/`-MM` the rule *is* the output, so `-o` names it.
#[test]
fn driver_dash_m_honors_dash_o() {
    let w = WorkDir::new("dep_m_dash_o");
    let src = w.write("d.c", "int v;\n");
    let out = w.join("out.d");

    let r = run_c17(&["-MM", "-o", &s(&out), &s(&src)]);
    assert!(r.success, "-MM -o failed: {}", r.stderr);
    assert!(
        r.stdout.is_empty(),
        "-o means nothing on stdout: {:?}",
        r.stdout
    );
    assert!(out.exists(), "-M/-MM write the rule to -o");
    let rule = std::fs::read_to_string(&out).unwrap();
    // The target still comes from the source: `-o` named the file, not the
    // thing being built.
    assert!(rule.starts_with("d.o:"), "unexpected target: {:?}", rule);
}

/// gcc joins repeated `-MT` with a space; a second one used to be a clap error.
#[test]
fn driver_dash_mt_is_repeatable() {
    let w = WorkDir::new("dep_mt_repeat");
    let src = w.write("d.c", "int v;\n");
    let r = run_c17(&["-MM", "-MT", "a.o", "-MT", "b.o", &s(&src)]);
    assert!(r.success, "repeated -MT failed: {}", r.stderr);
    assert!(
        r.stdout.starts_with("a.o b.o:"),
        "unexpected target:\n{}",
        r.stdout
    );
}

/// `-E` on an assembler operand preprocesses it. Not assembling is not the
/// same as producing nothing, which is what it used to do: an empty file, rc=0.
#[test]
fn driver_preprocess_an_assembler_operand() {
    let w = WorkDir::new("preprocess_asm");
    let src = w.write(
        "a.S",
        "#define REG %rax\n.text\n.globl foo\nfoo:\n  mov REG, REG\n  ret\n",
    );
    let r = run_c17(&["-E", &s(&src)]);
    assert!(r.success, "-E on .S failed: {}", r.stderr);
    assert!(
        r.stdout.contains("mov %rax, %rax"),
        "the macro should have expanded:\n{}",
        r.stdout
    );
    // And still no object: -E means no compilation.
    assert!(!w.join("a.o").exists(), "-E must not assemble");
}

/// A byte-order mark on a `.S` operand is stripped before `as` sees it.
///
/// Every other reader strips it -- the `#include` reader, the `-E` path and
/// the compiling path all call `strip_bom` -- but the `.S` preprocessing step
/// read the file raw, so `as` took the leading 0xEF as the first character of
/// a mnemonic. The tell was that `-E` on the same file was already clean:
/// the operand preprocessed correctly and then failed to assemble.
#[test]
fn driver_bom_on_dot_s_operand_assembles() {
    let w = WorkDir::new("bom_asm");
    let src = w.write("bom.S", "\u{feff}.text\n.globl bom_fn\nbom_fn:\n\tret\n");
    let obj = w.join("bom.o");

    let r = run_c17(&["-c", &s(&src), "-o", &s(&obj)]);
    assert!(
        r.success && obj.exists(),
        "a BOM'd .S must assemble:\n{}{}",
        r.stdout,
        r.stderr
    );

    // `-E` was already correct; assert the two paths agree rather than
    // asserting either one's spelling.
    let e = run_c17(&["-E", &s(&src)]);
    assert!(e.success, "-E on a BOM'd .S failed: {}", e.stderr);
    assert!(
        !e.stdout.starts_with('\u{feff}'),
        "-E must not re-emit the BOM: {:?}",
        &e.stdout[..e.stdout.len().min(16)]
    );
}

/// `-M`/`-MM` writing several sources' rules into one file is refused.
///
/// `dependency_sink` sends every source's rule to the same path and
/// `write_dependency_rule` truncates, so the file ended up holding only the
/// last source's rule -- with no diagnostic. That is silently wrong in the one
/// way a dependency file cannot afford: make sees no prerequisites for the
/// sources whose rules were dropped and stops rebuilding them when their
/// headers change.
///
/// `-o` and `-MF` are both spellings of the same single destination.
#[test]
fn driver_deps_refuse_several_sources_into_one_file() {
    let w = WorkDir::new("deps_multi");
    let a = w.write("a.c", "int a;\n");
    let b = w.write("b.c", "int b;\n");
    let out = w.join("out.d");

    for sink in [vec!["-o"], vec!["-MF"]] {
        for mode in ["-M", "-MM"] {
            let dest = s(&out);
            let mut args = vec![mode];
            args.extend(sink.iter().copied());
            args.push(&dest);
            let (sa, sb) = (s(&a), s(&b));
            args.push(&sa);
            args.push(&sb);

            let r = run_c17(&args);
            assert!(
                !r.success,
                "{mode} {sink:?} with two sources must be refused, got:\n{}{}",
                r.stdout, r.stderr
            );
            assert!(
                !out.exists(),
                "{mode} {sink:?}: refused, so no truncated file should be left behind"
            );
        }
    }
}

/// One source keeps working, and so does the multi-source form that has
/// somewhere to put every rule.
#[test]
fn driver_deps_allow_one_source_and_stdout() {
    let w = WorkDir::new("deps_ok");
    let a = w.write("a.c", "int a;\n");
    let b = w.write("b.c", "int b;\n");
    let out = w.join("one.d");

    let r = run_c17(&["-M", "-o", &s(&out), &s(&a)]);
    assert!(r.success, "-M -o with one source failed: {}", r.stderr);
    let rule = std::fs::read_to_string(&out).expect("no dependency file written");
    assert!(rule.starts_with("a.o:"), "unexpected rule: {rule:?}");

    // Several sources are fine when the rules are not sharing one file:
    // stdout takes all of them.
    let r = run_c17(&["-M", &s(&a), &s(&b)]);
    assert!(r.success, "-M to stdout failed: {}", r.stderr);
    assert!(
        r.stdout.contains("a.o:") && r.stdout.contains("b.o:"),
        "both rules should reach stdout: {:?}",
        r.stdout
    );
}

/// An unrecognised `-f` flag is refused; a known-ignorable one is silent.
///
/// The `-f*` arm of `preprocess_args` used to discard every flag it did not
/// handle, without a word. That is worse than either honouring it or rejecting
/// it, because a build system cannot tell a flag that took effect from one
/// that was thrown away — which is how `-fpermissive` appeared not to work
/// when it had simply never reached the driver, and how `-fno-builtin` sat
/// parsed-and-unread for as long as it did. gcc errors on an unknown `-f`,
/// and so does c17; `cc/f_options.rs` classifies the ones it knows.
#[test]
fn driver_unknown_f_flag_is_reported_not_swallowed() {
    let src = create_c_file("driver_fflag", "int main(void){return 0;}\n");
    let path = src.path().to_string_lossy().to_string();

    // Quiet: c17 has a considered answer for each of these.
    for flag in [
        "-fno-strict-aliasing", // CPython's configure passes this
        "-fwrapv",              // the torture suite's dg-options do
        "-fvisibility=hidden",  // a value-carrying form
        "-fno-tree-dse",        // gcc-internal pass c17 has no equivalent of
        "-fomit-frame-pointer",
    ] {
        let r = run_c17(&[flag, "-S", "-o", "/dev/null", &path]);
        assert!(r.success, "{flag} should be accepted:\n{}", r.stderr);
        assert!(r.stderr.is_empty(), "{flag}:\n{}", r.stderr);
    }

    // Refused: c17 has no idea what these are, and neither has gcc.
    for flag in ["-fzzznonsense", "-fwibble", "-fno-such-option"] {
        let r = run_c17(&[flag, "-S", "-o", "/dev/null", &path]);
        assert!(!r.success, "{flag} was accepted:\n{}", r.stderr);
        assert_eq!(
            r.stderr,
            format!("c17: error: unrecognized command-line option '{flag}'\n")
        );
    }
}

/// `-fgnu89-inline` selects GNU89 inline semantics, which are the *opposite*
/// of C99's on the `extern` question.
///
/// C99 6.7.4p6: a plain `inline` with no `extern` declaration provides no
/// external definition, so no out-of-line body is emitted, and it is
/// `extern inline` that provides one. GNU89 has it the other way round.
///
/// The flag used to be accepted and ignored, so a program compiled with it
/// got C99 semantics and failed to link.
#[test]
fn driver_fgnu89_inline_flips_which_inline_emits_a_body() {
    let src = create_c_file(
        "driver_gnu89",
        "inline void f(int x) { (void)x; }\n\
         extern inline void g(int x) { (void)x; }\n\
         int main(void){ f(1); g(2); return 0; }\n",
    );
    let path = src.path().to_string_lossy().to_string();

    // (flags, the one of `f`/`g` that must have an out-of-line body)
    let cases: &[(&[&str], &str, &str)] = &[
        (&[], "g", "f"),
        (&["-fgnu89-inline"], "f", "g"),
        (&["-fno-gnu89-inline"], "g", "f"),
        // The last of the pair on the command line wins, as in gcc.
        (&["-fgnu89-inline", "-fno-gnu89-inline"], "g", "f"),
        (&["-fno-gnu89-inline", "-fgnu89-inline"], "f", "g"),
    ];

    // The host's own format, plus both Darwin triples so the Mach-O spelling
    // is exercised wherever this runs.
    let targets = [
        "",
        "--target=aarch64-apple-darwin",
        "--target=x86_64-apple-darwin",
    ];

    for target in targets {
        for (flags, emitted, absent) in cases {
            let mut args: Vec<&str> = flags.to_vec();
            if !target.is_empty() {
                args.push(target);
            }
            args.extend(["-S", "-o", "-", &path]);
            let r = run_c17(&args);
            assert!(
                r.success,
                "{target} {flags:?} should compile:\n{}",
                r.stderr
            );
            let defines = |name: &str| defines_label(&r.stdout, name);
            assert!(
                defines(emitted),
                "{target} {flags:?}: `{emitted}` should have an out-of-line body:\n{}",
                r.stdout
            );
            assert!(
                !defines(absent),
                "{target} {flags:?}: `{absent}` should have none:\n{}",
                r.stdout
            );
        }
    }
}

/// Under `-fgnu89-inline`, as under the attribute, an `extern inline` body
/// is inline-only: the real definition may follow it, and nothing else may
/// follow a definition. Whether a definition is inline-only is read off its
/// own specifiers alone, so an `extern` elsewhere leaves a plain `inline`
/// definition the real one. Each case is what gcc does.
#[test]
fn driver_fgnu89_inline_definition_order() {
    // (name, source, Some(the error) or None for a unit that defines `g`)
    let cases: &[(&str, &str, Option<&str>)] = &[
        (
            "gnu89_inline_only_then_real",
            "extern inline int g(void) { return 1; }\nint g(void) { return 0; }\n",
            None,
        ),
        (
            "gnu89_inline_only_then_inline",
            "extern inline int g(void) { return 1; }\ninline int g(void) { return 0; }\n",
            None,
        ),
        (
            "gnu89_extern_decl_then_inline",
            "extern int g(void);\ninline int g(void) { return 0; }\n",
            None,
        ),
        (
            "gnu89_inline_then_extern_inline_decl",
            "inline int g(void) { return 0; }\nextern inline int g(void);\n",
            None,
        ),
        (
            "gnu89_real_then_inline_only",
            "int g(void) { return 0; }\nextern inline int g(void) { return 1; }\n",
            Some("redefinition of 'g'"),
        ),
        (
            "gnu89_two_inline_only",
            "extern inline int g(void) { return 1; }\nextern inline int g(void) { return 1; }\n",
            Some("redefinition of 'g'"),
        ),
        // A `static` declaration takes over a name declared `extern inline`
        // (gcc.c-torture `compile/20021120-1`, `-2`).
        (
            "gnu89_inline_only_then_static",
            "extern inline int g(void) { return 1; }\nstatic int g(void) { return 0; }\n",
            None,
        ),
        (
            "gnu89_inline_only_then_static_inline",
            "extern inline int g(void) { return 1; }\nstatic inline int g(void) { return 0; }\n",
            None,
        ),
        (
            "gnu89_decl_inline_only_then_static",
            "int g(void);\nextern inline int g(void) { return 1; }\nstatic int g(void) { return 0; }\n",
            None,
        ),
        (
            "gnu89_extern_inline_decl_then_static",
            "extern inline int g(void);\nstatic int g(void) { return 0; }\n",
            None,
        ),
        (
            "gnu89_static_decl_then_extern_inline",
            "static int g(void);\nextern inline int g(void) { return 0; }\n",
            None,
        ),
        (
            "gnu89_static_then_inline_only",
            "static int g(void) { return 0; }\nextern inline int g(void) { return 1; }\n",
            Some("redefinition of 'g'"),
        ),
        (
            "gnu89_decl_then_static",
            "int g(void);\nstatic int g(void) { return 0; }\n",
            Some("static declaration of 'g' follows non-static declaration"),
        ),
        (
            "gnu89_real_then_static",
            "extern inline int g(void) { return 1; }\nint g(void) { return 0; }\n\
             static int g(void) { return 0; }\n",
            Some("redefinition of 'g'"),
        ),
    ];
    for (name, body, error) in cases {
        let src = create_c_file(name, &format!("{body}int main(void) {{ return g(); }}\n"));
        let path = src.path().to_string_lossy().to_string();
        let r = run_c17(&["-fgnu89-inline", "-S", "-o", "-", &path]);
        match error {
            Some(msg) => assert!(
                !r.success && r.stderr.contains(msg),
                "{name}: expected `{msg}`:\n{}",
                r.stderr
            ),
            None => {
                assert!(r.success, "{name} should compile:\n{}", r.stderr);
                assert!(
                    defines_label(&r.stdout, "g"),
                    "{name}: `g` should have an out-of-line body:\n{}",
                    r.stdout
                );
                // The static one's symbol is local.
                let globl = format!(".globl {}g", crate::common::asm_prefix(&r.stdout, "main"));
                assert_eq!(
                    r.stdout.lines().any(|line| line.trim() == globl),
                    !name.contains("static"),
                    "{name}: `g` binding:\n{}",
                    r.stdout
                );
            }
        }
    }
}

/// Is `name` defined as a label in this assembly?
///
/// The symbol prefix is read off the output rather than assumed: Mach-O
/// spells every C identifier with a leading underscore, and `main` is in
/// every program this asks about, so it calibrates the answer. Deciding
/// from `cfg!(target_os)` is wrong the moment the test names a `--target`,
/// and deciding it is empty is wrong on a macOS host -- this test has now
/// been wrong both ways.
fn defines_label(asm: &str, name: &str) -> bool {
    let label = format!("{}{name}:", crate::common::asm_prefix(asm, "main"));
    asm.lines().any(|line| line.trim_start() == label)
}

// ============================================================================
// A flag given twice is the last one winning, not an error
// ============================================================================

/// Build systems concatenate flag lists, so a command line carrying `-w` or
/// `-g` twice is ordinary. gcc and clang both accept it; c17 answered
/// `error: the argument '-w' cannot be used multiple times` and failed the
/// build for a reason nothing in the user's own makefile shows.
///
/// The repeats below are deliberately mixed -- a bare switch, an
/// interleaving, a `-std=` that the driver rewrites before clap sees it --
/// because `args_override_self` is a property of the whole command rather
/// than of any one argument.
#[test]
fn driver_repeated_flags_are_accepted() {
    let work = WorkDir::new("repeated_flags");
    let src = work.write("a.c", "int main(void){return 0;}\n");
    let out = work.join("a.out");

    for flags in [
        vec!["-w", "-w"],
        vec!["-g", "-g"],
        vec!["-w", "-g", "-w"],
        vec!["-std=c17", "-std=c17"],
        vec!["-fpermissive", "-fpermissive"],
    ] {
        let mut args: Vec<&str> = flags.clone();
        let src_s = s(&src);
        let out_s = s(&out);
        args.extend(["-o", &out_s, &src_s]);
        let run = run_c17(&args);
        assert!(
            run.success,
            "c17 rejected repeated flags {flags:?}:\n{}",
            run.stderr
        );
    }
}

/// The last occurrence is the one that takes effect, as it does for gcc.
/// `-O0` after `-O2` must really turn the optimizer off, rather than leaving
/// the first setting in place.
#[test]
fn driver_repeated_flag_last_one_wins() {
    let work = WorkDir::new("last_wins");
    // A branch on a variable that only propagation proves zero survives at
    // -O0 and is folded from -O1 up, so the assembly says which level
    // actually ran. (A constant condition would not do: its arm is dropped
    // at every level.)
    let src = work.write(
        "a.c",
        "extern int missing(void);\nint f(void){ int z = 0; if (z) return missing(); return 1; }\n",
    );
    let asm = work.join("a.s");

    let asm_s = s(&asm);
    let src_s = s(&src);
    let run = run_c17(&["-O2", "-O0", "-S", "-o", &asm_s, &src_s]);
    assert!(run.success, "compile failed:\n{}", run.stderr);
    let text = std::fs::read_to_string(&asm).expect("no assembly");
    assert!(
        text.contains("missing"),
        "-O0 after -O2 did not disable the optimizer:\n{text}"
    );

    let run = run_c17(&["-O0", "-O2", "-S", "-o", &asm_s, &src_s]);
    assert!(run.success, "compile failed:\n{}", run.stderr);
    let text = std::fs::read_to_string(&asm).expect("no assembly");
    assert!(
        !text.contains("missing"),
        "-O2 after -O0 did not enable the optimizer:\n{text}"
    );
}

// An argument that is not valid UTF-8 is reported, not a panic.
#[test]
fn c17_non_utf8_argument_is_reported() {
    plib::testing::assert_non_utf8_argument_rejected("c17", &[]);
}

// A failed write of the help text is a write error, not a silent success.
#[cfg(target_os = "linux")]
#[test]
fn help_write_error_on_full_device() {
    plib::testing::assert_write_error_message_on_full_device("c17", &["--help"], b"", 1);
}

/// POSIX XBD 12.2 Guideline 10: `--` ends option processing, so every word
/// after it is an operand and must not be rewritten, rejected as an unknown
/// option, or acted on as a driver query by `preprocess_args_from`.
#[test]
fn driver_double_dash_terminates_options() {
    let w = WorkDir::new("double_dash");
    w.write("-funknown.c", "int fu(void) { return 1; }\n");
    w.write("-Wl,bad.c", "int wl(void) { return 2; }\n");
    w.write("-dumpmachine", "int dm(void) { return 3; }\n");
    w.write("-o", "int oo(void) { return 4; }\n");

    let run_in = |args: &[&str]| {
        Command::new(env!("CARGO_BIN_EXE_c17"))
            .args(args)
            .current_dir(w.path())
            .output()
            .expect("failed to run c17")
    };

    for (args, expected_obj) in [
        (&["-c", "--", "-funknown.c"][..], "-funknown.o"),
        (&["-c", "--", "-Wl,bad.c"][..], "-Wl,bad.o"),
        (
            &["-c", "-x", "c", "--", "-dumpmachine"][..],
            "-dumpmachine.o",
        ),
        (&["-c", "-x", "c", "--", "-o"][..], "-o.o"),
    ] {
        let out = run_in(args);
        assert!(
            out.status.success(),
            "c17 {args:?} failed: stdout={:?} stderr={:?}",
            String::from_utf8_lossy(&out.stdout),
            String::from_utf8_lossy(&out.stderr)
        );
        assert!(
            w.join(expected_obj).exists(),
            "c17 {args:?} did not create {expected_obj}"
        );
    }
}

/// An option's value (`-o --`, `-o -undef`) must not be mistaken for a bare
/// `--` terminator or `-undef` flag during argument preprocessing.
#[test]
fn driver_option_values_do_not_trigger_flag_scans() {
    let w = WorkDir::new("optval_isolation");
    w.write("a.c", "int a(void) { return 1; }\n");
    w.write(
        "ssp.c",
        "#ifdef __SSP__\nint has_ssp = __SSP__;\n#else\nint no_ssp = 1;\n#endif\n",
    );

    let run_in = |args: &[&str]| {
        Command::new(env!("CARGO_BIN_EXE_c17"))
            .args(args)
            .current_dir(w.path())
            .output()
            .expect("failed to run c17")
    };

    // `-g` is appended to the trailer spliced before `--`; `-o --` names a
    // file, not the option terminator, so `-g` must not be spliced between
    // `-o` and `--`.
    let out = run_in(&["-g", "-c", "-o", "--", "a.c"]);
    assert!(
        out.status.success(),
        "c17 -g -c -o -- a.c failed: {}",
        String::from_utf8_lossy(&out.stderr)
    );
    assert!(w.join("--").exists(), "expected output file '--'");
    assert!(
        !w.join("-g").exists(),
        "trailer '-g' was stolen as -o value"
    );

    // `-o -undef` names an output file, not the `-undef` flag, so
    // `-fstack-protector` must still predefine `__SSP__`.
    let out = run_in(&["-fstack-protector", "-E", "-o", "-undef", "ssp.c"]);
    assert!(
        out.status.success(),
        "c17 -fstack-protector -E -o -undef ssp.c failed: {}",
        String::from_utf8_lossy(&out.stderr)
    );
    let body = std::fs::read_to_string(w.join("-undef")).expect("expected '-undef'");
    assert!(
        body.contains("has_ssp"),
        "`-o -undef` falsely suppressed __SSP__:\n{body}"
    );
}

/// POSIX `-R directory` permits commas in directory names; passing it via
/// `-Wl,-rpath,<dir>` splits on commas and injects spurious linker arguments.
#[test]
fn driver_runpath_directory_with_comma() {
    let w = WorkDir::new("rpath_comma");
    let comma_dir = w.join("dir,with,comma");
    std::fs::create_dir_all(&comma_dir).expect("mkdir");
    let src = w.write("main.c", "int main(void) { return 0; }\n");
    let exe = w.join("prog");

    let r = run_c17(&["-R", &s(&comma_dir), "-o", &s(&exe), &s(&src)]);
    assert!(
        r.success,
        "-R with a comma in the directory path failed:\n{}",
        r.stderr
    );
    assert_eq!(run_exe(&exe), 0);

    #[cfg(target_os = "linux")]
    {
        let lib_src = w.write("libfoo.c", "int foo_fn(void) { return 42; }\n");
        let lib_so = comma_dir.join("libfoo.so");
        let r = run_c17(&["-G", "-o", &s(&lib_so), &s(&lib_src)]);
        assert!(r.success, "failed to build libfoo.so:\n{}", r.stderr);

        let user_src = w.write(
            "usefoo.c",
            "int foo_fn(void);\nint main(void) { return foo_fn() - 42; }\n",
        );
        let use_exe = w.join("usefoo");
        let r = run_c17(&[
            "-L",
            &s(&comma_dir),
            "-R",
            &s(&comma_dir),
            "-o",
            &s(&use_exe),
            &s(&user_src),
            "-l",
            "foo",
        ]);
        assert!(
            r.success,
            "failed to link against libfoo.so in comma dir:\n{}",
            r.stderr
        );
        assert_eq!(run_exe(&use_exe), 0, "runtime rpath did not resolve libfoo");
    }
}

/// Error counts from a failing `.S` operand under `-E` must be reset before
/// the next operand runs, so a subsequent valid file is not falsely diagnosed
/// as failing preprocessing too.
#[test]
fn driver_asm_error_state_does_not_leak_to_next_operand() {
    let w = WorkDir::new("asm_noleak");
    let bad = w.write("bad.S", "#error boom_in_S\n");
    let good = w.write("good.c", "int ok_after_bad_s = 1;\n");

    let r = run_c17(&["-E", &s(&bad), &s(&good)]);
    assert!(!r.success);
    assert!(
        r.stdout.contains("ok_after_bad_s"),
        "good.c should still be preprocessed after bad.S:\n{}",
        r.stdout
    );
    assert!(
        !r.stderr.contains("good.c"),
        "stale error count from bad.S poisoned good.c:\n{}",
        r.stderr
    );
}

/// `-S` stops before assembly, so plain `.s` operands must not be handed to
/// `as`, and `.S` operands must be preprocessed without assembling.
#[test]
fn driver_dash_s_does_not_assemble_asm_operands() {
    let w = WorkDir::new("s_no_asm");
    let bad_asm = w.write("not_asm.s", "this is not valid assembly !!!\n");
    let r = run_c17(&["-S", &s(&bad_asm)]);
    assert!(
        r.success,
        "-S must not invoke the assembler on a .s operand:\n{}",
        r.stderr
    );
}

/// `-S -o` with several sources, and `-c -o` with multiple inputs including
/// assembly operands, must warn (and fail under `-Werror`) rather than
/// silently overwriting the single output file.
#[test]
fn driver_warns_on_single_output_for_multiple_s_or_asm_inputs() {
    let w = WorkDir::new("multi_s_asm");
    let a = w.write("a.c", "int a(void) { return 1; }\n");
    let b = w.write("b.c", "int b(void) { return 2; }\n");
    let asm = w.write("c.s", "\t.text\n");
    let out_s = w.join("out.s");
    let out_o = w.join("out.o");

    let r = run_c17(&["-S", "-o", &s(&out_s), &s(&a), &s(&b)]);
    assert!(r.success, "{}", r.stderr);
    assert!(
        r.stderr.contains("warning") && r.stderr.contains("-o"),
        "expected -S -o multi-source warning, got:\n{}",
        r.stderr
    );
    let r = run_c17(&["-Werror", "-S", "-o", &s(&out_s), &s(&a), &s(&b)]);
    assert!(
        !r.success,
        "-Werror must reject -S -o with multiple sources"
    );

    let r = run_c17(&["-c", "-o", &s(&out_o), &s(&a), &s(&asm)]);
    assert!(r.success, "{}", r.stderr);
    assert!(
        r.stderr.contains("warning") && r.stderr.contains("-o"),
        "expected -c -o warning when mixing .c and .s, got:\n{}",
        r.stderr
    );
}

/// `-MF -` writes the dependency rule to standard output rather than creating
/// a file named `-`.
#[test]
fn driver_dash_mf_dash_writes_to_stdout() {
    let w = WorkDir::new("mf_dash");
    let src = w.write("a.c", "int x;\n");

    let out = Command::new(env!("CARGO_BIN_EXE_c17"))
        .args(["-M", "-MF", "-", &s(&src)])
        .current_dir(w.path())
        .output()
        .expect("failed to run c17");
    assert!(
        out.status.success(),
        "-M -MF - failed: {}",
        String::from_utf8_lossy(&out.stderr)
    );
    let stdout = String::from_utf8_lossy(&out.stdout);
    assert!(
        stdout.contains("a.o:"),
        "expected dependency rule on stdout, got: {stdout:?}"
    );
    assert!(
        !w.join("-").exists(),
        "-MF - must not create a file named '-'"
    );
}

/// Top-level I/O failures (such as an unusable `TMPDIR`) must not leak Rust's
/// `(os error N)` parenthetical to the user.
#[test]
fn driver_tmpdir_error_omits_os_error_parenthetical() {
    let w = WorkDir::new("bad_tmpdir");
    let src = w.write("a.c", "int main(void) { return 0; }\n");
    let bad_tmp = w.join("no_such_tmpdir");

    let out = Command::new(env!("CARGO_BIN_EXE_c17"))
        .args(["-c", &s(&src), "-o", &s(&w.join("a.o"))])
        .env("TMPDIR", &bad_tmp)
        .output()
        .expect("failed to run c17");
    assert!(!out.status.success());
    let stderr = String::from_utf8_lossy(&out.stderr);
    assert!(
        !stderr.contains("(os error"),
        "raw Rust errno parenthetical leaked: {stderr:?}"
    );
}

#[test]
fn driver_fenv_access_survives_preprocessing() {
    let w = WorkDir::new("fenv_i");
    let src = w.write(
        "round.c",
        r#"
#include <fenv.h>
#pragma STDC FENV_ACCESS ON
int main(void) {
    if (fesetround(FE_UPWARD)) return 2;
    double one = 1.0;
    volatile double x = one + 0x1p-54;
    return x != 0x1.0000000000001p0;
}
"#,
    );
    let pre = w.join("round.i");
    let exe = w.join("round");
    for mode in ["-std=c17", "--strict"] {
        let r = run_c17(&[mode, "-E", &s(&src), "-o", &s(&pre)]);
        assert!(r.success, "{}", r.stderr);
        let r = run_c17(&[mode, "-O2", &s(&pre), "-lm", "-o", &s(&exe)]);
        assert!(r.success, "{}", r.stderr);
        assert_eq!(run_exe(&exe), 0);
    }
}

/// Compare both Linux backends before reorganizing compiler internals.
#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
#[test]
fn compiler_behavior_baseline() {
    if !crate::common::aarch64_cross_available() {
        assert!(
            !crate::common::require_tool("aarch64"),
            "missing AArch64 tools"
        );
        return;
    }
    let result = Command::new("bash")
        .arg(concat!(
            env!("CARGO_MANIFEST_DIR"),
            "/scripts/c17_behavior.sh"
        ))
        .env("C17", env!("CARGO_BIN_EXE_c17"))
        .output()
        .unwrap();
    assert!(result.status.success(), "{result:?}");
}

/// Exercise the external suite's comparison without needing a GCC checkout.
#[cfg(target_os = "linux")]
#[test]
fn torture_baseline_requires_every_selected_pass() {
    let w = WorkDir::new("torture");
    for dir in ["compile", "execute/ieee", "execute/builtins"] {
        std::fs::create_dir_all(w.join(dir)).unwrap();
    }
    w.write("compile/a.c", "int a;\n");
    w.write("compile/b.c", "int b;\n");
    let run = |args: &[&str], status| {
        let result = Command::new("bash")
            .arg(concat!(
                env!("CARGO_MANIFEST_DIR"),
                "/scripts/c17_torture.sh"
            ))
            .args(["-t", "host", "-j", "2"])
            .args(args)
            .env("C17", env!("CARGO_BIN_EXE_c17"))
            .env("TORTURE_SUITE", w.path())
            .env("BASELINE", w.join("baseline"))
            .env("WORK", w.join("work"))
            .env(
                "PATH",
                format!("{}:{}", w.path().display(), std::env::var("PATH").unwrap()),
            )
            .output()
            .unwrap();
        assert_eq!(result.status.code(), Some(status), "{args:?}: {result:?}");
        String::from_utf8(result.stdout).unwrap()
    };
    run(&[], 2);
    w.write("baseline", "");
    run(&[], 2);
    w.write("baseline", "compile/b@-O2\ncompile/a@-O0\n");
    run(&[], 0);
    w.write("compile/b.c", "invalid C!\n");
    assert!(run(&[], 1).contains("  - compile/b@-O2"));
    run(&["-f", "a[.]c$"], 0);
    run(&["-O", "-O0"], 0);
    w.write("compile/b.c", "/* { dg-skip-if \"skip\" { *-*-* } } */\n");
    run(&[], 1);
    std::fs::remove_file(w.join("compile/b.c")).unwrap();
    run(&[], 1);
    run(&["-s", "compile"], 1);
    std::os::unix::fs::symlink("/bin/false", w.join("comm")).unwrap();
    run(&[], 2);
}

#[test]
fn strict_translation_and_names() {
    let w = WorkDir::new("strict");
    w.write("local.h", "??=define NUMBER 1??/\n2\n");
    let src = w.write(
        "strict.c",
        r#"
??=include "local.h"
#define JOIN(x,y) x ## y
int JOIN(as,m)(int i) { return i; }
int typeof(int i) { return i; }
int static_assert(int i) { return i; }
int main(void) ??<
    int linux = NUMBER, unix = 2, alloca = 1, alignof = 0, offsetof = 0;
    int v??(2??) = {linux, unix};
    return asm(typeof(static_assert(v[0]))) != 12 || v[1] != 2 ||
        (alloca ??! alignof ??' offsetof) != 1 || ??-0 != -1 ||
        sizeof("??!") != 2;
??>
"#,
    );
    let pre = w.join("strict.i");
    let exe = w.join("strict");
    let r = run_c17(&["--strict", "-E", &s(&src), "-o", &s(&pre)]);
    assert!(r.success, "{}", r.stderr);
    for file in [&src, &pre] {
        let r = run_c17(&["--strict", &s(file), "-o", &s(&exe)]);
        assert!(r.success && r.stderr.is_empty(), "{}", r.stderr);
        assert_eq!(run_exe(&exe), 0);
    }
    let raw = w.write("raw.i", "int main(void) {return sizeof(\"??!\") != 4;}\n");
    let r = run_c17(&["--strict", &s(&raw), "-o", &s(&exe)]);
    assert!(r.success, "{}", r.stderr);
    assert_eq!(run_exe(&exe), 0);
    let bare = w.write("bare.c", "int f(void){return abs(-1); }\n");
    assert!(!run_c17(&["--strict", "-fsyntax-only", &s(&bare)]).success);
}

#[test]
fn stats_counts_ir_across_optimization() {
    let w = WorkDir::new("ir_stats");
    let src = w.write("stats.c", "int f(int x){return x+1;}");
    let r = run_c17(&[
        "--stats",
        "-O2",
        "-S",
        &s(&src),
        "-o",
        &s(&w.join("stats.s")),
    ]);
    assert!(r.success, "{}", r.stderr);
    for stage in ["post-linearize", "optimized-ssa", "post-lower"] {
        let prefix = format!("IR {stage}: ");
        let n = r.stderr.lines().find_map(|l| l.strip_prefix(&prefix));
        assert!(n.unwrap().parse::<usize>().unwrap() > 0);
    }
}
