//
// Copyright (c) 2025-2026 Jeff Garzik
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//
// `-std=` as a compatibility shim, and host glibc detection.
//
// c17 implements one language: C17 (ISO/IEC 9899:2018) plus the GNU extensions
// it has always provided. `-std=` cannot select a different one. It survives
// only because build systems pass it unconditionally -- CPython's configure
// adds `-std=c11` whenever the compiler identifies as GCC-like, without ever
// probing whether it is accepted -- so rejecting it would break real builds.
//
// These tests pin that in both directions: every accepted spelling produces the
// same predefined macros, and a typo is still an error.
//

use crate::common::{preprocess_text, run_c17};

/// The `-std=` spellings c17 takes in silence: C17 itself, and C99 and C11,
/// whose programs C17 compiles as written. Exhaustive.
const C17_SPELLINGS: &[&str] = &[
    "c9x",
    "c99",
    "c1x",
    "c11",
    "c17",
    "c18",
    "gnu9x",
    "gnu99",
    "gnu1x",
    "gnu11",
    "gnu17",
    "gnu18",
    "iso9899:199x",
    "iso9899:1999",
    "iso9899:2011",
    "iso9899:2017",
    "iso9899:2018",
];

/// The `-std=` spellings naming C90, whose implicit `int` and implicit
/// declarations C17 refuses: accepted, with a warning. Exhaustive.
///
/// Together with `C17_SPELLINGS` this is every spelling `classify_std`
/// accepts, so "every accepted spelling behaves identically" is a claim these
/// tests actually check rather than sample.
const OLDER_SPELLINGS: &[&str] = &[
    "c89",
    "c90",
    "gnu89",
    "gnu90",
    "iso9899:1990",
    "iso9899:199409",
];

/// Every `-std=` spelling c17 accepts.
fn accepted() -> Vec<&'static str> {
    C17_SPELLINGS
        .iter()
        .chain(OLDER_SPELLINGS)
        .copied()
        .collect()
}

/// Expand a single macro under a `-std=` spelling and return the replacement.
///
/// The marker keeps the interesting line findable in `-E` output, which also
/// carries line markers and blank lines.
fn expand_under(name: &str, std_flag: Option<&str>, macro_name: &str) -> String {
    let opts: Vec<&str> = std_flag.into_iter().collect();
    expand_with(name, &opts, macro_name)
}

/// As [`expand_under`], for a case that needs more than one flag.
fn expand_with(name: &str, opts: &[&str], macro_name: &str) -> String {
    let src = format!("MARKER {} MARKER\n", macro_name);
    let run = preprocess_text(name, &src, opts);
    assert!(
        run.success,
        "preprocessing failed for {:?}: {}",
        opts, run.stderr
    );

    let line = run
        .stdout
        .lines()
        .find(|l| l.starts_with("MARKER"))
        .unwrap_or_else(|| panic!("no marker line in output:\n{}", run.stdout));

    line.trim_start_matches("MARKER")
        .trim_end_matches("MARKER")
        .trim()
        .to_string()
}

/// An unexpanded macro name means the macro is not defined.
fn is_undefined(value: &str, macro_name: &str) -> bool {
    value == macro_name
}

#[test]
fn c17_version_macro_is_c17_whatever_std_says() {
    // C17 (ISO/IEC 9899:2018) is a defect-report revision of C11 that adds no
    // features, and it is the language POSIX.2024 binds the `c17` utility to
    // (c17, DESCRIPTION). It is what we compile, so it is what we report --
    // asking for an older revision does not change the answer, it only means
    // the request could not be honoured.
    assert_eq!(
        expand_under("std_default", None, "__STDC_VERSION__"),
        "201710L"
    );

    for spec in accepted() {
        let got = expand_under(
            "std_version",
            Some(&format!("-std={spec}")),
            "__STDC_VERSION__",
        );
        assert_eq!(got, "201710L", "-std={spec}");
    }
}

#[test]
fn std_flags_do_not_select_strict_ansi() {
    // Only --strict asks system headers to hide extensions.
    assert!(is_undefined(
        &expand_under("strict_default", None, "__STRICT_ANSI__"),
        "__STRICT_ANSI__"
    ));

    for spec in accepted() {
        let got = expand_under(
            "strict_ansi",
            Some(&format!("-std={spec}")),
            "__STRICT_ANSI__",
        );
        assert!(
            is_undefined(&got, "__STRICT_ANSI__"),
            "-std={spec} must not define __STRICT_ANSI__, got {got}"
        );
    }
}

/// The unreserved and reserved OS macros for the host this test runs on.
///
/// `linux`/`__linux__` do not exist on Darwin, so asserting on them there
/// tested the build machine rather than the compiler. Neither does the `unix`
/// family: clang and gcc define it on Linux and the BSDs, never on Darwin.
fn host_os_macros() -> (&'static [&'static str], &'static [&'static str]) {
    if cfg!(target_os = "linux") {
        (&["unix", "linux"], &["__unix__", "__linux__"])
    } else if cfg!(target_os = "macos") {
        // Darwin predefines no unreserved OS name at all.
        (&[], &["__APPLE__"])
    } else {
        (&["unix"], &["__unix__"])
    }
}

#[test]
fn c17_always_predefines_the_unreserved_os_macros() {
    // Predefining names outside the implementation's reserved namespace is a
    // GNU extension, enabled by default -- so `unix` and
    // `linux` are there no matter how `-std=` is spelled, alongside the
    // reserved `__unix__` / `__linux__`.
    let (unreserved, reserved) = host_os_macros();

    for macro_name in unreserved.iter().chain(reserved) {
        assert_eq!(
            expand_under("os_default", None, macro_name),
            "1",
            "{macro_name} should be predefined by default"
        );
        for spec in ["c17", "gnu17", "c11", "c89"] {
            let got = expand_under("os_macros", Some(&format!("-std={spec}")), macro_name);
            assert_eq!(got, "1", "-std={spec} should predefine `{macro_name}`");
        }
    }
}

#[test]
fn c17_always_defines_the_unicode_macros() {
    // __STDC_UTF_16__ / __STDC_UTF_32__ describe char16_t / char32_t. Those
    // types exist here unconditionally, so the macros do too.
    for macro_name in ["__STDC_UTF_16__", "__STDC_UTF_32__"] {
        assert_eq!(expand_under("utf_default", None, macro_name), "1");
        for spec in ["c89", "c99", "c11", "c17"] {
            let got = expand_under("utf", Some(&format!("-std={spec}")), macro_name);
            assert_eq!(got, "1", "-std={spec} should define {macro_name}");
        }
    }
}

/// Repeating `-std=` is last-wins, as in gcc.
///
/// Every occurrence used to be forwarded to a clap `Option<String>`, so a
/// second one was a fatal "cannot be used multiple times". Build systems
/// accumulate `-std=` routinely -- one from configure's CFLAGS, another from a
/// makefile -- and gcc accepts it.
///
/// Now that every accepted spelling compiles the same language, last-wins is
/// observable through *validation* rather than through a macro value: a bad
/// spelling matters only if it is the one that survives.
#[test]
fn c17_repeated_std_takes_the_last() {
    let run = run_c17(&["-std=c99", "-std=c11", "--print-targets"]);
    assert!(
        run.success,
        "repeated -std= must be accepted: {}",
        run.stderr
    );

    // A typo in the last position is still an error...
    let run = run_c17(&["-std=c11", "-std=c42", "--print-targets"]);
    assert!(!run.success, "the last -std= should win and be rejected");
    assert!(
        run.stderr.contains("c42"),
        "diagnostic should name the surviving spelling, got: {}",
        run.stderr
    );

    // ...and one that is overridden is not, so this cannot pass by always
    // rejecting.
    let run = run_c17(&["-std=c42", "-std=c11", "--print-targets"]);
    assert!(
        run.success,
        "an overridden bad -std= should not be reported: {}",
        run.stderr
    );
}

#[test]
fn c17_rejects_an_unknown_std() {
    // Accepting and discarding a dialect request is exactly how the version
    // macro came to disagree with the binary's own name. A typo must not pass
    // silently just because the value would have been ignored anyway.
    // A revision after C17 is refused too: c17 cannot compile it, and a
    // configure probe for C23 support must get "no", not a warning.
    for spec in [
        "c42",
        "gnu42",
        "c++17",
        "nonsense",
        "c2x",
        "c23",
        "c2y",
        "gnu2x",
        "gnu23",
        "gnu2y",
        "iso9899:2024",
    ] {
        let run = run_c17(&[&format!("-std={spec}"), "--print-targets"]);
        assert!(!run.success, "-std={spec} should be rejected");
        assert!(
            run.stderr.contains("-std=") && run.stderr.contains(spec),
            "diagnostic should name the bad spelling, got: {}",
            run.stderr
        );
    }
}

#[test]
fn c17_accepts_every_documented_std_spelling() {
    // The negative test above cannot pass vacuously: these must all work.
    // The compile half (compile_expect_ok of each spelling's name) is a unit
    // test in cc/tests/lex_pp/std_dialect_asm.rs.
    for spec in accepted() {
        let run = run_c17(&[&format!("-std={spec}"), "--print-targets"]);
        assert!(
            run.success,
            "-std={spec} should be accepted, got: {}",
            run.stderr
        );
    }
}

/// `__GLIBC__` and `__GLIBC_MINOR__` are glibc's macros: <features.h>
/// defines them, and neither ISO C nor gcc predefines them. c17 predefined
/// them, which broke binutils: its config.h opens with
/// `#if defined(__GLIBC__) && !defined(__CONFIG_H__)` / `#error config.h must
/// be #included before system headers`, and every bfd source failed. Once a
/// system header is in, they are the values of the features.h on the
/// include path.
#[test]
#[cfg(target_os = "linux")]
fn c17_glibc_version_comes_from_features_h() {
    for name in ["__GLIBC__", "__GLIBC_MINOR__"] {
        let value = expand_under("glibc_none", None, name);
        assert!(is_undefined(&value, name), "{name} is predefined: {value}");
    }

    let guard = "#if defined(__GLIBC__) && !defined(__CONFIG_H__)\n\
                 #error config.h must be #included before system headers\n\
                 #endif\n\
                 #define __CONFIG_H__ 1\n\
                 #include <stdio.h>\n";
    let run = preprocess_text("glibc_config_guard", guard, &[]);
    assert!(run.success, "{}", run.stderr);

    let Ok(features) = std::fs::read_to_string("/usr/include/features.h") else {
        // Not a glibc host; nothing to compare against.
        return;
    };

    let header_value = |name: &str| -> Option<String> {
        features.lines().find_map(|line| {
            let mut fields = line.split_whitespace();
            (fields.next() == Some("#define") && fields.next() == Some(name))
                .then(|| fields.next().map(str::to_string))
                .flatten()
        })
    };

    let (Some(want_major), Some(want_minor)) =
        (header_value("__GLIBC__"), header_value("__GLIBC_MINOR__"))
    else {
        return;
    };

    let src = "#include <stdint.h>\nMARKER __GLIBC__ . __GLIBC_MINOR__ MARKER\n";
    let run = preprocess_text("glibc_after_header", src, &[]);
    assert!(run.success, "{}", run.stderr);
    let want = format!("MARKER {want_major} . {want_minor} MARKER");
    assert!(
        run.stdout.lines().any(|l| l == want),
        "after a header, the glibc version is features.h's:\n{}",
        run.stdout
    );
}

/// Asking for C90, or for a revision after C17, is accepted but not
/// honoured, and c17 says so.
///
/// Silence would be the same failure the audit filed against `-std=` in the
/// first place: a flag taken and thrown away, leaving the user to believe a
/// request was met. The compiler cannot honour it -- there is one language --
/// so the least it can do is not pretend otherwise. `-ansi` is gcc's
/// `-std=c90`, and is named that way.
#[test]
fn c17_warns_that_an_older_std_was_not_honoured() {
    let warning = |spec: &str| {
        format!("c17: warning: '-std={spec}' ignored; c17 compiles C17 (ISO/IEC 9899:2018) only\n")
    };
    for spec in OLDER_SPELLINGS {
        let run = run_c17(&[&format!("-std={spec}"), "--print-targets"]);
        assert!(run.success, "-std={spec} must still be accepted");
        assert_eq!(run.stderr, warning(spec), "-std={spec}");
    }
    let run = run_c17(&["-ansi", "--print-targets"]);
    assert!(run.success, "{}", run.stderr);
    assert_eq!(run.stderr, warning("c90"));
}

/// A C99, C11 or C17 spelling asks for a language whose programs c17
/// compiles as they are, so there is nothing to report. `__STDC_VERSION__`
/// stays C17's (see above): the language is C17 whatever was asked.
#[test]
fn c17_does_not_warn_for_a_c17_std() {
    for spec in C17_SPELLINGS {
        let run = run_c17(&[&format!("-std={spec}"), "--print-targets"]);
        assert!(run.success, "-std={spec} must be accepted");
        assert!(
            !run.stderr.contains("warning"),
            "-std={spec} matches what c17 compiles and must be silent, got: {}",
            run.stderr
        );
    }

    // Nor when no dialect was requested at all.
    let run = run_c17(&["--print-targets"]);
    assert!(!run.stderr.contains("warning"), "got: {}", run.stderr);
}

/// The warning is suppressible, because build systems emit `-std=` per
/// translation unit: CPython alone would print it some 500 times.
#[test]
fn c17_dialect_warning_can_be_silenced() {
    for silencer in ["-w", "-Wno-c17-dialect"] {
        let run = run_c17(&["-std=c90", silencer, "--print-targets"]);
        assert!(run.success, "{silencer} should be accepted: {}", run.stderr);
        assert!(
            !run.stderr.contains("warning"),
            "{silencer} should silence the dialect warning, got: {}",
            run.stderr
        );
    }

    // An unrelated -Wno- must not silence it, or the flag name means nothing.
    let run = run_c17(&["-std=c90", "-Wno-unused", "--print-targets"]);
    assert!(
        run.stderr.contains("warning"),
        "-Wno-unused should leave the dialect warning alone, got: {}",
        run.stderr
    );
}

/// `-w` is a warning switch, not a dialect one: it must not hide a typo.
#[test]
fn c17_suppression_does_not_hide_an_unknown_std() {
    for silencer in ["-w", "-Wno-c17-dialect"] {
        let run = run_c17(&["-std=c42", silencer, "--print-targets"]);
        assert!(
            !run.success,
            "{silencer} must not turn an unknown -std= into a pass"
        );
        assert!(run.stderr.contains("c42"), "got: {}", run.stderr);
    }
}

// ---------------------------------------------------------------------------
// Capability macros must not outrun the capability.
//
// A predefined feature macro is a promise to the preprocessor, and guarded
// code takes it at its word: `#ifdef __GCC_HAVE_SYNC_COMPARE_AND_SWAP_4` opens
// a branch that calls `__sync_bool_compare_and_swap`, and the `#else` beside
// it is a portable fallback that would have compiled. Defining the macro
// without the builtin does not make the feature available -- it makes the
// fallback unreachable, so the file fails where it would otherwise have built.
//
// These tests pin the *relationship*, not the presence or the absence: the
// macro and the builtin have to arrive together and leave together.
// ---------------------------------------------------------------------------

/// The `__sync_*` compare-and-swap widths, and the macros that guard them.
const SYNC_CAS_MACROS: &[&str] = &[
    "__GCC_HAVE_SYNC_COMPARE_AND_SWAP_1",
    "__GCC_HAVE_SYNC_COMPARE_AND_SWAP_2",
    "__GCC_HAVE_SYNC_COMPARE_AND_SWAP_4",
    "__GCC_HAVE_SYNC_COMPARE_AND_SWAP_8",
];

/// The macro is defined because the builtin exists. It was withdrawn while
/// `__sync_*` was unimplemented, because a guarded `#ifdef` then opened a
/// branch that failed on an undeclared identifier when the `#else` beside it
/// would have compiled.
#[test]
fn c17_advertises_the_sync_builtins_it_has() {
    for macro_name in SYNC_CAS_MACROS {
        let got = expand_under("sync_cas", None, macro_name);
        assert!(
            !is_undefined(&got, macro_name) && got.contains('1'),
            "{macro_name} must be defined now that `__sync_*` is implemented, got {got}"
        );
    }
}

/// The other half of the promise: each width the macro claims really does
/// compile and run. A macro that outruns the capability is the defect these
/// tests exist for, in either direction.
#[test]
fn c17_sync_cas_works_at_every_advertised_width() {
    let code = r#"
int main(void) {
    { char v = 1; if (!__sync_bool_compare_and_swap(&v, 1, 2) || v != 2) return 1; }
    { short v = 1; if (!__sync_bool_compare_and_swap(&v, 1, 2) || v != 2) return 2; }
    { int v = 1; if (!__sync_bool_compare_and_swap(&v, 1, 2) || v != 2) return 3; }
    { long long v = 1; if (!__sync_bool_compare_and_swap(&v, 1, 2) || v != 2) return 4; }
    return 0;
}
"#;
    assert_eq!(
        crate::common::compile_and_run("sync_cas_widths", code, &[]),
        0
    );
}

/// A program guarded on the macro must take the guarded branch and run it.
///
/// This is the same test it was while the family was unimplemented, with the
/// branch that now has to work swapped for the one that did: the macro decides
/// which arm compiles, so it is the arm that must run.
#[test]
fn c17_sync_guarded_code_takes_the_guarded_branch() {
    let src = "#ifdef __GCC_HAVE_SYNC_COMPARE_AND_SWAP_4\n\
               int main(void){ int x = 1;\n\
               return __sync_bool_compare_and_swap(&x, 1, 2) && x == 2 ? 0 : 1; }\n\
               #else\n\
               int main(void){ return 1; }\n\
               #endif\n";
    assert_eq!(
        crate::common::compile_and_run("sync_guarded", src, &[]),
        0,
        "the guarded branch must compile and run now that the builtin exists"
    );
}

/// The aarch64 SIMD macros must say what gcc says, no more and no less.
///
/// `__ARM_NEON` is a fact about the *target*: Advanced SIMD is mandatory in
/// the AArch64 base architecture, so gcc defines it unconditionally and so
/// does c17. It is not a claim that `<arm_neon.h>` exists -- that is a fact
/// about the *compiler*, and c17 ships no such header. Withdrawing a true
/// statement about the target would not make the missing header appear.
///
/// `__ARM_NEON__` is the AArch32 spelling and gcc does **not** define it on
/// aarch64. c17 did, which was simply wrong.
///
/// Probed through `--target`, so this holds from any host.
#[test]
fn c17_aarch64_simd_macros_match_gcc() {
    let neon = expand_under("neon", Some("--target=aarch64-linux-gnu"), "__ARM_NEON");
    assert_eq!(
        neon, "1",
        "__ARM_NEON is architectural baseline on aarch64 and must be defined"
    );

    let legacy = expand_under(
        "neon_legacy",
        Some("--target=aarch64-linux-gnu"),
        "__ARM_NEON__",
    );
    assert!(
        is_undefined(&legacy, "__ARM_NEON__"),
        "__ARM_NEON__ is the AArch32 spelling; gcc does not define it here, got {legacy}"
    );

    // The sync builtins are a *compiler* capability and c17 has them, so the
    // macro is defined on this target as on the host. A target list that
    // disagreed with the host one would be the defect here.
    for macro_name in SYNC_CAS_MACROS {
        let got = expand_under("neon_sync", Some("--target=aarch64-linux-gnu"), macro_name);
        assert!(
            !is_undefined(&got, macro_name) && got.contains('1'),
            "{macro_name} must be defined on aarch64 too, got {got}"
        );
    }
}

/// Facts about the hardware, not promises about headers: these stay.
#[test]
fn c17_keeps_the_capability_macros_it_can_back() {
    // C11 atomics are complete, so the lock-free advertisement is honest.
    for macro_name in [
        "__GCC_ATOMIC_INT_LOCK_FREE",
        "__GCC_ATOMIC_POINTER_LOCK_FREE",
    ] {
        assert_eq!(expand_under("atomic_lockfree", None, macro_name), "2");
    }

    // __SSE2__ is knowingly still advertised without intrinsic headers -- the
    // Predefined baseline SSE/MMX macros expected by Linux headers and builds.
    #[cfg(target_arch = "x86_64")]
    for macro_name in ["__SSE__", "__SSE2__", "__MMX__"] {
        assert_eq!(
            expand_under("sse_baseline", None, macro_name),
            "1",
            "{macro_name} is deliberately kept; changing it is a decision, not a sweep"
        );
    }
}

// ============================================================================
// The optimization macros
// ============================================================================

/// `__OPTIMIZE__`, `__OPTIMIZE_SIZE__` and `__NO_INLINE__`, against the table
/// GCC and Clang both implement.
///
/// The rules: `__OPTIMIZE__` when the level is not zero; `__OPTIMIZE_SIZE__`
/// when optimizing for size; `__NO_INLINE__` when functions are not inlined on
/// their merits -- at `-O0`, or under `-fno-inline` at any level. Clang tests
/// exactly these three conditions in `InitPreprocessor.cpp`.
///
/// Every row here was checked against the installed gcc with `-dM -E` before
/// being written down.
#[test]
fn c17_optimization_macros_match_gcc() {
    // (flags, __OPTIMIZE__, __OPTIMIZE_SIZE__, __NO_INLINE__)
    let table: &[(&[&str], bool, bool, bool)] = &[
        (&[], false, false, true),
        (&["-O0"], false, false, true),
        (&["-O"], true, false, false),
        (&["-O1"], true, false, false),
        (&["-O2"], true, false, false),
        (&["-O3"], true, false, false),
        // -Og optimizes, but not for size.
        (&["-Og"], true, false, false),
        // -Os is the only spelling that sets the size macro.
        (&["-Os"], true, true, false),
        // -fno-inline is orthogonal to the level: still optimizing.
        (&["-O2", "-fno-inline"], true, false, true),
        (&["-Os", "-fno-inline"], true, true, true),
        (&["-O3", "-fno-inline"], true, false, true),
        // Last one wins.
        (&["-O2", "-fno-inline", "-finline"], true, false, false),
        // At -O0 the level wins: -finline does not turn inlining on.
        (&["-O0", "-finline"], false, false, true),
        // A *different* flag, which governs functions not declared `inline`
        // and does not claim inlining is off.
        (&["-O2", "-fno-inline-functions"], true, false, false),
    ];

    for (flags, optimize, size, no_inline) in table {
        for (macro_name, expected) in [
            ("__OPTIMIZE__", *optimize),
            ("__OPTIMIZE_SIZE__", *size),
            ("__NO_INLINE__", *no_inline),
        ] {
            let got = expand_with("optmacros", flags, macro_name);
            let defined = !is_undefined(&got, macro_name);
            assert_eq!(
                defined,
                expected,
                "{flags:?}: {macro_name} should {} be defined, got {got:?}",
                if expected { "" } else { "not" }
            );
            if expected {
                assert_eq!(got, "1", "{flags:?}: {macro_name} should expand to 1");
            }
        }
    }
}

/// `-D` and `-U` are applied after the optimization macros, so a program can
/// still override them -- which is what GCC allows.
#[test]
fn c17_optimization_macros_can_be_overridden() {
    assert_eq!(
        expand_with("optover", &["-O2", "-D__OPTIMIZE__=7"], "__OPTIMIZE__"),
        "7"
    );
    let got = expand_with("optundef", &["-O2", "-U__OPTIMIZE__"], "__OPTIMIZE__");
    assert!(
        is_undefined(&got, "__OPTIMIZE__"),
        "-U should remove it, got {got}"
    );
}

/// The architecture and OS identity macros per target, against what gcc
/// (Linux) and clang (Darwin) predefine: each target names itself and no
/// other. `__arm64__` was predefined on aarch64 Linux, where gcc has only
/// `__aarch64__`, and code reads `__arm64__` as "Apple"; macOS defined
/// `__FreeBSD__` and `__NetBSD__` (empty) and the `unix` family.
#[test]
fn target_identity_macros_name_only_the_target() {
    let identity = [
        "__aarch64__",
        "__arm64__",
        "__arm64",
        "__AARCH64EL__",
        "__x86_64__",
        "__amd64__",
        "__APPLE__",
        "__MACH__",
        "__linux__",
        "linux",
        "__gnu_linux__",
        "__ELF__",
        "unix",
        "__unix__",
        "__FreeBSD__",
        "__NetBSD__",
    ];
    for (triple, want) in [
        (
            "aarch64-unknown-linux-gnu",
            &[
                "__aarch64__",
                "__AARCH64EL__",
                "__linux__",
                "linux",
                "__gnu_linux__",
                "__ELF__",
                "unix",
                "__unix__",
            ][..],
        ),
        (
            "x86_64-unknown-linux-gnu",
            &[
                "__x86_64__",
                "__amd64__",
                "__linux__",
                "linux",
                "__gnu_linux__",
                "__ELF__",
                "unix",
                "__unix__",
            ][..],
        ),
        (
            "aarch64-apple-darwin",
            &[
                "__aarch64__",
                "__arm64__",
                "__arm64",
                "__AARCH64EL__",
                "__APPLE__",
                "__MACH__",
            ][..],
        ),
        (
            "x86_64-apple-darwin",
            &["__x86_64__", "__amd64__", "__APPLE__", "__MACH__"][..],
        ),
    ] {
        let r = preprocess_text("identity_dm", "", &["-dM", "--target", triple]);
        assert!(r.success, "-dM for {triple} failed: {}", r.stderr);
        let defined: Vec<&str> = r
            .stdout
            .lines()
            .filter_map(|l| l.strip_prefix("#define "))
            .map(|l| l.split([' ', '(']).next().unwrap_or(""))
            .filter(|n| identity.contains(n))
            .collect();
        let mut got = defined.clone();
        got.sort_unstable();
        let mut expected = want.to_vec();
        expected.sort_unstable();
        assert_eq!(got, expected, "identity macros for {triple}");
    }
}

#[test]
fn strict_predefined_namespace() {
    for triple in [
        "x86_64-linux-gnu",
        "aarch64-linux-gnu",
        "aarch64-apple-darwin",
    ] {
        let r = preprocess_text(
            "strict_macros",
            "",
            &["--strict", "-dM", "--target", triple],
        );
        assert!(r.success, "{}", r.stderr);
        assert!(r.stdout.contains("#define __STRICT_ANSI__ 1"));
        assert!(!r.stdout.contains("#define __STDC_IEC_559__ "));
        for line in r.stdout.lines().filter_map(|l| l.strip_prefix("#define ")) {
            assert!(
                line.starts_with("__")
                    || (line.starts_with('_') && line.as_bytes()[1].is_ascii_uppercase()),
                "{triple}: {line}"
            );
        }
    }
    assert_eq!(
        expand_with("strict_define", &["--strict", "-Dlinux=42"], "linux"),
        "42"
    );
}
