//
// Copyright (c) 2025-2026 Jeff Garzik
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//
// Preprocessor Directives Tests
//
// Tests for #line and other preprocessor directives.
//

use crate::common::{compile_and_run, preprocess_text, run_c17};

#[test]
fn preprocessor_line_directive() {
    let code = r#"
#include <string.h>

int main(void) {
    // ========== #line sets __LINE__ (returns 1-9) ==========
    // #line N means the NEXT line is line N
    {
#line 100
        if (__LINE__ != 100) return 1;  // this is line 100
        if (__LINE__ != 101) return 2;  // this is line 101
    }

    // ========== #line sets __FILE__ (returns 10-19) ==========
    {
#line 200 "fake.c"
        if (strcmp(__FILE__, "fake.c") != 0) return 10;  // line 200
        if (__LINE__ != 201) return 11;  // line 201
        if (__LINE__ != 202) return 12;  // line 202
    }

    // ========== #line in false #if branch has no effect (returns 20-29) ==========
    {
#line 300
#if 0
#line 999 "wrong.c"
#endif
        // __LINE__ should NOT be 999
        if (__LINE__ == 999) return 20;
        if (strcmp(__FILE__, "wrong.c") == 0) return 21;
    }

    // ========== #line with only line number keeps previous file (returns 30-39) ==========
    {
#line 50 "first.c"
#line 400
        if (__LINE__ != 400) return 30;  // line 400
        if (strcmp(__FILE__, "first.c") != 0) return 31;
    }

    return 0;
}
"#;
    assert_eq!(compile_and_run("line_directive", code, &[]), 0);
}

// ============================================================================
// Test: #line with macro-expanded tokens
// ============================================================================

#[test]
fn preprocessor_line_directive_macro_expansion() {
    let code = r#"
int main(void) {
    // #line should macro-expand its tokens before parsing
#define LINENUM 100
#line LINENUM
    if (__LINE__ != 100) return 1;

    // Macro-expanded filename
#define FNAME "expanded.c"
#line 200 FNAME
    if (__LINE__ != 200) return 2;

    return 0;
}
"#;
    assert_eq!(compile_and_run("line_directive_macro_expand", code, &[]), 0);
}

/// A directive's operand has to be on the directive's own line.
///
/// There is no newline token in the stream, so fetching the operand with a
/// bare `next()` reached into the following line and `skip_to_eol` then ate
/// the rest of it. A lone `#define` followed by `alpha beta` silently defined
/// `alpha` as `beta` and deleted the line.
#[test]
fn preprocessor_bare_directive_is_diagnosed() {
    for (name, directive, close) in [
        ("define", "#define", ""),
        ("undef", "#undef", ""),
        ("ifdef", "#ifdef", "#endif\n"),
        ("ifndef", "#ifndef", "#endif\n"),
    ] {
        let src = format!("{}\nalpha beta\n{}int after;\n", directive, close);
        let r = preprocess_text(&format!("bare_{}", name), &src, &[]);
        let want = format!("no macro name given in {} directive", directive);
        assert!(
            !r.success,
            "{} alone should be rejected:\n{}",
            directive, r.stdout
        );
        assert!(
            r.stderr.contains(&want),
            "{} alone should say {:?}, got:\n{}",
            directive,
            want,
            r.stderr
        );
    }
}

/// The line after a bare directive survives untouched.
///
/// Only `#define` and `#undef` can show this directly: a bare `#ifdef` opens a
/// group that is (correctly) skipped, so the following line is absent for a
/// reason that has nothing to do with token theft.
#[test]
fn preprocessor_bare_directive_keeps_the_next_line() {
    for (name, directive) in [("define", "#define"), ("undef", "#undef")] {
        let src = format!("{}\nalpha beta;\nint after;\n", directive);
        let r = preprocess_text(&format!("bare_keeps_{}", name), &src, &[]);
        assert!(
            r.stdout.contains("alpha beta;"),
            "{} alone must not consume the next line, got:\n{}",
            directive,
            r.stdout
        );
        assert!(
            r.stdout.contains("int after;"),
            "{}: later lines survive too, got:\n{}",
            directive,
            r.stdout
        );
    }
}

/// gcc: "macro names must be identifiers".
#[test]
fn preprocessor_macro_name_must_be_an_identifier() {
    for (name, src) in [
        ("define", "#define 123 x\n"),
        ("undef", "#undef 456\n"),
        ("ifdef", "#ifdef 789\n#endif\n"),
        ("ifndef", "#ifndef +\n#endif\n"),
    ] {
        let r = preprocess_text(&format!("nonident_{}", name), src, &[]);
        assert!(!r.success, "{} should be rejected:\n{}", name, r.stdout);
        assert!(
            r.stderr.contains("macro names must be identifiers"),
            "{} should say so, got:\n{}",
            name,
            r.stderr
        );
    }
}

/// A rejected `#define` is not a macro and its replacement list is not
/// anything. Returning from the parameter-list error without draining the line
/// left those tokens to be emitted as ordinary code, after the directive that
/// produced them had already been diagnosed.
#[test]
fn preprocessor_rejected_define_does_not_emit_its_body() {
    let r = preprocess_text(
        "rejected_define_body",
        "#define H(x + y) THIS_SHOULD_NOT_APPEAR\nint ok;\n",
        &[],
    );
    assert!(
        !r.success,
        "the directive should be rejected:\n{}",
        r.stdout
    );
    assert!(
        !r.stdout.contains("THIS_SHOULD_NOT_APPEAR"),
        "the rejected body must not be emitted:\n{}",
        r.stdout
    );
    assert!(
        r.stdout.contains("int ok;"),
        "the next line survives:\n{}",
        r.stdout
    );
}

/// An unterminated parameter list must stop at the line boundary rather than
/// consuming the next line's first token. Two loops did the opposite --
/// consume, then test `pos.newline` -- so the token was already gone.
#[test]
fn preprocessor_unterminated_param_list_keeps_the_next_line() {
    for (name, src) in [
        ("plain", "#define F(x\nDROPPED kept;\nint ok;\n"),
        (
            "named_variadic",
            "#define G(a, rest...\nDROPPED kept;\nint ok;\n",
        ),
    ] {
        let r = preprocess_text(&format!("unterminated_params_{}", name), src, &[]);
        assert!(!r.success, "{} should be rejected:\n{}", name, r.stdout);
        assert!(
            r.stdout.contains("DROPPED"),
            "{}: the next line's first token must survive, got:\n{}",
            name,
            r.stdout
        );
    }
}

/// `-D` is one directive however the shell wrapped it. Its first token is the
/// first token of its own buffer, so it is flagged as beginning a line, which
/// the operand's same-line check read as `#define` with nothing after it.
#[test]
fn preprocessor_command_line_defines_still_work() {
    let r = preprocess_text(
        "cmdline_defines",
        "const char *v = GITVERSION;\nint p = PLAIN;\nint q = VAL;\n",
        &["-DGITVERSION=\"abc\"", "-DPLAIN=1", "-DVAL=3"],
    );
    assert!(r.success, "-E failed: {}", r.stderr);
    for want in ["\"abc\"", "int p = 1;", "int q = 3;"] {
        assert!(
            r.stdout.contains(want),
            "expected {:?} in:\n{}",
            want,
            r.stdout
        );
    }
}

/// C17 6.10.1: a conditional group runs `#if`, then any `#elif`s, then at most
/// one `#else`, and it must be closed. None of that was checked.
///
/// The two duplicate cases are the destructive ones: a second `#else` was a
/// legal state transition that turned the group `Done`, truncating the first
/// `#else` body and dropping the second, with nothing on stderr.
#[test]
fn preprocessor_conditional_nesting_is_validated() {
    for (name, src, needle) in [
        ("stray_endif", "#endif\nint v;\n", "#endif without #if"),
        ("stray_else", "#else\nint v;\n", "#else without #if"),
        ("stray_elif", "#elif 1\nint v;\n", "#elif without #if"),
        (
            "double_else",
            "#if 1\nint a;\n#else\nint b;\n#else\nint c;\n#endif\n",
            "#else after #else",
        ),
        (
            "elif_after_else",
            "#if 0\nint a;\n#else\nint b;\n#elif 1\nint c;\n#endif\n",
            "#elif after #else",
        ),
        ("unterminated", "#if 1\nint a;\n", "unterminated #if"),
    ] {
        let r = preprocess_text(&format!("cond_{}", name), src, &[]);
        assert!(!r.success, "{} should be rejected:\n{}", name, r.stdout);
        assert!(
            r.stderr.contains(needle),
            "{} should say {:?}, got:\n{}",
            name,
            needle,
            r.stderr
        );
    }
}

/// The conditional stack is swapped out around an inclusion so a header cannot
/// close one of the includer's groups. That also meant an unterminated `#if`
/// in a header was discarded rather than reported.
#[test]
fn preprocessor_unterminated_conditional_in_a_header_is_diagnosed() {
    let dir = plib::tmp::Builder::new()
        .prefix("c17_unterm_hdr_")
        .tempdir()
        .unwrap();
    std::fs::write(dir.path().join("u.h"), "#if 1\nint never_closed;\n").unwrap();
    let src = dir.path().join("m.c");
    std::fs::write(&src, "#include \"u.h\"\nint after;\n").unwrap();

    let r = run_c17(&["-E", &src.to_string_lossy()]);
    assert!(!r.success, "the header leaves a group open:\n{}", r.stdout);
    assert!(
        r.stderr.contains("unterminated #if"),
        "expected the unterminated-#if error, got:\n{}",
        r.stderr
    );
}

/// gcc warns about anything after `#else` or `#endif`, which take no operands.
/// These were eaten in silence.
#[test]
fn preprocessor_extra_tokens_after_a_conditional_warn() {
    let r = preprocess_text(
        "extra_after_cond",
        "#if 1\nint a;\n#else JUNK\nint b;\n#endif TRAILING\n",
        &[],
    );
    assert!(r.success, "these are warnings, not errors:\n{}", r.stderr);
    for want in [
        "extra tokens at end of #else directive",
        "extra tokens at end of #endif directive",
    ] {
        assert!(
            r.stderr.contains(want),
            "expected {:?}, got:\n{}",
            want,
            r.stderr
        );
    }
}

/// A header is only skipped on re-inclusion once it has been read through to
/// the end and found to be exactly one guarded group.
///
/// Guessing instead — scanning for an `#ifndef` and skipping whenever that
/// name happened to be defined — deleted source three ways, all of them here.
#[test]
fn preprocessor_include_guard_never_deletes_source() {
    let dir = plib::tmp::Builder::new()
        .prefix("c17_guard_")
        .tempdir()
        .unwrap();
    let write = |name: &str, body: &str| {
        std::fs::write(dir.path().join(name), body).unwrap();
    };
    let run = |name: &str, extra: &[&str]| {
        let src = dir.path().join(name).to_string_lossy().to_string();
        let mut args: Vec<&str> = vec!["-E"];
        args.extend_from_slice(extra);
        args.push(&src);
        run_c17(&args)
    };

    // 1. Code after the closing `#endif` is not guarded, so it appears on
    //    every include. The old scan stopped at the first body token and never
    //    saw the `#endif`, let alone what followed it.
    write(
        "g1.h",
        "#ifndef G1_H\n#define G1_H\nint inside;\n#endif\nint outside;\n",
    );
    write("g1.c", "#include \"g1.h\"\n#include \"g1.h\"\n");
    let r = run("g1.c", &[]);
    assert!(r.success, "-E failed: {}", r.stderr);
    assert_eq!(
        r.stdout.matches("int outside;").count(),
        2,
        "code outside the guard belongs to every include:\n{}",
        r.stdout
    );
    assert_eq!(
        r.stdout.matches("int inside;").count(),
        1,
        "the guarded body belongs to the first include only:\n{}",
        r.stdout
    );

    // 2. Defining the guard name on the command line must not delete the file.
    //    It was never read, so nothing was known about it.
    write(
        "g2.h",
        "#ifndef G2_H\n#define G2_H\nint guarded;\n#endif\nint outside;\n",
    );
    write("g2.c", "#include \"g2.h\"\n");
    let r = run("g2.c", &["-DG2_H"]);
    assert!(r.success, "-E failed: {}", r.stderr);
    assert!(
        r.stdout.contains("int outside;"),
        "-D<guard> must not delete code outside the guard:\n{}",
        r.stdout
    );
    assert!(
        !r.stdout.contains("int guarded;"),
        "the guarded body is still skipped:\n{}",
        r.stdout
    );

    // 3. A header including itself under a counter guard. The recursion is
    //    bounded by the guard, and both arms belong in the output.
    write(
        "g3.h",
        "#ifndef DEPTH\n#define DEPTH 1\n#include \"g3.h\"\nint outer_arm;\n\
         #else\nint inner_arm;\n#endif\n",
    );
    write("g3.c", "#include \"g3.h\"\n");
    let r = run("g3.c", &[]);
    assert!(r.success, "-E failed: {}", r.stderr);
    let inner = r.stdout.find("int inner_arm;");
    let outer = r.stdout.find("int outer_arm;");
    assert!(
        inner.is_some() && outer.is_some() && inner < outer,
        "expected the inner arm then the outer, got:\n{}",
        r.stdout
    );

    // 4. The optimization still works: a properly guarded header contributes
    //    nothing the second time.
    write("g4.h", "#ifndef G4_H\n#define G4_H\nint once;\n#endif\n");
    write("g4.c", "#include \"g4.h\"\n#include \"g4.h\"\n");
    let r = run("g4.c", &[]);
    assert!(r.success, "-E failed: {}", r.stderr);
    assert_eq!(
        r.stdout.matches("int once;").count(),
        1,
        "a guarded header is included once:\n{}",
        r.stdout
    );
}

/// A genuine cycle is bounded by include depth rather than by an immediate
/// error, which is what gcc does and what lets a counter-guarded self-include
/// work at all.
#[test]
fn preprocessor_unguarded_include_cycle_is_bounded() {
    let dir = plib::tmp::Builder::new()
        .prefix("c17_cycle_")
        .tempdir()
        .unwrap();
    std::fs::write(dir.path().join("a.h"), "#include \"b.h\"\n").unwrap();
    std::fs::write(dir.path().join("b.h"), "#include \"a.h\"\n").unwrap();
    let src = dir.path().join("m.c");
    std::fs::write(&src, "#include \"a.h\"\nint x;\n").unwrap();

    let r = run_c17(&["-E", &src.to_string_lossy()]);
    assert!(!r.success, "a cycle must not succeed:\n{}", r.stdout);
    assert!(
        r.stderr.contains("nested too deeply"),
        "expected the depth limit to catch it, got:\n{}",
        r.stderr
    );
}

/// `c17 -E` used to keep one pragma line out of five. POSIX makes a `.i` a
/// valid operand and c17 compiles one, so dropping the rest meant that
/// preprocessing and compiling in two steps did something different from
/// compiling in one.
#[test]
fn preprocessor_every_pragma_survives_preprocessing() {
    let src = "#pragma GCC visibility push(default)\n\
               #pragma GCC diagnostic ignored \"-Wunused\"\n\
               #pragma omp parallel for\n\
               #pragma pack(1)\n\
               _Pragma(\"GCC diagnostic pop\")\n\
               int q;\n";
    let r = preprocess_text("all_pragmas", src, &[]);
    assert!(r.success, "-E failed: {}", r.stderr);
    for want in [
        "#pragma GCC visibility push(default)",
        "#pragma GCC diagnostic ignored \"-Wunused\"",
        "#pragma omp parallel for",
        "#pragma pack(1)",
        // The operator lowers to the directive it stands for (C99 6.10.9p1).
        "#pragma GCC diagnostic pop",
    ] {
        assert!(
            r.stdout.contains(want),
            "expected {:?} in:\n{}",
            want,
            r.stdout
        );
    }
    assert_eq!(
        r.stdout.matches("#pragma").count(),
        5,
        "expected exactly five pragma lines:\n{}",
        r.stdout
    );
}

/// A `_Pragma` operand is a string literal, so the escaping the lexer kept has
/// to come back off before the directive is written.
#[test]
fn preprocessor_pragma_operator_destringifies() {
    let r = preprocess_text(
        "pragma_destringify",
        "_Pragma(\"GCC diagnostic ignored \\\"-Wunused\\\"\")\nint q;\n",
        &[],
    );
    assert!(r.success, "-E failed: {}", r.stderr);
    assert!(
        r.stdout
            .contains("#pragma GCC diagnostic ignored \"-Wunused\""),
        "the operand's escaping should be undone:\n{}",
        r.stdout
    );
}

/// The Linux kernel's `__diag(s)` builds `_Pragma(__diag_str(GCC
/// diagnostic s))`: the operand comes from macro expansion, which gcc
/// performs (`__bpf_kfunc_start_defs`, `__diag_ignore_all`; glibc's
/// `DIAG_IGNORE_NEEDS_COMMENT`). c17 rejected every one. The `-E` text is
/// gcc 13's, and the compiled program honours the pragmas: the diagnostic
/// one silences `-Wmissing-prototypes -Werror`, the `pack` one packs.
#[test]
fn preprocessor_pragma_operator_operand_from_macros() {
    let src = r#"#define __diag_str1(s) #s
#define __diag_str(s) __diag_str1(s)
#define __diag(s) _Pragma(__diag_str(GCC diagnostic s))
#define __diag_ignore_all(option, comment) __diag(ignored option)
#define PACK "pack(push, 1)"
#define POP _Pragma(STRPOP)
#define STRPOP "pack(pop)"
__diag(push)
__diag_ignore_all("-Wmissing-prototypes", "kfuncs")
int kfunc(int x) { return x + 1; }
__diag(pop)
_Pragma(PACK)
struct s { char c; int i; };
POP
int main(void) { return kfunc(-1) + (sizeof(struct s) != 5); }
"#;
    // With linemarkers too: the line after a `_Pragma` starts in column 1.
    for opts in [&["-P"][..], &[]] {
        let r = preprocess_text("pragma_macro_operand", src, opts);
        assert!(r.success && r.stderr.is_empty(), "{}", r.stderr);
        let lines: Vec<&str> = r
            .stdout
            .lines()
            .filter(|l| !l.is_empty() && !l.starts_with("# "))
            .collect();
        assert_eq!(lines, PRAGMA_MACRO_OPERAND_E, "{opts:?}");
    }
    let opts = ["-Wmissing-prototypes".to_string(), "-Werror".to_string()];
    assert_eq!(compile_and_run("pragma_macro_operand", src, &opts), 0);
}

/// gcc 13's `-E` lines for the program above, blank lines and linemarkers
/// aside.
const PRAGMA_MACRO_OPERAND_E: [&str; 8] = [
    "#pragma GCC diagnostic push",
    "#pragma GCC diagnostic ignored \"-Wmissing-prototypes\"",
    "int kfunc(int x) { return x + 1; }",
    "#pragma GCC diagnostic pop",
    "#pragma pack(push, 1)",
    "struct s { char c; int i; };",
    "#pragma pack(pop)",
    "int main(void) { return kfunc(-1) + (sizeof(struct s) != 5); }",
];

/// Preprocessing to a `.i` and compiling that must lay a struct out the same
/// way as compiling the source directly — which is the whole reason the
/// pragmas have to survive.
#[test]
fn preprocessor_packing_survives_a_two_step_compile() {
    let src = r#"
#pragma pack(push, 1)
struct S { char c; int i; };
#pragma pack(pop)
struct T { char c; int i; };
int main(void) {
    if (sizeof(struct S) != 5) return 1;
    if (sizeof(struct T) <= 5) return 2;
    return 0;
}
"#;
    assert_eq!(compile_and_run("pack_two_step", src, &[]), 0);
}

/// `#pragma scalar_storage_order` survives `-E`, in either spelling, as the
/// directive it stands for: the order of every struct after it depends on it.
#[test]
fn preprocessor_storage_order_pragma_survives_dash_e() {
    let src = "#pragma scalar_storage_order big-endian\n\
               struct S { int i; };\n\
               _Pragma(\"scalar_storage_order default\")\n\
               int q;\n";
    let r = preprocess_text("sso_pragma_e", src, &[]);
    assert!(r.success, "-E failed: {}", r.stderr);
    for want in [
        "#pragma scalar_storage_order big-endian",
        "#pragma scalar_storage_order default",
    ] {
        assert!(
            r.stdout.contains(want),
            "expected {want:?} in:\n{}",
            r.stdout
        );
    }
}

/// `#pragma GCC visibility` survives `-E`, in either spelling, as gcc writes
/// it: the visibility of every declaration after it depends on it.
#[test]
fn preprocessor_visibility_pragma_survives_dash_e() {
    let src = "#pragma GCC visibility push(hidden)\n\
               extern int x;\n\
               _Pragma(\"GCC visibility push(default)\")\n\
               #pragma GCC visibility pop\n\
               #pragma GCC visibility pop\n\
               int q;\n";
    let r = preprocess_text("vis_pragma_e", src, &[]);
    assert!(r.success, "-E failed: {}", r.stderr);
    let pragmas: Vec<&str> = r
        .stdout
        .lines()
        .filter(|l| l.starts_with("#pragma"))
        .collect();
    assert_eq!(
        pragmas,
        [
            "#pragma GCC visibility push(hidden)",
            "#pragma GCC visibility push(default)",
            "#pragma GCC visibility pop",
            "#pragma GCC visibility pop",
        ],
        "{}",
        r.stdout
    );
}

/// Under `-E` the pragmas the compiler acts on are not acted on, so they
/// draw no warning -- gcc gives none -- and travel as written, which is what
/// lets the compile of the `.i` give the warnings gcc gives there.
#[test]
fn preprocessor_dash_e_leaves_pragma_warnings_to_the_compile() {
    let src = "#pragma pack(3)\n\
               #pragma pack x\n\
               #pragma pack( push , 4 )\n\
               #pragma GCC visibility pop\n\
               #pragma scalar_storage_order foo\n\
               _Pragma(\"pack(5)\")\n\
               #pragma STDC FOO\n\
               int q;\n";
    let r = preprocess_text("pragma_quiet_e", src, &["-P"]);
    assert!(r.success, "-E failed: {}", r.stderr);
    assert!(r.stderr.is_empty(), "-E warned:\n{}", r.stderr);
    let pragmas: Vec<&str> = r
        .stdout
        .lines()
        .filter(|l| l.starts_with("#pragma"))
        .collect();
    assert_eq!(
        pragmas,
        [
            "#pragma pack(3)",
            "#pragma pack x",
            "#pragma pack( push , 4 )",
            "#pragma GCC visibility pop",
            "#pragma scalar_storage_order foo",
            "#pragma pack(5)",
            "#pragma STDC FOO",
        ],
        "{}",
        r.stdout
    );

    let dir = plib::tmp::Builder::new()
        .prefix("c17_pragma_i_")
        .tempdir()
        .expect("tempdir");
    let i = dir.path().join("t.i");
    std::fs::write(&i, &r.stdout).expect("write");
    let obj = dir.path().join("t.o");
    let c = run_c17(&["-c", "-o", obj.to_str().unwrap(), i.to_str().unwrap()]);
    assert!(c.success, "{}", c.stderr);
    for want in [
        "warning: alignment in '#pragma pack' must be 1, 2, 4, 8 or 16 [-Wpragmas]",
        "warning: expected '(' after '#pragma pack' [-Wpragmas]",
        "warning: no matching push for '#pragma GCC visibility pop' [-Wpragmas]",
        "warning: expected 'big-endian', 'little-endian', or 'default' after \
         '#pragma scalar_storage_order' [-Wpragmas]",
    ] {
        assert!(c.stderr.contains(want), "{want:?} in:\n{}", c.stderr);
    }
}

/// `#include_next` resumes the search *after* the directory the current file
/// came from -- and `-I` directories are part of that search.
///
/// The `-I` list and the system list are stored separately, and the resume
/// index only ever indexed the system list. A header found through `-I` had no
/// index to resume from, so it restarted at the system list's first entry and
/// never saw the remaining `-I` directories: `#include_next <n.h>` written in
/// `ia/n.h` under `-Iia -Iib` reported "file not found" where gcc finds
/// `ib/n.h`.
#[test]
fn preprocessor_include_next_walks_the_dash_i_path() {
    let dir = plib::tmp::Builder::new()
        .prefix("c17_include_next_")
        .tempdir()
        .unwrap();
    let (a, b, c) = (
        dir.path().join("a"),
        dir.path().join("b"),
        dir.path().join("c"),
    );
    for d in [&a, &b, &c] {
        std::fs::create_dir(d).unwrap();
    }
    // Three levels, so the resume point has to advance each time rather than
    // merely leave the first directory.
    std::fs::write(a.join("n.h"), "#include_next <n.h>\n#define L1 1\n").unwrap();
    std::fs::write(b.join("n.h"), "#include_next <n.h>\n#define L2 2\n").unwrap();
    std::fs::write(c.join("n.h"), "#define L3 3\n").unwrap();

    let src = dir.path().join("m.c");
    std::fs::write(&src, "#include <n.h>\nint x = L1 + L2 + L3;\n").unwrap();

    let r = run_c17(&[
        "-E",
        &format!("-I{}", a.display()),
        &format!("-I{}", b.display()),
        &format!("-I{}", c.display()),
        &src.to_string_lossy(),
    ]);
    assert!(r.success, "include_next failed:\n{}", r.stderr);
    let text: String = r.stdout.split_whitespace().collect::<Vec<_>>().join(" ");
    assert!(
        text.contains("int x = 1 + 2 + 3;"),
        "every level should have been reached:\n{}",
        r.stdout
    );
}

/// `-dD` keeps every `#define` and `#undef` in the preprocessed text, where
/// it stood, after the macros in force before the source. dpkg runs
/// `echo '#include "dselect-curses.h"' | gcc -E -dD - >curkeys.hpp` and
/// reads curses' `KEY_*` definitions back out; c17 refused the option as
/// clap's `unexpected argument '-d'`.
#[test]
fn preprocessor_dash_dd_keeps_the_definitions() {
    let dir = plib::tmp::Builder::new()
        .prefix("c17_dash_dd_")
        .tempdir()
        .unwrap();
    std::fs::write(
        dir.path().join("h.h"),
        "#define CUR_KEY 0401\n#undef CUR_KEY\n#define KEY_DOWN 0402 /* down */\n",
    )
    .unwrap();
    let src = dir.path().join("m.c");
    std::fs::write(
        &src,
        "#include \"h.h\"\n#define A 1\nint a = A;\n#undef A\n\
         #define F(x)  (x +   1)\nint b = F(2);\n#if 0\n#define SKIPPED 1\n#endif\n",
    )
    .unwrap();
    let r = run_c17(&["-E", "-dD", "-P", "-DCMD=7", &src.to_string_lossy()]);
    assert!(r.success, "{}", r.stderr);
    let lines: Vec<&str> = r.stdout.lines().filter(|l| !l.trim().is_empty()).collect();
    let want = [
        "#define CUR_KEY 0401",
        "#undef CUR_KEY",
        "#define KEY_DOWN 0402",
        "#define A 1",
        "int a = 1;",
        "#undef A",
        "#define F(x) (x + 1)",
        "int b = (2 + 1);",
    ];
    assert!(lines.len() > want.len(), "{}", r.stdout);
    let (head, tail) = lines.split_at(lines.len() - want.len());
    assert_eq!(tail, want, "{}", r.stdout);
    // Ahead of the source: the predefined macros and the command line's.
    for first in ["#define __STDC_VERSION__ 201710L", "#define CMD 7"] {
        assert!(head.contains(&first), "{first} missing:\n{}", r.stdout);
    }

    // Line markers still name the source, after the definitions ahead of it.
    let r = run_c17(&["-E", "-dD", &src.to_string_lossy()]);
    assert!(r.success, "{}", r.stderr);
    let at = r.stdout.find("int a = 1;").expect("text");
    let before = &r.stdout[..at];
    let marker = before.rfind("\n# ").expect("a marker before the text");
    let line: u32 = before[marker + 3..]
        .split_whitespace()
        .next()
        .unwrap()
        .parse()
        .unwrap();
    // Count lines from the marker to the text: the text is on source line 3.
    let gap = before[marker + 1..].matches('\n').count() as u32 - 1;
    assert_eq!(line + gap, 3, "{}", r.stdout);
}

/// `-iquote DIR` and `-iquoteDIR` add a directory searched for `"..."`
/// includes ahead of `-I`, and not for `<...>` ones. guile builds libguile
/// with `-iquote.` and dpkg with `-iquote .`; c17 refused both as clap's
/// `unexpected argument '-i'`.
#[test]
fn preprocessor_iquote_serves_quote_includes() {
    let dir = plib::tmp::Builder::new()
        .prefix("c17_iquote_")
        .tempdir()
        .unwrap();
    let (iq, i) = (dir.path().join("iq"), dir.path().join("i"));
    for d in [&iq, &i] {
        std::fs::create_dir(d).unwrap();
    }
    std::fs::write(iq.join("h.h"), "#define WHERE iquote\n").unwrap();
    std::fs::write(i.join("h.h"), "#define WHERE dash_i\n").unwrap();
    let src = dir.path().join("sub").join("m.c");
    std::fs::create_dir(src.parent().unwrap()).unwrap();
    std::fs::write(
        &src,
        "#include \"h.h\"\nq WHERE\n#undef WHERE\n#include <h.h>\na WHERE\n",
    )
    .unwrap();

    let dash_i = format!("-I{}", i.display());
    let joined = format!("-iquote{}", iq.display());
    let iq_s = iq.to_string_lossy();
    for spelling in [&["-iquote", iq_s.as_ref()][..], &[joined.as_str()]] {
        let mut args = vec!["-E", "-P", dash_i.as_str()];
        args.extend(spelling);
        let src_s = src.to_string_lossy();
        args.push(&src_s);
        let r = run_c17(&args);
        assert!(r.success, "{spelling:?}: {}", r.stderr);
        let text: String = r.stdout.split_whitespace().collect::<Vec<_>>().join(" ");
        assert_eq!(text, "q iquote a dash_i", "{spelling:?}");
    }
}

/// The other half of the same chain: a file found on a *system* path still
/// resumes after that path, not from the front of it. `-I` directories come
/// first on the chain -- mistaking a system position for a `-I` one would
/// make `#include_next` from a system header re-find the very file it was
/// written in, and loop.
#[test]
fn preprocessor_include_next_from_a_system_path_still_advances() {
    let dir = plib::tmp::Builder::new()
        .prefix("c17_include_next_sys_")
        .tempdir()
        .unwrap();
    let (q, s1, s2) = (
        dir.path().join("q"),
        dir.path().join("s1"),
        dir.path().join("s2"),
    );
    for d in [&q, &s1, &s2] {
        std::fs::create_dir(d).unwrap();
    }
    // A -I directory that is *not* on the chain, so it only contributes to the
    // numbering.
    std::fs::write(q.join("unrelated.h"), "#define UNUSED 0\n").unwrap();
    std::fs::write(s1.join("n.h"), "#include_next <n.h>\n#define S1 1\n").unwrap();
    std::fs::write(s2.join("n.h"), "#define S2 2\n").unwrap();

    let src = dir.path().join("m.c");
    std::fs::write(&src, "#include <n.h>\nint y = S1 + S2;\n").unwrap();

    let r = run_c17(&[
        "-E",
        &format!("-I{}", q.display()),
        "--isystem",
        &s1.to_string_lossy(),
        "--isystem",
        &s2.to_string_lossy(),
        &src.to_string_lossy(),
    ]);
    assert!(
        r.success,
        "include_next from a system path failed:\n{}",
        r.stderr
    );
    let text: String = r.stdout.split_whitespace().collect::<Vec<_>>().join(" ");
    assert!(
        text.contains("int y = 1 + 2;"),
        "expected both system levels:\n{}",
        r.stdout
    );
}

/// A project's own `<limits.h>` that forwards with `#include_next`, as
/// gnulib's replacement headers do, reaches c17's bundled one, which sits
/// between the `-I` and the system directories, and through it the system's:
/// both the compiler's sizes and the C library's POSIX limits arrive. The
/// bundled headers used to be skipped by every `#include_next`, and the
/// bundled `<limits.h>` never forwarded at all.
#[test]
fn preprocessor_include_next_reaches_bundled_then_system_limits() {
    let dir = plib::tmp::Builder::new()
        .prefix("c17_include_next_bundled_")
        .tempdir()
        .unwrap();
    let inc = dir.path().join("inc");
    std::fs::create_dir(&inc).unwrap();
    std::fs::write(
        inc.join("limits.h"),
        "#include_next <limits.h>\n#define WRAPPED 1\n",
    )
    .unwrap();

    let src = dir.path().join("m.c");
    std::fs::write(
        &src,
        "#include <limits.h>\n\
         #if !(WRAPPED && INT_MAX == __INT_MAX__ && LINE_MAX >= _POSIX2_LINE_MAX)\n\
         #error not every layer arrived\n\
         #endif\n\
         int main(void) { return 0; }\n",
    )
    .unwrap();

    let r = run_c17(&[
        "-E",
        &format!("-I{}", inc.display()),
        &src.to_string_lossy(),
    ]);
    assert!(r.success, "include_next chain failed:\n{}", r.stderr);
}

/// `-nostdinc` drops the *target's own* header directories. It does not drop
/// the ones the caller named with `-isystem` or `-idirafter`: those were asked
/// for explicitly, and gcc keeps searching them.
///
/// c17 held one flag for "use system paths", cleared it for `-nostdinc`, and
/// so lost all three at once -- `-nostdinc -isystem d` could not find a header
/// sitting in `d`.
#[test]
fn preprocessor_nostdinc_keeps_the_caller_s_system_paths() {
    let dir = plib::tmp::Builder::new()
        .prefix("c17_nostdinc_")
        .tempdir()
        .unwrap();
    let (sys, quote) = (dir.path().join("sys"), dir.path().join("q"));
    for d in [&sys, &quote] {
        std::fs::create_dir(d).unwrap();
    }
    std::fs::write(sys.join("h.h"), "#define FROM_SYSTEM 1\n").unwrap();
    std::fs::write(quote.join("qh.h"), "#define FROM_QUOTE 2\n").unwrap();
    let src = dir.path().join("m.c");
    std::fs::write(
        &src,
        "#include <h.h>\n#include \"qh.h\"\nint a = FROM_SYSTEM;\nint b = FROM_QUOTE;\n",
    )
    .unwrap();

    for flag in ["--isystem", "--idirafter"] {
        let r = run_c17(&[
            "-E",
            "-nostdinc",
            flag,
            &sys.to_string_lossy(),
            &format!("-I{}", quote.display()),
            &src.to_string_lossy(),
        ]);
        assert!(r.success, "{} under -nostdinc failed:\n{}", flag, r.stderr);
        let text: String = r.stdout.split_whitespace().collect::<Vec<_>>().join(" ");
        assert!(
            text.contains("int a = 1;") && text.contains("int b = 2;"),
            "{} should still be searched under -nostdinc:\n{}",
            flag,
            r.stdout
        );
    }

    // The half that must keep working: `-nostdinc` on its own really does drop
    // the standard directories, the bundled headers among them -- `gcc
    // -nostdinc` cannot find <stddef.h> either.
    let bare = dir.path().join("bare.c");
    std::fs::write(&bare, "#include <stddef.h>\n").unwrap();
    let r = run_c17(&["-E", "-nostdinc", &bare.to_string_lossy()]);
    assert!(
        !r.success,
        "-nostdinc should drop the standard directories:\n{}",
        r.stdout
    );
}

/// Conditional directives among a function-like macro's arguments are
/// obeyed, as gcc does (C17 6.10.3p11 leaves it undefined). binutils'
/// bfd/elfnn-aarch64.c writes its `HOWTO` table that way:
/// `#if ARCH_SIZE == 64` picks the name argument.
#[test]
fn preprocessor_conditionals_inside_macro_arguments() {
    let code = r#"
#define HOWTO(type, size, name, mask) { type, size, name, mask }
#define ARCH_SIZE 64
struct howto { int type, size; const char *name; long mask; };
static const struct howto table[] = {
  HOWTO (1, 4,
#if ARCH_SIZE == 64
         "R_AARCH64_TLS_DTPMOD64",
#else
         "R_AARCH64_TLS_DTPMOD",
#endif
         -1L),
  HOWTO (2,
#ifdef UNDEFINED_THING
         (8, 9),
#elif ARCH_SIZE == 32
         16,
#else
         8,
#endif
         "two", 0),
};

int main(void)
{
    if (sizeof table / sizeof table[0] != 2) return 1;
    if (table[0].name[20] != '6' || table[0].mask != -1L) return 2;
    if (table[1].size != 8 || table[1].name[0] != 't') return 3;
    return 0;
}
"#;
    assert_eq!(compile_and_run("pp_conditionals_in_args", code, &[]), 0);
}

/// In assembly a `#` line that names no directive is passed through,
/// macro-replaced, as gcc's `-lang-asm` does -- a number after the `#` is no
/// linemarker there. Linux's chacha-ssse3-x86_64.S has an indented
/// `# 7/12-bit ...` comment after a macro line; taken as a linemarker it
/// joined the next line onto the previous one (`endbr64and $~63,%rsp`).
/// Expected text is gcc 13's `-E -P -x assembler-with-cpp`, line by line.
#[test]
fn preprocessor_assembly_hash_number_line_is_text() {
    let src = "#define START(n) .globl n ; n: endbr64\n\
               #define FOO bar\n\
               START(f)\n\
               \t# 7/12-bit word rotation uses traditional shift+OR.\n\
               \tand $~63,%rsp\n\
               # 42 is the answer FOO\n\
               # 100 \"foo.S\"\n\
               \t.long __LINE__\n\
               # save FOO\n\
               #! FOO\n\
               #\n\
               #if 0\n\
               # 5 skipped\n\
               #endif\n\
               \tret\n";
    let dir = plib::tmp::Builder::new()
        .prefix("c17_asm_hash_number_")
        .tempdir()
        .unwrap();
    let s = dir.path().join("t.S");
    std::fs::write(&s, src).unwrap();
    let r = run_c17(&["-E", "-P", &s.to_string_lossy()]);
    assert!(r.success, "-E of a .S failed: {}", r.stderr);
    let lines: Vec<&str> = r
        .stdout
        .lines()
        .map(str::trim)
        .filter(|l| !l.is_empty())
        .collect();
    assert_eq!(
        lines,
        [
            ".globl f ; f: endbr64",
            "# 7/12-bit word rotation uses traditional shift+OR.",
            "and $~63,%rsp",
            "# 42 is the answer bar",
            "# 100 \"foo.S\"",
            ".long 8",
            "# save bar",
            "#! bar",
            "ret",
        ],
        "{}",
        r.stdout
    );

    // And the whole pipeline assembles it.
    #[cfg(all(target_os = "linux", target_arch = "x86_64"))]
    {
        let o = dir.path().join("t.o");
        let r = run_c17(&["-c", &s.to_string_lossy(), "-o", &o.to_string_lossy()]);
        assert!(r.success, "assembling the .S failed: {}", r.stderr);
    }
}

/// LEXPP-1, LEXPP-3, LEXPP-6:
/// - Include guards with `#else` / `#elif` at guard depth must NOT be skipped
///   on re-inclusion (both `#ifndef` and `#if !defined`).
/// - `__VA_ARGS__` pre-expands once per macro invocation (matching named params).
/// - Stringifying a kept comment (`-E -C`) with non-ASCII UTF-8 bytes must not
///   double-encode its bytes.
#[test]
fn preprocessor_guard_else_va_args_cache_and_comment_stringify() {
    // 1. LEXPP-1: #ifndef / #else and #if !defined / #elif at guard depth.
    let dir = plib::tmp::Builder::new()
        .prefix("c17_guard_else_")
        .tempdir()
        .unwrap();
    let write = |name: &str, text: &str| std::fs::write(dir.path().join(name), text).unwrap();
    write(
        "mode.h",
        "#ifndef MODE_H\n#define MODE_H\n#define MODE 1\n#else\n#undef MODE\n#define MODE 2\n#endif\n",
    );
    write(
        "elif.h",
        "#if !defined(ELIF_H)\n#define ELIF_H\nint first_time;\n#elif defined(ELIF_H)\nint second_time;\n#endif\n",
    );
    write(
        "main.c",
        "#include \"mode.h\"\n#include \"mode.h\"\n#include \"elif.h\"\n#include \"elif.h\"\nint val = MODE;\n",
    );
    let r = run_c17(&["-E", "-P", dir.path().join("main.c").to_str().unwrap()]);
    assert!(r.success, "guard #else/#elif -E failed: {}", r.stderr);
    assert!(
        r.stdout.contains("int val = 2;"),
        "expected MODE == 2 from #else branch on 2nd include, got:\n{}",
        r.stdout
    );
    assert!(
        r.stdout.contains("int second_time;"),
        "expected #elif branch on 2nd include, got:\n{}",
        r.stdout
    );

    // 2. LEXPP-3: __VA_ARGS__ must pre-expand once, not per occurrence.
    let va_src =
        "#define V(...) __VA_ARGS__ __VA_ARGS__\nint a[] = { V(__COUNTER__), __COUNTER__ };\n";
    let r = preprocess_text("va_args_counter", va_src, &["-P"]);
    assert!(r.success, "va_args -E failed: {}", r.stderr);
    assert!(
        r.stdout.contains("{ 0 0, 1 }"),
        "expected __VA_ARGS__ cached as '0 0, 1', got:\n{}",
        r.stdout
    );

    // 3. LEXPP-6: stringifying a kept UTF-8 comment under -E -C must not mojibake.
    let cmt_src = "#define S(x) #x\nconst char *s = S(a /* café */ b);\n";
    let r = preprocess_text("comment_stringify_utf8", cmt_src, &["-P", "-C"]);
    assert!(r.success, "comment stringify -E -C failed: {}", r.stderr);
    assert!(
        r.stdout.contains("/* café */"),
        "expected intact UTF-8 in stringified comment, got:\n{}",
        r.stdout
    );
}
