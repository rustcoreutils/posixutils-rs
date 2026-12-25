//
// Copyright (c) 2025-2026 Jeff Garzik
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//
// POSIX.1-2024 conformance tests for cflow, ctags, and cxref.
//
// Each test names the audit item it covers; `git log --grep '#R6'` finds the
// finding by number. These are
// deliberately negative-path and format-exactness tests: the pre-existing
// mega-tests in this directory prove that accepted input produces plausible
// output, which is why none of them caught the defects recorded in the audit.
//

use plib::tmp::TempDir;
use std::fs;
use std::process::Command;

fn exe_for(bin: &str) -> &'static str {
    match bin {
        "cflow" => env!("CARGO_BIN_EXE_cflow"),
        "ctags" => env!("CARGO_BIN_EXE_ctags"),
        "cxref" => env!("CARGO_BIN_EXE_cxref"),
        // The `.i` tests drive the compiler to produce the operand they then
        // feed to a tool, so the round trip is exercised end to end.
        "c17" => env!("CARGO_BIN_EXE_c17"),
        _ => unreachable!(),
    }
}

fn run(bin: &str, args: &[&str]) -> (String, String, i32) {
    run_env(bin, args, &[])
}

fn run_env(bin: &str, args: &[&str], env: &[(&str, &str)]) -> (String, String, i32) {
    // Run in a scratch directory. ctags writes its default `tags` file into the
    // working directory whenever -f is absent, and the crate root is the cwd
    // under `cargo test`; without this, tests would litter the repository.
    // Every fixture path these tests pass is absolute, so this is transparent.
    let cwd = TempDir::new().unwrap();

    let mut cmd = Command::new(exe_for(bin));
    cmd.args(args).current_dir(cwd.path());
    for (k, v) in env {
        cmd.env(k, v);
    }
    let output = cmd
        .output()
        .unwrap_or_else(|e| panic!("failed to execute {}: {}", bin, e));
    (
        String::from_utf8_lossy(&output.stdout).to_string(),
        String::from_utf8_lossy(&output.stderr).to_string(),
        output.status.code().unwrap_or(-1),
    )
}

/// `PATH` with `bindir` first, so `cflow` finds the `lex` and `yacc` this
/// workspace builds rather than whatever the host happens to offer.
///
/// A missing or empty `PATH` is not an error worth panicking over: the build
/// directory alone is exactly what these tests need on it.
fn path_with_bindir(bindir: &std::path::Path) -> String {
    match std::env::var("PATH") {
        Ok(p) if !p.is_empty() => format!("{}:{}", bindir.display(), p),
        _ => bindir.display().to_string(),
    }
}

/// Write `content` into a fresh temp dir and return (dir, path-as-string).
fn src(dir: &TempDir, name: &str, content: &str) -> String {
    let p = dir.path().join(name);
    fs::write(&p, content).unwrap();
    p.to_str().unwrap().to_string()
}

// ============================================================================
// EXIT STATUS — audit #F1, #T1, #R3
//
// POSIX EXIT STATUS for all three utilities: "0 Successful completion.
// >0 An error occurred."  Every one of them previously printed a diagnostic
// and then returned 0.
// ============================================================================

#[test]
fn tools_exit_status_mega() {
    let dir = TempDir::new().unwrap();
    let missing = dir.path().join("nosuch.c");
    let missing = missing.to_str().unwrap();

    let good = src(&dir, "good.c", "int alpha(void) { return 0; }\n");
    let unknown = src(&dir, "thing.pas", "begin end.\n");
    // Refers to an identifier that was never declared: the C front end emits a
    // diagnostic of its own, which must also force a non-zero status.
    let bad = src(&dir, "bad.c", "int f(void) { return never_declared(); }\n");

    for tool in ["cflow", "ctags", "cxref"] {
        // A file that cannot be opened is an error.
        let (_, stderr, code) = run(tool, &[missing]);
        assert_ne!(code, 0, "{}: missing file must exit non-zero", tool);
        assert!(
            stderr.contains("nosuch.c"),
            "{}: diagnostic should name the file, got {:?}",
            tool,
            stderr
        );

        // An operand the utility refuses to process is an error.
        let (_, _, code) = run(tool, &[&unknown]);
        assert_ne!(code, 0, "{}: unusable operand must exit non-zero", tool);

        // A front-end diagnostic must reach the exit status too.
        let (_, stderr, code) = run(tool, &[&bad]);
        assert_ne!(
            code, 0,
            "{}: front-end error must exit non-zero (stderr: {})",
            tool, stderr
        );

        // ...and a clean run must still succeed.
        let (_, stderr, code) = run(tool, &[&good]);
        assert_eq!(code, 0, "{}: clean run must exit 0 ({})", tool, stderr);
    }
}

// ============================================================================
// ctags — audit #T2, #T3, #T6, #T7, #T9
// ============================================================================

/// #T2: a tag name that appears in more than one file must not lose entries.
/// The old map was keyed by name alone, so the second `init` silently replaced
/// the first.
#[test]
fn ctags_duplicate_names_all_survive() {
    let dir = TempDir::new().unwrap();
    let f1 = src(&dir, "f1.c", "int init(void) { return 1; }\n");
    let f2 = src(&dir, "f2.c", "int init(void) { return 2; }\n");
    let tags = dir.path().join("tags");

    let (_, stderr, code) = run("ctags", &["-f", tags.to_str().unwrap(), &f1, &f2]);
    assert_eq!(code, 0, "{}", stderr);

    let body = fs::read_to_string(&tags).unwrap();
    let init_lines: Vec<&str> = body.lines().filter(|l| l.starts_with("init\t")).collect();
    assert_eq!(
        init_lines.len(),
        2,
        "both definitions of `init` must be tagged, got: {:?}",
        body
    );
    assert!(init_lines.iter().any(|l| l.contains("f1.c")));
    assert!(init_lines.iter().any(|l| l.contains("f2.c")));
}

/// #T3: POSIX STDOUT mandates `"%s %d %s %s"` for -x — single spaces, and
/// <text> is the text of the line, so leading indentation is part of it.
#[test]
fn ctags_index_format_is_exact() {
    let dir = TempDir::new().unwrap();
    let f = src(
        &dir,
        "x.c",
        "int alpha(void) { return 0; }\n  int inset(void) { return 1; }\n",
    );

    let (stdout, stderr, code) = run("ctags", &["-x", &f]);
    assert_eq!(code, 0, "{}", stderr);

    let alpha = stdout
        .lines()
        .find(|l| l.starts_with("alpha "))
        .expect("alpha line");
    // name SP line SP file SP text — exactly three single-space separators
    // before the text field, and no column padding.
    assert_eq!(
        alpha,
        format!("alpha 1 {} int alpha(void) {{ return 0; }}", f),
        "unexpected -x format"
    );

    let inset = stdout
        .lines()
        .find(|l| l.starts_with("inset "))
        .expect("inset line");
    assert!(
        inset.ends_with("  int inset(void) { return 1; }"),
        "leading indentation of the source line must be preserved, got {:?}",
        inset
    );
}

/// #T6: `typedef struct { ... } Name;` spans lines, so the typedef keyword and
/// the declared name are never on the same line.
#[test]
fn ctags_multiline_typedef_is_tagged() {
    let dir = TempDir::new().unwrap();
    let f = src(
        &dir,
        "t.c",
        "typedef struct {\n    int x;\n} Widget;\n\ntypedef int simple_t;\n",
    );
    let tags = dir.path().join("tags");

    let (_, stderr, code) = run("ctags", &["-f", tags.to_str().unwrap(), &f]);
    assert_eq!(code, 0, "{}", stderr);

    let body = fs::read_to_string(&tags).unwrap();
    assert!(
        body.lines().any(|l| l.starts_with("Widget\t")),
        "multi-line typedef should be tagged: {:?}",
        body
    );
    // The search pattern must match the line the name is actually on.
    assert!(
        body.contains("/^} Widget;$/"),
        "pattern should anchor to the declarator line: {:?}",
        body
    );
    assert!(
        body.lines().any(|l| l.starts_with("simple_t\t")),
        "single-line typedef must still work: {:?}",
        body
    );
}

/// #T7: the two SYNOPSIS forms are mutually exclusive.
#[test]
fn ctags_index_conflicts_with_tagsfile_options() {
    let dir = TempDir::new().unwrap();
    let f = src(&dir, "c.c", "int q(void) { return 0; }\n");

    for extra in [vec!["-a"], vec!["-f", "othertags"]] {
        let mut args = vec!["-x"];
        args.extend(extra.iter().copied());
        args.push(&f);
        let (_, stderr, code) = run("ctags", &args);
        assert_ne!(code, 0, "-x with {:?} should be rejected", extra);
        assert!(
            stderr.contains("cannot be used with"),
            "expected a conflict diagnostic, got {:?}",
            stderr
        );
    }
}

/// #T9: a stray non-UTF-8 byte must not cost the file all of its tags.
#[test]
fn ctags_tolerates_non_utf8_input() {
    let dir = TempDir::new().unwrap();
    let p = dir.path().join("latin.c");
    let mut bytes = b"/* caf\xe9 */\nint tagme(void) { return 0; }\n".to_vec();
    bytes.push(b'\n');
    fs::write(&p, &bytes).unwrap();
    let tags = dir.path().join("tags");

    let (_, stderr, code) = run(
        "ctags",
        &["-f", tags.to_str().unwrap(), p.to_str().unwrap()],
    );
    assert_eq!(code, 0, "non-UTF-8 input should not be fatal: {}", stderr);
    let body = fs::read_to_string(&tags).unwrap();
    assert!(
        body.contains("tagme"),
        "tags should still be produced: {:?}",
        body
    );
}

// ============================================================================
// cxref — audit #R1, #R2, #R4, #R5, #R7, #R8, #R11
// ============================================================================

/// Return the reference column(s) of the row whose symbol is `name`.
fn cxref_rows<'a>(out: &'a str, name: &str) -> Vec<&'a str> {
    out.lines()
        .filter(|l| l.split_whitespace().next() == Some(name))
        .collect()
}

/// #R1: macros are consumed by the preprocessor, so a `#define` used to be
/// absent from the listing entirely.
#[test]
fn cxref_macros_are_cross_referenced() {
    let dir = TempDir::new().unwrap();
    let f = src(
        &dir,
        "m.c",
        "#define MAXV 10\nint g;\nint f(void) { return g + MAXV; }\n",
    );

    let (stdout, stderr, code) = run("cxref", &["-s", &f]);
    assert_eq!(code, 0, "{}", stderr);

    let rows = cxref_rows(&stdout, "MAXV");
    assert!(!rows.is_empty(), "MAXV should be listed: {:?}", stdout);
    let joined = rows.join(" ");
    assert!(
        joined.contains("*1"),
        "the #define line should be the declaring reference: {:?}",
        joined
    );
    assert!(
        joined.contains(" 3") || joined.ends_with("3"),
        "the use on line 3 should be referenced: {:?}",
        joined
    );
}

/// #R2: declarations without an initializer previously reported line 0, and
/// uninitialized locals were dropped from the listing altogether.
#[test]
fn cxref_declaration_line_numbers_are_real() {
    let dir = TempDir::new().unwrap();
    let f = src(
        &dir,
        "d.c",
        "int g;\nint fn(void) {\n    int loc;\n    loc = g;\n    return loc;\n}\n",
    );

    let (stdout, stderr, code) = run("cxref", &["-s", &f]);
    assert_eq!(code, 0, "{}", stderr);

    assert!(
        !stdout.contains("*0"),
        "no declaration should report line 0: {:?}",
        stdout
    );
    let g = cxref_rows(&stdout, "g").join(" ");
    assert!(
        g.contains("*1"),
        "uninitialized global should be declared on line 1: {:?}",
        g
    );
    let loc = cxref_rows(&stdout, "loc").join(" ");
    assert!(
        loc.contains("*3"),
        "uninitialized local should appear, declared on line 3: {:?}",
        loc
    );
}

/// #R4: POSIX STDOUT requires a per-file name line when -c is absent, which
/// also makes -c meaningfully different from the default.
#[test]
fn cxref_per_file_header_distinguishes_combined() {
    let dir = TempDir::new().unwrap();
    let p = src(&dir, "p.c", "int aaa;\n");
    let q = src(&dir, "q.c", "int bbb;\n");

    let (plain, stderr, code) = run("cxref", &[&p, &q]);
    assert_eq!(code, 0, "{}", stderr);
    assert!(
        plain.lines().any(|l| l.trim() == p),
        "input file name should appear on its own line: {:?}",
        plain
    );
    assert!(plain.lines().any(|l| l.trim() == q));

    let (combined, _, code) = run("cxref", &["-c", &p, &q]);
    assert_eq!(code, 0);
    assert!(
        !combined.lines().any(|l| l.trim() == p),
        "-c must not emit per-file headers: {:?}",
        combined
    );
    assert_ne!(
        plain, combined,
        "-c must produce different output from the default"
    );

    // -s suppresses filenames, header included.
    let (silent, _, _) = run("cxref", &["-s", &p]);
    assert!(!silent.contains(&p), "-s should suppress filenames");
}

/// #R5: a function name is not "a symbol appearing inside a function", so its
/// own definition belongs to file scope.
#[test]
fn cxref_function_definition_is_file_scope() {
    let dir = TempDir::new().unwrap();
    let f = src(&dir, "s.c", "int helper(void) {\n    return 1;\n}\n");

    let (stdout, stderr, code) = run("cxref", &["-s", &f]);
    assert_eq!(code, 0, "{}", stderr);

    let rows = cxref_rows(&stdout, "helper");
    assert_eq!(rows.len(), 1, "expected a single row: {:?}", stdout);
    // Row layout is "name  <file>  <function>  refs"; with -s the file column
    // is blank, so a file-scope row must not name `helper` a second time.
    let after_name = rows[0].trim_start().trim_start_matches("helper");
    assert!(
        !after_name.contains("helper"),
        "function's own definition should not be scoped to itself: {:?}",
        rows[0]
    );
}

/// #R7: LC_COLLATE determines the order of the symbol listing.
#[test]
fn cxref_sort_respects_lc_collate() {
    let dir = TempDir::new().unwrap();
    let f = src(&dir, "coll.c", "int apple;\nint Banana;\nint cherry;\n");

    let order = |env: &[(&str, &str)]| -> Vec<String> {
        let (out, _, _) = run_env("cxref", &["-s", &f], env);
        out.lines()
            .filter_map(|l| l.split_whitespace().next())
            .map(String::from)
            .collect()
    };

    // In the POSIX locale collation is by byte value, so uppercase sorts first.
    let c_order = order(&[("LC_ALL", "C")]);
    assert_eq!(
        c_order,
        vec!["Banana", "apple", "cherry"],
        "POSIX locale should collate by byte value"
    );
}

/// #R8: cxref's OPERANDS section names no filename suffix rule.
#[test]
fn cxref_accepts_any_pathname() {
    let dir = TempDir::new().unwrap();
    let f = src(&dir, "source_without_suffix", "int visible;\n");

    let (stdout, stderr, code) = run("cxref", &["-s", &f]);
    assert_eq!(
        code, 0,
        "suffix-less C source should be accepted: {}",
        stderr
    );
    assert!(
        stdout.contains("visible"),
        "symbols should be listed: {:?}",
        stdout
    );
}

/// #R11: -w bounds the whole line, not just the line-number run.
#[test]
fn cxref_width_bounds_every_line() {
    let dir = TempDir::new().unwrap();
    let body = format!(
        "int aa;\nint use(void) {{ return {}; }}\n",
        vec!["aa"; 20].join(" + ")
    );
    let f = src(&dir, "a_rather_long_source_file_name.c", &body);

    for width in [80usize, 40, 20] {
        let w = width.to_string();
        let (stdout, stderr, code) = run_env("cxref", &["-w", &w, &f], &[("LC_ALL", "C")]);
        assert_eq!(code, 0, "{}", stderr);
        for line in stdout.lines() {
            // The per-file header is the filename itself and cannot be folded.
            if line.trim() == f {
                continue;
            }
            assert!(
                line.len() <= width,
                "-w {} exceeded by {:?} (len {})",
                width,
                line,
                line.len()
            );
        }
    }
}

// ============================================================================
// cflow — audit #F2, #F3, #F7, #F8, #F9, #F10, #F12
// ============================================================================

/// The worked EXAMPLE from the cflow spec, reproduced verbatim.
///
/// This single fixture pins #F2 (data symbols under -i x), #F12 (the definition
/// line is the declarator's, not the type specifier's) and the `<>` form for an
/// undefined reference all at once.
const SPEC_EXAMPLE: &str = "int i;\nint f();\nint g();\nint h();\nint\nmain(void)\n{\n    f();\n    g();\n    f();\n}\nint\nf()\n{\n    i = h();\n}\n";

#[test]
fn cflow_reproduces_spec_example() {
    let dir = TempDir::new().unwrap();
    let f = src(&dir, "file.c", SPEC_EXAMPLE);

    let (stdout, stderr, code) = run("cflow", &["-i", "x", &f]);
    assert_eq!(code, 0, "{}", stderr);

    // Indentation width is "at least one column position per level" and so is
    // not fixed by the spec; compare with runs of spaces collapsed.
    let squeeze = |s: &str| {
        s.lines()
            .map(|l| {
                let mut out = String::new();
                let mut prev_space = false;
                for c in l.chars() {
                    if c == ' ' {
                        if !prev_space {
                            out.push(' ');
                        }
                        prev_space = true;
                    } else {
                        out.push(c);
                        prev_space = false;
                    }
                }
                out
            })
            .collect::<Vec<_>>()
    };

    let expected = vec![
        format!("1 main: int(), <{} 6>", f),
        format!("2 f: int(), <{} 13>", f),
        "3 h: <>".to_string(),
        format!("4 i: int, <{} 1>", f),
        "5 g: <>".to_string(),
    ];
    assert_eq!(squeeze(&stdout), expected, "raw output was:\n{}", stdout);
}

/// `a ?: b` has two subexpressions, not three, and the walker `-i` uses had no
/// arm for it -- so it fell into the catch-all and reported neither half, while
/// the spelled-out `a ? a : b` reported both.
#[test]
fn cflow_elvis_operands_are_visited() {
    let dir = TempDir::new().unwrap();
    let body =
        "int gvar;\nint other;\nint pick(void) { return %s; }\nint main(void) { return pick(); }\n";

    let elvis = src(&dir, "elvis.c", &body.replace("%s", "gvar ?: other"));
    let (elvis_out, _, _) = run("cflow", &["-i", "x", &elvis]);

    let ternary = src(
        &dir,
        "ternary.c",
        &body.replace("%s", "gvar ? gvar : other"),
    );
    let (ternary_out, _, _) = run("cflow", &["-i", "x", &ternary]);

    for want in ["gvar: int", "other: int"] {
        assert!(
            elvis_out.contains(want),
            "expected {:?} from `?:`:\n{}",
            want,
            elvis_out
        );
    }
    // Same graph either way, once the filenames are taken out of it.
    assert_eq!(
        elvis_out.replace("elvis.c", "F"),
        ternary_out.replace("ternary.c", "F"),
        "`?:` and the spelled-out conditional should give the same graph"
    );
}

/// #F2: without -i x, data symbols stay out of the graph.
#[test]
fn cflow_data_symbols_require_i_x() {
    let dir = TempDir::new().unwrap();
    let f = src(&dir, "file.c", SPEC_EXAMPLE);

    let (stdout, _, _) = run("cflow", &[&f]);
    assert!(
        !stdout.lines().any(|l| l.contains(" i: ")),
        "data symbol should be absent without -i x: {:?}",
        stdout
    );
}

/// #F3: a repeated callee prints only the reference number of its definition,
/// in the same "%d %s:%s" shape as every other line.
#[test]
fn cflow_back_reference_format() {
    let dir = TempDir::new().unwrap();
    let f = src(
        &dir,
        "dia.c",
        "int shared(void){return 1;}\nint a(void){return shared();}\nint b(void){return shared();}\nint main(void){return a()+b();}\n",
    );

    let (stdout, stderr, code) = run("cflow", &[&f]);
    assert_eq!(code, 0, "{}", stderr);

    let repeat = stdout
        .lines()
        .rfind(|l| l.contains("shared:"))
        .expect("a repeated reference to `shared`");
    assert!(
        repeat.trim_end().ends_with("shared: 3"),
        "back-reference should be `name: <refnum>`, got {:?}",
        repeat
    );
    assert!(
        !stdout.contains('{') && !stdout.contains('}'),
        "no brace-wrapped reference form should remain: {:?}",
        stdout
    );
}

/// #F7: "Attempts to set the cut-off depth to a non-positive integer shall be
/// ignored."
#[test]
fn cflow_non_positive_depth_is_ignored() {
    let dir = TempDir::new().unwrap();
    let f = src(&dir, "file.c", SPEC_EXAMPLE);

    let (baseline, _, code) = run("cflow", &[&f]);
    assert_eq!(code, 0);

    for depth in ["0", "-1"] {
        let (out, stderr, code) = run("cflow", &["-d", depth, &f]);
        assert_eq!(code, 0, "-d {} should be accepted: {}", depth, stderr);
        assert_eq!(
            out, baseline,
            "-d {} should behave as if -d were absent",
            depth
        );
    }

    // A positive depth still truncates.
    let (shallow, _, _) = run("cflow", &["-d", "1", &f]);
    assert!(shallow.lines().count() < baseline.lines().count());
}

/// #F9: -i takes exactly `x` or `_`.
#[test]
fn cflow_rejects_invalid_include_argument() {
    let dir = TempDir::new().unwrap();
    let f = src(&dir, "file.c", SPEC_EXAMPLE);

    let (_, stderr, code) = run("cflow", &["-i", "bogus", &f]);
    assert_ne!(code, 0, "invalid -i argument should be rejected");
    assert!(stderr.contains("bogus"), "got {:?}", stderr);

    for good in ["x", "_"] {
        let (_, _, code) = run("cflow", &["-i", good, &f]);
        assert_eq!(code, 0, "-i {} should be accepted", good);
    }
}

/// #F8: LC_COLLATE orders the -r listing.
#[test]
fn cflow_reverse_sort_respects_lc_collate() {
    let dir = TempDir::new().unwrap();
    let f = src(
        &dir,
        "coll.c",
        "int apple(void){return 0;}\nint Banana(void){return 0;}\nint cherry(void){return 0;}\n",
    );

    let (out, stderr, code) = run_env("cflow", &["-r", &f], &[("LC_ALL", "C")]);
    assert_eq!(code, 0, "{}", stderr);
    let names: Vec<&str> = out
        .lines()
        .filter_map(|l| l.split_whitespace().nth(1))
        .map(|n| n.trim_end_matches(':'))
        .collect();
    assert_eq!(
        names,
        vec!["Banana", "apple", "cherry"],
        "POSIX locale should collate by byte value: {:?}",
        out
    );
}

// ============================================================================
// -D / -U ordering — audit #F4, #R6
//
// cflow and cxref both state they conform to XBD 12.2 "except that the order of
// the -D, -I, and -U options ... is significant". That is the opposite of c17,
// where -U wins regardless of order, and the three utilities share one
// preprocessor.
// ============================================================================

#[test]
fn cflow_cxref_define_undefine_order_is_significant() {
    let dir = TempDir::new().unwrap();
    let f = src(
        &dir,
        "ord.c",
        "#if defined(FOO) && FOO == 2\nint foo_is_two(void) { return 0; }\n#elif defined(FOO)\nint foo_other(void) { return 0; }\n#else\nint foo_undefined(void) { return 0; }\n#endif\n",
    );

    // (options, the symbol that must appear)
    let cases = [
        (vec!["-DFOO=1", "-UFOO", "-DFOO=2"], "foo_is_two"),
        (vec!["-UFOO", "-DFOO=2"], "foo_is_two"),
        (vec!["-DFOO=1", "-UFOO"], "foo_undefined"),
        (vec!["-DFOO=1"], "foo_other"),
        // Separated spelling must behave identically to the attached one.
        (
            vec!["-D", "FOO=1", "-U", "FOO", "-D", "FOO=2"],
            "foo_is_two",
        ),
    ];

    for (opts, expected) in cases {
        for tool in ["cflow", "cxref"] {
            let mut args = opts.clone();
            if tool == "cxref" {
                args.insert(0, "-s");
            }
            args.push(&f);
            let (stdout, stderr, code) = run(tool, &args);
            assert_eq!(code, 0, "{} {:?}: {}", tool, opts, stderr);
            assert!(
                stdout.contains(expected),
                "{} {:?} should select {}, got:\n{}",
                tool,
                opts,
                expected,
                stdout
            );
        }
    }
}

// ============================================================================
// cflow object-file and lex/yacc input — audit #F5, #F6
// ============================================================================

/// #F5: DESCRIPTION requires cflow to analyze "a collection of object files".
/// Definitions from an object file report the filename and location counter
/// rather than a source line.
#[test]
fn cflow_analyzes_object_files() {
    let dir = TempDir::new().unwrap();
    let c = src(
        &dir,
        "obj.c",
        "int leaf(void){return 1;}\nint middle(void){return leaf();}\nint top(void){return middle();}\n",
    );
    let obj = dir.path().join("obj.o");

    // Build the object with our own compiler so the test needs no host toolchain
    // beyond the assembler c17 already relies on.
    let built = Command::new(env!("CARGO_BIN_EXE_c17"))
        .args(["-c", &c, "-o", obj.to_str().unwrap()])
        .output()
        .expect("run c17");
    assert!(
        built.status.success() && obj.exists(),
        "failed to build fixture object: {}",
        String::from_utf8_lossy(&built.stderr)
    );

    let (stdout, stderr, code) = run("cflow", &[obj.to_str().unwrap()]);
    assert_eq!(code, 0, "{}", stderr);

    // The call graph is recovered from relocations. Note the symbols are named
    // exactly as in the C source: Mach-O's leading underscore is an ABI
    // artifact and must not reach the listing (nor be mistaken for a C name
    // beginning with an underscore, which -i _ governs).
    assert!(
        stdout.contains("top:") && stdout.contains("middle:") && stdout.contains("leaf:"),
        "expected all three symbols: {:?}",
        stdout
    );

    // Assembler-local labels are not program symbols. c17 emits `.L…` on ELF
    // and the Mach-O assembler adds `ltmp…`/`L…`; neither belongs in a flowgraph.
    for line in stdout.lines() {
        let name = line.split_whitespace().nth(1).unwrap_or("");
        assert!(
            !name.starts_with(".L") && !name.starts_with("ltmp"),
            "assembler-local label leaked into the graph: {:?}",
            line
        );
    }
    // "...indicate the filename and location counter under which the symbol
    // appeared (for example, text)."
    assert!(
        stdout.contains("obj.o text>"),
        "definitions should carry the location counter: {:?}",
        stdout
    );
    // Nesting proves the edges were recovered, not just the symbol list.
    //
    // Only asserted where a call between two functions in the same object
    // actually leaves a relocation behind. ELF emits one even for a same-object
    // call (R_X86_64_PLT32, because the symbol may be interposed), but the
    // Mach-O arm64 assembler resolves an intra-section `bl` itself and emits
    // nothing, so there is no relocation to attribute a caller to. Edge recovery
    // for calls that *do* carry a relocation is covered on every platform by
    // `cflow_recovers_external_call_edges` below.
    #[cfg(target_os = "linux")]
    {
        let top_idx = stdout.find("top:").unwrap();
        let mid_idx = stdout.find("middle:").unwrap();
        assert!(
            mid_idx > top_idx,
            "middle should nest under top: {}",
            stdout
        );
    }
}

/// #F5, edge recovery: a call to a function defined elsewhere always leaves a
/// relocation, on every object format, because the target address cannot be
/// known at assembly time. This is the portable half of the relocation-walking
/// logic exercised by `cflow_analyzes_object_files`.
#[test]
fn cflow_recovers_external_call_edges() {
    let dir = TempDir::new().unwrap();
    let c = src(
        &dir,
        "ext.c",
        "extern int outside(int);\nint caller(void) { return outside(1); }\n",
    );
    let obj = dir.path().join("ext.o");

    let built = Command::new(env!("CARGO_BIN_EXE_c17"))
        .args(["-c", &c, "-o", obj.to_str().unwrap()])
        .output()
        .expect("run c17");
    assert!(
        built.status.success() && obj.exists(),
        "failed to build fixture object: {}",
        String::from_utf8_lossy(&built.stderr)
    );

    let (stdout, stderr, code) = run("cflow", &[obj.to_str().unwrap()]);
    assert_eq!(code, 0, "{}", stderr);

    let caller_idx = stdout.find("caller:").expect("caller should be listed");
    let outside_idx = stdout
        .find("outside:")
        .unwrap_or_else(|| panic!("the external callee should be reached: {}", stdout));
    assert!(
        outside_idx > caller_idx,
        "outside should nest under caller: {}",
        stdout
    );
    // It has no definition in this object, so it takes the undefined form.
    assert!(
        stdout.contains("outside: <>"),
        "an undefined reference is written as `<>`: {:?}",
        stdout
    );
}

/// #F6: `.l`/`.y` operands are lex/yacc input and must be "processed as
/// appropriate", not parsed as if they were C.
///
/// The error path is asserted unconditionally (a .l operand with no reachable
/// `lex` must fail loudly rather than silently contribute nothing, which is what
/// used to happen). The success path is additionally asserted when a `lex`
/// binary is present alongside the tools under test.
#[test]
fn cflow_processes_lex_input() {
    let dir = TempDir::new().unwrap();
    let l = src(
        &dir,
        "scan.l",
        "%{\nint count_digits(void);\nint yywrap(void);\n%}\n%%\n[0-9]+  { return count_digits(); }\n%%\nint count_digits(void) { return 1; }\nint yywrap(void) { return 1; }\n",
    );

    // Unreachable generator: must be a loud failure.
    let (_, stderr, code) = run_env("cflow", &[&l], &[("PATH", "/nonexistent")]);
    assert_ne!(code, 0, "a .l operand with no lex must fail");
    assert!(
        stderr.contains("lex"),
        "diagnostic should name the generator: {:?}",
        stderr
    );

    // Success path, when lex was built alongside these binaries.
    let bindir = std::path::Path::new(exe_for("cflow")).parent().unwrap();
    if bindir.join("lex").exists() {
        let path = path_with_bindir(bindir);
        let (stdout, stderr, code) = run_env("cflow", &[&l], &[("PATH", &path)]);
        assert_eq!(code, 0, "lex input should analyze cleanly: {}", stderr);
        assert!(
            stdout.contains("yylex"),
            "the generated scanner should appear in the graph: {:?}",
            stdout
        );
        // Output must reference the operand, never the temporary file.
        assert!(
            !stdout.contains("lex.yy.c"),
            "output should name the .l operand, not the generated file: {:?}",
            stdout
        );
        assert!(stdout.contains("scan.l"), "got {:?}", stdout);

        // Diagnostics must not leak the temporary path either: it is deleted
        // when the run ends, so it tells the reader nothing actionable.
        let broken = src(
            &dir,
            "broken.l",
            "%%\n[0-9]+  { return 1; }\n%%\nthis is not valid C at all @@@\n",
        );
        let (_, stderr, code) = run_env("cflow", &[&broken], &[("PATH", &path)]);
        assert_ne!(code, 0, "a .l whose generated C will not parse must fail");
        // (The fixture itself lives in a temp dir, so only the *generated*
        // filename indicates a leak.)
        assert!(
            !stderr.contains("lex.yy.c"),
            "diagnostics should name the operand, not the generated file: {:?}",
            stderr
        );
        assert!(
            stderr.contains("broken.l"),
            "diagnostic should name the operand: {:?}",
            stderr
        );
    }
}

/// Build a `.s` fixture by compiling C into assembly, and return its path.
///
/// The file lives in `dir`, which the caller owns and which must outlive the
/// run that reads it.
///
/// Every function has external linkage on purpose. Call edges are recovered
/// from relocations, and an intra-section call to a file-local symbol leaves
/// none -- a `static` callee would silently contribute no edge and make this
/// test prove less than it appears to.
fn assembler_fixture(dir: &TempDir, stem: &str) -> String {
    let c = src(
        dir,
        &format!("{}.c", stem),
        "int helper(void);\nint f(void){ return helper(); }\nint main(void){ return f(); }\n",
    );
    let s = dir.path().join(format!("{}.s", stem));
    let built = Command::new(exe_for("c17"))
        .args(["-S", &c, "-o", s.to_str().unwrap()])
        .output()
        .expect("run c17");
    assert!(
        built.status.success() && s.exists(),
        "failed to build fixture assembly: {}",
        String::from_utf8_lossy(&built.stderr)
    );
    s.to_str().unwrap().to_string()
}

/// POSIX cflow, DESCRIPTION: cflow "shall analyze a collection of object files
/// or assembler, C-language, lex, or yacc source files".
///
/// A `.s` operand used to be refused outright with "assembly files not
/// supported", which OPERANDS does not permit: it says only that such a
/// file "may have more limited information extracted from them".
#[test]
fn cflow_processes_assembler_input() {
    let dir = TempDir::new().unwrap();
    let s = assembler_fixture(&dir, "asmsrc");

    let (stdout, stderr, code) = run("cflow", &[&s]);
    assert_eq!(code, 0, "a .s operand must be analyzed: {}", stderr);

    // The graph comes back through the relocations, main -> f -> helper.
    for name in ["main:", "f:", "helper:"] {
        assert!(stdout.contains(name), "expected {:?} in {:?}", name, stdout);
    }
    // POSIX cflow, STDOUT: object-derived definitions carry "the filename and
    // location counter under which the symbol appeared".
    assert!(
        stdout.contains("asmsrc.s ") && stdout.contains("text>"),
        "definitions should name the operand and its counter: {:?}",
        stdout
    );
    // The object is a temporary the user never named; it must not surface.
    assert!(
        !stdout.contains(".o"),
        "the temporary object leaked into the report: {:?}",
        stdout
    );
}

/// A `.s` that will not assemble is a loud failure naming the operand, and an
/// unreachable assembler is too -- neither may be silently skipped.
#[test]
fn cflow_assembler_failures_are_loud() {
    let dir = TempDir::new().unwrap();

    let bad = src(&dir, "bad.s", "this is not assembly at all @@@\n");
    let (_, stderr, code) = run("cflow", &[&bad]);
    assert_ne!(code, 0, "a .s that will not assemble must fail");
    assert!(
        stderr.contains("bad.s"),
        "diagnostic should name the operand: {:?}",
        stderr
    );

    let good = assembler_fixture(&dir, "unreachable");
    let (_, stderr, code) = run_env("cflow", &[&good], &[("PATH", "/nonexistent")]);
    assert_ne!(code, 0, "a .s operand with no assembler must fail");
    assert!(
        stderr.contains("as"),
        "diagnostic should name the assembler: {:?}",
        stderr
    );
}

/// A `.S` is preprocessed before it is assembled.
///
/// POSIX OPERANDS names only `.s`; `.S` is the GCC convention for assembler
/// that needs the preprocessor, and cflow accepts it because c17 does. The
/// fixture is built on top of c17's own output rather than hand-written: an
/// assembler symbol with no `.type x, @function` is NOTYPE, and the object
/// reader will not call it a function, so a hand-rolled fixture yields an
/// empty graph and proves nothing.
#[test]
fn cflow_preprocesses_capital_s_operands() {
    let dir = TempDir::new().unwrap();
    let s = assembler_fixture(&dir, "ppasm");
    let body = fs::read_to_string(&s).unwrap();

    // Under -DUSE_ALT the callee is renamed, so the graph names a different
    // symbol -- which it can only do if the preprocessor actually ran.
    //
    // Both spellings are defined because the assembly-level name is not the C
    // name everywhere: Mach-O gives every identifier a leading underscore
    // (`__USER_LABEL_PREFIX__` is "_"), so the token here is `_helper` on
    // macOS and `helper` on ELF. Defining both beats guessing the platform --
    // on either one, the other define matches nothing. cflow strips the
    // Mach-O underscore back off, so the report reads `alt_helper` on both.
    let capital = src(
        &dir,
        "ppasm.S",
        &format!(
            "#ifdef USE_ALT\n\
             #define helper alt_helper\n\
             #define _helper _alt_helper\n\
             #endif\n{}",
            body
        ),
    );

    let (stdout, stderr, code) = run("cflow", &["-DUSE_ALT", &capital]);
    assert_eq!(code, 0, "a .S operand must be analyzed: {}", stderr);
    assert!(
        stdout.contains("alt_helper:"),
        "-D did not reach the .S: {:?}",
        stdout
    );
    // `alt_helper:` contains `helper:`, so the absence check needs the space.
    assert!(
        !stdout.contains(" helper:"),
        "the unselected branch was taken: {:?}",
        stdout
    );

    let (stdout, stderr, code) = run("cflow", &[&capital]);
    assert_eq!(code, 0, "{}", stderr);
    assert!(
        stdout.contains(" helper:") && !stdout.contains("alt_helper:"),
        "without -D the default branch should be taken: {:?}",
        stdout
    );

    // The operand is what the report names, not either temporary.
    assert!(
        stdout.contains("ppasm.S ") && !stdout.contains(".o"),
        "the report should name the operand: {:?}",
        stdout
    );
}

/// A `.S` whose preprocessing fails is a loud failure naming the operand --
/// not a file assembled from whatever the preprocessor managed to emit.
#[test]
fn cflow_capital_s_preprocessor_errors_are_loud() {
    let dir = TempDir::new().unwrap();
    let bad = src(&dir, "missing.S", "#include \"no-such-header-exists.h\"\n");

    let (_, stderr, code) = run("cflow", &[&bad]);
    assert_ne!(code, 0, "a .S that will not preprocess must fail");
    assert!(
        stderr.contains("missing.S"),
        "diagnostic should name the operand: {:?}",
        stderr
    );
}

/// One operand's failure must not condemn the next one.
///
/// The compiler front end's error state is a sticky process-global, so asking
/// "did an error happen?" after preprocessing a `.S` answers "has anything
/// failed since this process started?" -- and a clean `.S` after any earlier
/// failure was rejected without being looked at. POSIX CONSEQUENCES OF ERRORS
/// is Default here, and the utility processes the operands it was given.
#[test]
fn cflow_a_failing_operand_does_not_condemn_later_ones() {
    let dir = TempDir::new().unwrap();
    let good = {
        let s = assembler_fixture(&dir, "after");
        let body = fs::read_to_string(&s).unwrap();
        src(&dir, "after.S", &body)
    };

    // Two ways to fail first: a C operand, and another .S.
    for first in [
        src(&dir, "broken.c", "#include \"no-such-header.h\"\n"),
        src(&dir, "broken.S", "#error deliberate\n"),
    ] {
        let (stdout, stderr, code) = run("cflow", &[&first, &good]);
        assert_ne!(code, 0, "the failing operand must still set the status");
        assert!(
            stdout.contains("main:") && stdout.contains("after.S "),
            "the good .S must still be analyzed after {:?} failed:\nout={:?}\nerr={:?}",
            first,
            stdout,
            stderr
        );
    }

    // And on its own it is still clean.
    let (_, _, code) = run("cflow", &[&good]);
    assert_eq!(code, 0);
}

/// An assembler diagnostic for a `.S` names the operand *and* its real line.
///
/// Preprocessing drops directive lines, so the temporary handed to `as` is
/// shorter than the operand. Rewriting the path without keeping the line
/// numbers true turns an obviously-suspect temp path into a confident wrong
/// location -- the worse of the two failures.
#[test]
fn cflow_capital_s_assembler_errors_carry_the_source_line() {
    let dir = TempDir::new().unwrap();
    // Three directive lines before the bad instruction on line 6. The mnemonic
    // is bare, with no operand: register syntax differs between x86-64 and
    // aarch64, and all this needs is something no assembler recognizes.
    let bad = src(
        &dir,
        "lines.S",
        "#define A 1\n#if A\n    .text\n#endif\n    .globl e\n    bogusmnemonic\n",
    );

    let (_, stderr, code) = run("cflow", &[&bad]);
    assert_ne!(code, 0, "a .S that will not assemble must fail");
    assert!(
        stderr.contains("lines.S:6:"),
        "diagnostic should name the operand's own line 6, got {:?}",
        stderr
    );
}

/// Diagnostics belong on stderr only; stdout carries the report.
/// POSIX STDERR: "used only for diagnostic messages" (all three utilities).
#[test]
fn tools_diagnostics_go_to_stderr() {
    let dir = TempDir::new().unwrap();
    let missing = dir.path().join("absent.c");
    let missing = missing.to_str().unwrap();

    for tool in ["cflow", "ctags", "cxref"] {
        let (stdout, stderr, _) = run(tool, &[missing]);
        assert!(
            !stdout.contains("absent.c"),
            "{}: diagnostic leaked to stdout: {:?}",
            tool,
            stdout
        );
        assert!(
            stderr.contains(tool),
            "{}: diagnostic should be prefixed with the utility name, got {:?}",
            tool,
            stderr
        );
    }
}

// ============================================================================
// Residual rows from the 2026-08-08 stale-box sweep
// ============================================================================

/// A locale whose collation differs from byte order, or `None` on a host that
/// has none installed.
fn collating_locale() -> Option<String> {
    plib::testing::locale_matching(&["en_US.UTF-8", "en_US.utf8", "en_GB.UTF-8"])
}

/// The identifiers a tool lists, in the order it listed them.
fn listed_names(bin: &str, args: &[&str], locale: &str) -> Vec<String> {
    let (stdout, _, _) = run_env(bin, args, &[("LC_ALL", locale)]);
    stdout
        .lines()
        .filter_map(|l| {
            let t = l.trim_start_matches(|c: char| c.is_ascii_digit() || c.is_whitespace());
            t.split(|c: char| c == ':' || c.is_whitespace())
                .next()
                .filter(|w| !w.is_empty())
                .map(String::from)
        })
        .collect()
}

/// `cflow` accepts a `.y` operand: it runs yacc and analyzes the generated C.
/// Object-file and `.l` operands were covered; `.y` never was.
///
/// Run against the `yacc` this workspace builds, reached by putting the build
/// directory first on `PATH` -- exactly what `cflow_processes_lex_input` does
/// for `lex`, and for a sharper reason. This used to inherit the ambient
/// `PATH` and take whatever `yacc` the host offered. On macOS that is an
/// Xcode shim which serves `lex`, `flex` and `bison` but refuses `yacc`
/// outright, so the test failed on a stock install against a generator that
/// was never the one under test.
///
/// The guard it replaced could not have caught that: `output().is_err()` is
/// true only when the binary cannot be *spawned*, and the shim spawns
/// perfectly well before failing.
#[test]
fn cflow_processes_yacc_input() {
    let bindir = std::path::Path::new(exe_for("cflow")).parent().unwrap();
    if !bindir.join("yacc").exists() {
        eprintln!("skipping cflow_processes_yacc_input: yacc was not built alongside cflow");
        return;
    }
    let env_path = path_with_bindir(bindir);
    let dir = TempDir::new().unwrap();
    let grammar = src(
        &dir,
        "g.y",
        "%{\n#include <stdio.h>\nint yylex(void);\nvoid yyerror(const char *);\n%}\n\
         %%\nunit: /* empty */ ;\n%%\n\
         int yylex(void) { return 0; }\nvoid yyerror(const char *s) { (void)s; }\n",
    );

    let (stdout, stderr, code) = run_env("cflow", &[&grammar], &[("PATH", &env_path)]);
    assert_eq!(code, 0, "cflow on a .y operand failed: {}", stderr);
    assert!(
        stdout.contains("yyparse") || stdout.contains("yylex"),
        "expected the generated parser's functions in the graph:\n{}",
        stdout
    );
    assert!(
        !stderr.contains("/tmp/"),
        "diagnostics must name the operand, not the generated file:\n{}",
        stderr
    );
}

/// The existing `LC_COLLATE` tests for `cflow -r` and `ctags -x` asserted only
/// the POSIX-locale order, which *is* byte order — so they passed against the
/// unfixed `BTreeMap` iteration and could not tell fixed from broken. These
/// compare two locales, which differ only if collation is really consulted.
#[test]
fn tools_collation_actually_depends_on_the_locale() {
    let Some(locale) = collating_locale() else {
        eprintln!("skipping tools_collation_actually_depends_on_the_locale: no suitable locale");
        return;
    };
    let dir = TempDir::new().unwrap();
    // Byte order puts Banana first (uppercase sorts low); a UTF-8 locale does not.
    let path = src(
        &dir,
        "coll.c",
        "int Banana(void){return 0;}\nint apple(void){return 0;}\nint cherry(void){return 0;}\n",
    );

    for (bin, args) in [
        ("ctags", vec!["-x", path.as_str()]),
        ("cflow", vec!["-r", path.as_str()]),
    ] {
        let posix = listed_names(bin, &args, "C");
        let other = listed_names(bin, &args, &locale);
        assert!(
            !posix.is_empty(),
            "{} produced no listing under LC_ALL=C",
            bin
        );
        assert_ne!(
            posix, other,
            "{} ordering did not change with LC_ALL={}, so LC_COLLATE is not consulted.\n\
             C: {:?}\n{}: {:?}",
            bin, locale, posix, locale, other
        );
    }
}

/// `ctags` with no `-f` writes a file named `tags`. Every other test passes
/// `-f`, so the default was never exercised.
#[test]
fn ctags_default_output_file_is_tags() {
    let dir = TempDir::new().unwrap();
    let path = src(&dir, "d.c", "int only_one(void){return 0;}\n");

    // Run with the scratch dir as cwd so the default lands there.
    let cwd = TempDir::new().unwrap();
    let out = Command::new(exe_for("ctags"))
        .arg(&path)
        .current_dir(cwd.path())
        .output()
        .expect("failed to run ctags");
    assert!(
        out.status.success(),
        "ctags failed: {}",
        String::from_utf8_lossy(&out.stderr)
    );

    let tags = cwd.path().join("tags");
    assert!(tags.exists(), "ctags wrote no 'tags' file");
    let body = fs::read_to_string(&tags).unwrap();
    assert!(
        body.contains("only_one"),
        "tags file lacks the tag:\n{}",
        body
    );
}

/// XCU 1.1.1.4: a file a utility creates gets `S_IRUSR|S_IWUSR|S_IRGRP|
/// S_IWGRP|S_IROTH|S_IWOTH` with the umask cleared. POSIX ctags states no
/// override, so a fresh tags file is `0o666 & ~umask` — not the `0o600` it
/// used to inherit from `write_atomic`'s temporary.
///
/// The umask is only *read* here, and nothing in this test binary sets one,
/// so no serialization is needed; `plib/tests/write_atomic_umask.rs` is where
/// the mask is varied.
#[test]
fn ctags_creates_the_tags_file_with_the_mandated_mode() {
    use std::os::unix::fs::PermissionsExt;

    let dir = TempDir::new().unwrap();
    let path = src(&dir, "m.c", "int moded(void){return 0;}\n");

    let cwd = TempDir::new().unwrap();
    let out = Command::new(exe_for("ctags"))
        .arg(&path)
        .current_dir(cwd.path())
        .output()
        .expect("failed to run ctags");
    assert!(out.status.success());

    // The reference is a file created the ordinary way: `File::create` opens
    // with mode 0o666 and lets the kernel apply the umask, which is exactly
    // what XCU 1.1.1.4 describes. Comparing against it keeps this test from
    // restating plib's own arithmetic, and needs no libc dependency here.
    let reference = cwd.path().join("reference");
    fs::File::create(&reference).unwrap();
    let want = fs::metadata(&reference).unwrap().permissions().mode() & 0o7777;

    let tags = cwd.path().join("tags");
    let got = fs::metadata(&tags).unwrap().permissions().mode() & 0o7777;
    assert_eq!(
        got, want,
        "tags file is {:04o}, an ordinarily-created file is {:04o}",
        got, want
    );
}

/// `/` and `\` inside a search pattern must be escaped, or the pattern ends
/// early and the editor jumps nowhere. The behavior was right; nothing pinned it.
#[test]
fn ctags_escapes_slash_in_patterns() {
    let dir = TempDir::new().unwrap();
    let path = src(&dir, "e.c", "int slashy(void) { return 1/2; } /* a/b */\n");
    let tags = dir.path().join("e.tags").to_str().unwrap().to_string();

    let (_, stderr, code) = run("ctags", &["-f", &tags, &path]);
    assert_eq!(code, 0, "{}", stderr);

    let body = fs::read_to_string(&tags).unwrap();
    let pattern = body.split('\t').nth(2).unwrap_or("").trim_end();
    assert!(
        pattern.contains("1\\/2"),
        "the '/' in the body must be escaped: {}",
        pattern
    );
    assert!(
        pattern.starts_with("/^") && pattern.ends_with("$/"),
        "pattern must keep its anchors: {}",
        pattern
    );
}

/// `ctags` reproduces the source bytes in a pattern, whatever the encoding.
/// `String::from_utf8_lossy` replaced each invalid byte with U+FFFD, so the
/// pattern no longer matched the line it pointed at.
#[test]
fn ctags_pattern_preserves_source_bytes() {
    let dir = TempDir::new().unwrap();
    let path = dir.path().join("b.c");
    // A lone 0xE9 — valid Latin-1, invalid UTF-8 — inside a string literal.
    let mut bytes = b"int greet(void) { return (int)\"caf".to_vec();
    bytes.push(0xE9);
    bytes.extend_from_slice(b"\"[0]; }\n");
    fs::write(&path, &bytes).unwrap();
    let tags = dir.path().join("b.tags").to_str().unwrap().to_string();

    let (_, stderr, code) = run("ctags", &["-f", &tags, path.to_str().unwrap()]);
    assert_eq!(code, 0, "{}", stderr);

    let body = fs::read(&tags).unwrap();
    assert!(
        body.contains(&0xE9),
        "the source byte 0xE9 did not survive into the tags file"
    );
    assert!(
        !body.windows(3).any(|w| w == [0xEF, 0xBF, 0xBD]),
        "the pattern contains U+FFFD, so it cannot match the source line"
    );
}

/// POSIX ctags, OUTPUT FILES: "the file shall be sorted by identifier". A plain
/// append sorted only within the block it added, leaving the file a run of
/// separately sorted blocks — which the binary search in vi/ex relies on not
/// happening.
#[test]
fn ctags_append_keeps_the_whole_file_sorted() {
    let dir = TempDir::new().unwrap();
    let a = src(
        &dir,
        "a1.c",
        "int mmm(void){return 0;}\nint zzz(void){return 0;}\n",
    );
    let b = src(
        &dir,
        "a2.c",
        "int aaa(void){return 0;}\nint nnn(void){return 0;}\n",
    );
    let tags = dir.path().join("ap.tags").to_str().unwrap().to_string();

    assert_eq!(run("ctags", &["-f", &tags, &a]).2, 0);
    assert_eq!(run("ctags", &["-a", "-f", &tags, &b]).2, 0);

    let body = fs::read_to_string(&tags).unwrap();
    let names: Vec<&str> = body.lines().filter_map(|l| l.split('\t').next()).collect();
    let mut sorted = names.clone();
    sorted.sort_unstable();
    assert_eq!(
        names, sorted,
        "the tags file is not globally sorted after -a: {:?}",
        names
    );

    // A first -a with no existing file must work.
    let fresh = dir.path().join("fresh.tags").to_str().unwrap().to_string();
    assert_eq!(run("ctags", &["-a", "-f", &fresh, &a]).2, 0);
    assert!(fs::metadata(&fresh).is_ok());

    // Re-appending the same input must not duplicate entries.
    let before = fs::read_to_string(&tags).unwrap().lines().count();
    assert_eq!(run("ctags", &["-a", "-f", &tags, &b]).2, 0);
    let after = fs::read_to_string(&tags).unwrap().lines().count();
    assert_eq!(before, after, "re-appending the same file duplicated tags");
}

/// A diagnostic naming a failed system call must read the way every other
/// utility on the system reads it: `No such file or directory`, not Rust's
/// `No such file or directory (os error 2)`.
///
/// The text now comes from `strerror`, so it is the *locale's* — which is the
/// `LC_MESSAGES` obligation that formatting Rust's `io::Error` can never meet,
/// its table being English whatever the locale says. All four binaries in this
/// crate leaked the parenthetical (audit #U7).
#[test]
fn tools_io_errors_carry_no_rust_os_error_suffix() {
    let dir = TempDir::new().unwrap();
    let missing = dir
        .path()
        .join("no_such_source.c")
        .to_string_lossy()
        .into_owned();
    let a_directory = dir.path().to_string_lossy().into_owned();

    for bin in ["cflow", "ctags", "cxref"] {
        for operand in [&missing, &a_directory] {
            let (_, stderr, _) = run(bin, &[operand]);
            assert!(
                !stderr.contains("os error"),
                "{} leaked Rust's os-error suffix on {}:\n{}",
                bin,
                operand,
                stderr
            );
        }
        // The missing-file case must still say *something*, or the assertion
        // above would pass against a utility that had gone silent.
        let (_, stderr, code) = run(bin, &[&missing]);
        assert_ne!(code, 0, "{} must fail on a missing operand", bin);
        assert!(
            stderr.contains("No such file"),
            "{} lost the strerror text entirely:\n{}",
            bin,
            stderr
        );
    }

    let out = Command::new(env!("CARGO_BIN_EXE_c17"))
        .arg(&missing)
        .output()
        .expect("failed to run c17");
    let stderr = String::from_utf8_lossy(&out.stderr);
    assert!(!out.status.success(), "c17 must fail on a missing operand");
    assert!(
        !stderr.contains("os error"),
        "c17 leaked Rust's os-error suffix:\n{}",
        stderr
    );
    assert!(
        stderr.contains("No such file"),
        "c17 lost the strerror text entirely:\n{}",
        stderr
    );
}

/// #R12: a `.i` operand must be attributed to the file its line markers name.
///
/// `cxref foo.i` reported every symbol against `foo.i`, though the markers say
/// the definitions are in `foo.c` -- and since the line numbers already came
/// from the markers, the two halves of one location disagreed. This is the
/// defect `cflow` closed under #F10; cxref's own page defines its operand only
/// as "a pathname of a C-language source file", so there is no `.i` form to
/// conform to, but naming a file the reader cannot open is still wrong.
#[test]
fn cxref_preprocessed_operand_names_the_original_file() {
    let dir = TempDir::new().unwrap();
    let c = src(
        &dir,
        "orig.c",
        "#define LIMIT 10\nint counter;\nint total(int n) { return n + counter; }\n",
    );
    let i = dir.path().join("orig.i");

    let (_, stderr, code) = run("c17", &["-E", &c, "-o", i.to_str().unwrap()]);
    assert_eq!(code, 0, "preprocessing failed: {}", stderr);

    // No `-s`: that flag suppresses the filename column, which is the very
    // thing under test here.
    //
    // `-w` is not decoration. The file column is truncated to fit the output
    // width, which defaults to 80, and a temp path is long enough to lose the
    // basename: on macOS `TempDir` lives under
    // `/var/folders/<hash>/T/`, so the column came back as `.../T/.tmpRDDKxI/o`
    // and the assertion below failed on CI while passing on Linux, where the
    // path is `/tmp/...`. The truncation is correct behaviour; the test was
    // simply reading a column it had not left room for.
    let wide = ["-w", "200"];
    let (from_c, _, _) = run("cxref", &[wide[0], wide[1], &c]);
    let (from_i, e, code) = run("cxref", &[wide[0], wide[1], i.to_str().unwrap()]);
    assert_eq!(code, 0, "{}", e);

    let row_i = cxref_rows(&from_i, "counter").join(" ");
    assert!(
        row_i.contains("orig.c"),
        "the .i must be attributed to orig.c, got: {:?}",
        row_i
    );
    assert!(
        !row_i.split_whitespace().any(|w| w == "orig.i"),
        "orig.i must not appear in the file column: {:?}",
        row_i
    );

    // File *and* line agree with what the .c itself produces -- the halves
    // disagreeing is what made this visible in the first place.
    assert_eq!(
        cxref_rows(&from_c, "counter").join(" "),
        row_i,
        "the .i and the .c should produce the same row"
    );
}

/// `-E` must keep each token on the source line it came from.
///
/// Directives and blank lines yield no tokens, so the writer closed up the
/// gaps they left and every line after the first `#define` was reported
/// several too low. The markers are the only record of provenance, so this
/// corrupted anything downstream: `c17 -E x.c -o x.i && c17 -c x.i` blamed the
/// wrong line of x.c. c17 read *gcc's* `.i` correctly throughout, which is
/// what identified the producer rather than the consumer as the culprit.
#[test]
fn preprocessed_output_preserves_source_line_numbers() {
    let dir = TempDir::new().unwrap();

    // Each case puts the error on a known line, behind a different kind of gap.
    for (name, body, want_line) in [
        (
            "one_define.c",
            "#define A 1\nint f(void){return zz;}\n",
            2u32,
        ),
        (
            "three_defines.c",
            "#define A 1\n#define B 2\n#define C 3\nint f(void){return zz;}\n",
            4,
        ),
        ("blank_lines.c", "int a;\n\n\nint f(void){return zz;}\n", 4),
        (
            "dead_if.c",
            "#if 0\nint dead;\nint gone;\n#endif\nint f(void){return zz;}\n",
            5,
        ),
        // Past the blank-run threshold the writer must emit a fresh marker
        // instead, which is the branch a short case never reaches.
        (
            "big_gap.c",
            "#define A 1\n#define B 2\n#define C 3\n#define D 4\n#define E 5\n\
             #define F 6\n#define G 7\n#define H 8\n#define I 9\n#define J 10\n\
             int f(void){return zz;}\n",
            11,
        ),
    ] {
        let c = src(&dir, name, body);
        let i = dir.path().join(format!("{name}.i"));

        // The line the compiler reports straight from the source.
        let (_, direct, _) = run("c17", &["-c", &c, "-o", "/dev/null"]);
        assert!(
            direct.contains(&format!(":{want_line}:")),
            "{name}: direct diagnostic should name line {want_line}, got: {direct}"
        );

        let (_, e, code) = run("c17", &["-E", &c, "-o", i.to_str().unwrap()]);
        assert_eq!(code, 0, "{name}: -E failed: {e}");

        // ...must survive the round trip through -E.
        let (_, via, _) = run("c17", &["-c", i.to_str().unwrap(), "-o", "/dev/null"]);
        assert!(
            via.contains(&format!(":{want_line}:")),
            "{name}: after -E the diagnostic should still name line {want_line}, got: {via}"
        );
    }
}

/// `cflow` and `cxref` must walk through GNU `a ?: b`.
///
/// The node has no middle operand, so a walker written for the three-operand
/// form skips it silently rather than failing to compile — the `_` arm swallows
/// it. A call in either half would then be absent from the graph.
#[test]
fn tools_see_through_an_omitted_middle_operand() {
    let dir = TempDir::new().unwrap();
    let f = src(
        &dir,
        "elv.c",
        "int fallback(void);\nint primary(void);\n\
         int chooser(void) { return primary() ?: fallback(); }\n\
         int main(void) { return chooser(); }\n",
    );

    let (flow, stderr, code) = run("cflow", &[&f]);
    assert_eq!(code, 0, "{}", stderr);
    for callee in ["primary", "fallback"] {
        assert!(
            flow.contains(callee),
            "cflow should reach {callee} through `?:`: {flow:?}"
        );
    }

    let (xref, stderr, code) = run("cxref", &["-s", &f]);
    assert_eq!(code, 0, "{}", stderr);
    for name in ["primary", "fallback"] {
        assert!(
            !cxref_rows(&xref, name).is_empty(),
            "cxref should list {name} referenced through `?:`: {xref:?}"
        );
    }
}

/// `cflow` and `cxref` must walk every expression node exhaustively, including
/// statement expressions `({ ... })`, FP test builtins (`__builtin_isnan`),
/// and data references inside builtins (DRIVER-7).
#[test]
fn tools_walk_stmt_expr_and_builtins_exhaustively() {
    let dir = TempDir::new().unwrap();
    let f = src(
        &dir,
        "walk_all.c",
        "int helper_g(void);\n\
         double helper_h(void);\n\
         unsigned global_v;\n\
         int caller_f(void) {\n\
             return ({ int t = helper_g(); t; }) + __builtin_isnan(helper_h())\n\
                  + (int)__builtin_bswap32(global_v);\n\
         }\n\
         int main(void) { return caller_f(); }\n",
    );

    let (flow, stderr, code) = run("cflow", &["-i", "x", &f]);
    assert_eq!(code, 0, "{}", stderr);
    for sym in ["helper_g", "helper_h", "global_v"] {
        assert!(
            flow.contains(sym),
            "cflow should reach {sym} through StmtExpr/builtins: {flow:?}"
        );
    }

    let (xref, stderr, code) = run("cxref", &["-s", &f]);
    assert_eq!(code, 0, "{}", stderr);
    for sym in ["helper_g", "helper_h", "global_v"] {
        assert!(
            !cxref_rows(&xref, sym).is_empty(),
            "cxref should list {sym} referenced through StmtExpr/builtins: {xref:?}"
        );
    }
}
