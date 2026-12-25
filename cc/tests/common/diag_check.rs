//
// Copyright (c) 2026 Jeff Garzik
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//
// DejaGnu-style inline diagnostic verifier (TEST-11).
//
// Annotate C source lines with:
//   /* error: "substring" */          - expect an error on this line
//   /* warning: "substring" */        - expect a warning on this line
//   /* error-1: "substring" */        - expect an error 1 line above
//   /* error+1: "substring" */        - expect an error 1 line below
//   /* warning-1: "substring" */      - expect a warning 1 line above
//   /* warning+1: "substring" */      - expect a warning 1 line below
//   /* expected-no-diagnostics */     - assert zero errors and zero warnings
//
// Every expected diagnostic must match a distinct emitted diagnostic at that
// exact line and severity, AND any unannotated error or warning fails the test
// (completeness check).
//

use std::path::Path;

use posixutils_cc::test_compile::compile;

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum DiagKind {
    Error,
    Warning,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct ExpectedDiag {
    pub line: usize,
    pub kind: DiagKind,
    pub needle: String,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct EmittedDiag {
    pub line: usize,
    pub col: Option<usize>,
    pub kind: DiagKind,
    pub message: String,
}

/// Parse all `/* error[±N]: "..." */` and `/* warning[±N]: "..." */`
/// annotations in `src`.
pub fn parse_expected_diags(src: &str) -> Vec<ExpectedDiag> {
    let mut out = Vec::new();
    for (idx, line_text) in src.lines().enumerate() {
        let line_no = idx + 1;
        let mut rest = line_text;
        while let Some(open) = rest.find("/*") {
            let after_open = &rest[open + 2..];
            let Some(close) = after_open.find("*/") else {
                break;
            };
            let body = after_open[..close].trim();
            rest = &after_open[close + 2..];
            if let Some(exp) = parse_annotation(body, line_no) {
                out.push(exp);
            }
        }
    }
    out
}

fn parse_annotation(body: &str, line_no: usize) -> Option<ExpectedDiag> {
    let (kind, after_kind) = if let Some(r) = body.strip_prefix("error") {
        (DiagKind::Error, r)
    } else {
        let r = body.strip_prefix("warning")?;
        (DiagKind::Warning, r)
    };

    let (offset, after_off) = if let Some(r) = after_kind.strip_prefix('+') {
        let (num, tail) = r.split_once(':')?;
        (num.trim().parse::<isize>().ok()?, tail)
    } else if let Some(r) = after_kind.strip_prefix('-') {
        let (num, tail) = r.split_once(':')?;
        (-num.trim().parse::<isize>().ok()?, tail)
    } else {
        (0, after_kind.strip_prefix(':')?)
    };

    let quoted = after_off.trim();
    let needle = quoted.strip_prefix('"')?.strip_suffix('"')?.to_string();
    let target_line = usize::try_from(line_no as isize + offset)
        .unwrap_or_else(|_| panic!("annotation line offset out of range at line {line_no}"));
    Some(ExpectedDiag {
        line: target_line,
        kind,
        needle,
    })
}

/// Parse emitted `c17` diagnostic lines for `<name>.c` into structured records.
pub fn parse_emitted_diags(name: &str, stderr: &str) -> Vec<EmittedDiag> {
    let prefix = format!("{name}.c:");
    let mut out = Vec::new();
    for line in stderr.lines() {
        let Some(rest) = line.strip_prefix(&prefix) else {
            continue;
        };
        let Some((line_str, rest)) = rest.split_once(':') else {
            continue;
        };
        let Ok(line_no) = line_str.parse::<usize>() else {
            continue;
        };
        let (col, after_loc) = match rest.split_once(':') {
            Some((c, r)) if !c.is_empty() && c.bytes().all(|b| b.is_ascii_digit()) => {
                (c.parse::<usize>().ok(), r)
            }
            _ => (None, rest),
        };
        let after_loc = after_loc.trim_start();
        let (kind, msg) = if let Some(m) = after_loc.strip_prefix("error: ") {
            (DiagKind::Error, m)
        } else if let Some(m) = after_loc.strip_prefix("warning: ") {
            (DiagKind::Warning, m)
        } else {
            // `note:` lines and other non-primary lines are ignored.
            continue;
        };
        out.push(EmittedDiag {
            line: line_no,
            col,
            kind,
            message: msg.to_string(),
        });
    }
    out
}

/// Compile `src` in-process with `flags` and verify every inline diagnostic
/// annotation matches exactly (line, severity, substring) with zero unexpected
/// extra errors or warnings.
#[track_caller]
pub fn check_diag(name: &str, src: &str, flags: &[&str]) {
    let expected = parse_expected_diags(src);
    let expect_errors = expected.iter().any(|e| e.kind == DiagKind::Error);
    let expect_clean = src.contains("expected-no-diagnostics");
    assert!(
        !(expect_clean && !expected.is_empty()),
        "'{name}' mixes expected-no-diagnostics with error/warning annotations"
    );

    let compiled = compile(name, src, flags);
    if expect_errors {
        assert!(
            !compiled.success,
            "'{name}' expected error diagnostic(s) but compiled cleanly.\nstderr:\n{}",
            compiled.stderr
        );
    } else {
        assert!(
            compiled.success,
            "'{name}' expected to compile (no error annotations), but failed.\nstderr:\n{}",
            compiled.stderr
        );
    }

    let emitted = parse_emitted_diags(name, &compiled.stderr);
    let mut matched = vec![false; emitted.len()];

    for exp in &expected {
        let pos = emitted.iter().enumerate().position(|(i, em)| {
            !matched[i]
                && em.line == exp.line
                && em.kind == exp.kind
                && em.message.contains(&exp.needle)
        });
        match pos {
            Some(i) => matched[i] = true,
            None => panic!(
                "'{name}': missing expected {:?} on line {} containing {:?}.\nEmitted:\n{:#?}\nRaw stderr:\n{}",
                exp.kind, exp.line, exp.needle, emitted, compiled.stderr
            ),
        }
    }

    let unexpected: Vec<&EmittedDiag> = emitted
        .iter()
        .enumerate()
        .filter(|(i, _)| !matched[*i])
        .map(|(_, d)| d)
        .collect();
    assert!(
        unexpected.is_empty(),
        "'{name}': unexpected extra diagnostic(s):\n{unexpected:#?}\nRaw stderr:\n{}",
        compiled.stderr
    );
}

/// Run [`check_diag`] on an on-disk `.c` fixture file.
#[track_caller]
pub fn check_diag_file(path: &Path, flags: &[&str]) {
    let name = path
        .file_stem()
        .and_then(|s| s.to_str())
        .unwrap_or("fixture");
    let src = std::fs::read_to_string(path)
        .unwrap_or_else(|e| panic!("failed to read fixture {}: {e}", path.display()));
    check_diag(name, &src, flags);
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn diag_check_exact_line_and_completeness() {
        check_diag(
            "diag_check_ok",
            "int f(void) {\n\
                 return undeclared; /* error: \"undeclared\" */\n\
             }\n",
            &[],
        );
        check_diag(
            "diag_check_warn",
            "int f(void) {\n\
                 int a[2] = {1, 2, 3}; /* warning: \"excess\" */\n\
                 return a[0];\n\
             }\n",
            &[],
        );
        check_diag(
            "diag_check_clean",
            "/* expected-no-diagnostics */\nint f(int x) { return x + 1; }\n",
            &[],
        );
    }

    #[test]
    #[should_panic(expected = "unexpected extra diagnostic")]
    fn diag_check_rejects_unannotated_diagnostic() {
        check_diag(
            "diag_check_extra",
            "/* expected-no-diagnostics */\nint f(void) { int a[2] = {1, 2, 3}; return a[0]; }\n",
            &[],
        );
    }

    #[test]
    #[should_panic(expected = "missing expected Error on line 1")]
    fn diag_check_rejects_wrong_line() {
        check_diag(
            "diag_check_wrong_line",
            "int f(void) { /* error: \"undeclared\" */\n\
                 return undeclared;\n\
             }\n",
            &[],
        );
    }
}
