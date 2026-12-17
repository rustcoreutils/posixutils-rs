//
// Copyright (c) 2025-2026 Jeff Garzik
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//

use super::common::run_test_with_checker;
use plib::testing::TestPlan;
use plib::tmp::TempDir;
use std::process::Output;

fn create_sccs_file(tmp: &TempDir, name: &str, content: &str) -> std::path::PathBuf {
    let sfile = tmp.path().join(format!("s.{}", name));

    run_test_with_checker(
        TestPlan {
            cmd: String::from("admin"),
            args: vec![sfile.to_string_lossy().into(), "-i".into()],
            stdin_data: String::from(content),
            expected_out: String::new(),
            expected_err: String::new(),
            expected_exit_code: 0,
        },
        |_plan: &TestPlan, output: &Output| {
            assert!(output.status.success(), "admin should succeed");
        },
    );

    sfile
}

#[test]
fn prs_default_output() {
    let tmp = TempDir::new().unwrap();
    let sfile = create_sccs_file(&tmp, "test", "content\n");

    run_test_with_checker(
        TestPlan {
            cmd: String::from("prs"),
            args: vec![sfile.to_string_lossy().into()],
            stdin_data: String::new(),
            expected_out: String::new(),
            expected_err: String::new(),
            expected_exit_code: 0,
        },
        |_plan: &TestPlan, output: &Output| {
            assert!(output.status.success(), "prs should succeed");
            let stdout = String::from_utf8_lossy(&output.stdout);
            // Should contain filename, delta info, MRs, COMMENTS
            assert!(stdout.contains("s.test"), "should show filename");
            assert!(stdout.contains("D 1.1"), "should show delta type and SID");
            assert!(stdout.contains("MRs:"), "should show MRs label");
            assert!(stdout.contains("COMMENTS:"), "should show COMMENTS label");
        },
    );
}

#[test]
fn prs_dataspec() {
    let tmp = TempDir::new().unwrap();
    let sfile = create_sccs_file(&tmp, "test", "content\n");

    run_test_with_checker(
        TestPlan {
            cmd: String::from("prs"),
            args: vec!["-d:I:".into(), sfile.to_string_lossy().into()],
            stdin_data: String::new(),
            expected_out: String::from("1.1"),
            expected_err: String::new(),
            expected_exit_code: 0,
        },
        |_plan: &TestPlan, output: &Output| {
            assert!(output.status.success(), "prs should succeed");
            let stdout = String::from_utf8_lossy(&output.stdout);
            assert!(stdout.trim() == "1.1", "should show SID");
        },
    );
}

#[test]
fn prs_delta_type() {
    let tmp = TempDir::new().unwrap();
    let sfile = create_sccs_file(&tmp, "test", "content\n");

    run_test_with_checker(
        TestPlan {
            cmd: String::from("prs"),
            args: vec!["-d:DT:".into(), sfile.to_string_lossy().into()],
            stdin_data: String::new(),
            expected_out: String::from("D"),
            expected_err: String::new(),
            expected_exit_code: 0,
        },
        |_plan: &TestPlan, output: &Output| {
            assert!(output.status.success(), "prs should succeed");
            let stdout = String::from_utf8_lossy(&output.stdout);
            assert!(stdout.trim() == "D", "delta type should be D");
        },
    );
}

#[test]
fn prs_line_counts() {
    let tmp = TempDir::new().unwrap();
    let sfile = create_sccs_file(&tmp, "test", "line1\nline2\nline3\n");

    run_test_with_checker(
        TestPlan {
            cmd: String::from("prs"),
            args: vec!["-d:Li:/:Ld:/:Lu:".into(), sfile.to_string_lossy().into()],
            stdin_data: String::new(),
            expected_out: String::new(),
            expected_err: String::new(),
            expected_exit_code: 0,
        },
        |_plan: &TestPlan, output: &Output| {
            assert!(output.status.success(), "prs should succeed");
            let stdout = String::from_utf8_lossy(&output.stdout);
            // First delta has 3 lines inserted, 0 deleted, 0 unchanged
            assert!(
                stdout.contains("3/0/0") || stdout.contains("00003/00000/00000"),
                "should show line counts"
            );
        },
    );
}

#[test]
fn prs_specific_sid() {
    let tmp = TempDir::new().unwrap();
    let sfile = create_sccs_file(&tmp, "test", "content\n");

    run_test_with_checker(
        TestPlan {
            cmd: String::from("prs"),
            args: vec![
                "-r1.1".into(),
                "-d:I:".into(),
                sfile.to_string_lossy().into(),
            ],
            stdin_data: String::new(),
            expected_out: String::from("1.1"),
            expected_err: String::new(),
            expected_exit_code: 0,
        },
        |_plan: &TestPlan, output: &Output| {
            assert!(output.status.success(), "prs should succeed");
        },
    );
}

/// Build a multi-delta s-file: initial admin -i, then one get -e + delta.
fn create_multi_delta_file(tmp: &TempDir) -> std::path::PathBuf {
    let sfile = tmp.path().join("s.multi");

    run_test_with_checker(
        TestPlan {
            cmd: String::from("admin"),
            args: vec![
                sfile.to_string_lossy().into(),
                "-i".into(),
                "-yinitial".into(),
            ],
            stdin_data: String::from("a\nb\nc\n"),
            expected_out: String::new(),
            expected_err: String::new(),
            expected_exit_code: 0,
        },
        |_p: &TestPlan, o: &Output| assert!(o.status.success()),
    );

    let gfile = tmp.path().join("multi");
    run_test_with_checker(
        TestPlan {
            cmd: String::from("get"),
            args: vec!["-e".into(), sfile.to_string_lossy().into()],
            stdin_data: String::new(),
            expected_out: String::new(),
            expected_err: String::new(),
            expected_exit_code: 0,
        },
        |_p: &TestPlan, o: &Output| assert!(o.status.success()),
    );
    std::fs::write(&gfile, "a\nb\nc\nd\n").unwrap();
    run_test_with_checker(
        TestPlan {
            cmd: String::from("delta"),
            args: vec!["-ysecond".into(), sfile.to_string_lossy().into()],
            stdin_data: String::new(),
            expected_out: String::new(),
            expected_err: String::new(),
            expected_exit_code: 0,
        },
        |_p: &TestPlan, o: &Output| assert!(o.status.success()),
    );

    sfile
}

/// #P1: each delta's :I: must be on its own line; output ends with a newline.
#[test]
fn prs_trailing_newline_per_delta() {
    let tmp = TempDir::new().unwrap();
    let sfile = create_multi_delta_file(&tmp);

    run_test_with_checker(
        TestPlan {
            cmd: String::from("prs"),
            args: vec![
                "-e".into(),
                "-r".into(),
                "-d:I:".into(),
                sfile.to_string_lossy().into(),
            ],
            stdin_data: String::new(),
            expected_out: String::new(),
            expected_err: String::new(),
            expected_exit_code: 0,
        },
        |_p: &TestPlan, o: &Output| {
            assert!(o.status.success());
            let stdout = String::from_utf8_lossy(&o.stdout);
            assert_eq!(stdout, "1.2\n1.1\n", "each SID newline-terminated");
        },
    );
}

/// #P2: bare -r selects the most recent delta (trunk head).
#[test]
fn prs_r_optional_argument() {
    let tmp = TempDir::new().unwrap();
    let sfile = create_multi_delta_file(&tmp);

    run_test_with_checker(
        TestPlan {
            cmd: String::from("prs"),
            args: vec!["-r".into(), "-d:I:".into(), sfile.to_string_lossy().into()],
            stdin_data: String::new(),
            expected_out: String::new(),
            expected_err: String::new(),
            expected_exit_code: 0,
        },
        |_p: &TestPlan, o: &Output| {
            assert!(o.status.success());
            let stdout = String::from_utf8_lossy(&o.stdout);
            assert_eq!(stdout, "1.2\n", "bare -r selects trunk head");
        },
    );
}

/// #P4: :GB: reconstructs the gotten body of the latest delta.
#[test]
fn prs_gotten_body() {
    let tmp = TempDir::new().unwrap();
    let sfile = create_multi_delta_file(&tmp);

    run_test_with_checker(
        TestPlan {
            cmd: String::from("prs"),
            args: vec!["-d:GB:".into(), sfile.to_string_lossy().into()],
            stdin_data: String::new(),
            expected_out: String::new(),
            expected_err: String::new(),
            expected_exit_code: 0,
        },
        |_p: &TestPlan, o: &Output| {
            assert!(o.status.success());
            let stdout = String::from_utf8_lossy(&o.stdout);
            assert_eq!(stdout, "a\nb\nc\nd\n\n", "latest body, M-format");
        },
    );
}

/// #P7: "::" prints verbatim; only recognized keywords are substituted.
#[test]
fn prs_literal_double_colon() {
    let tmp = TempDir::new().unwrap();
    let sfile = create_sccs_file(&tmp, "test", "content\n");

    run_test_with_checker(
        TestPlan {
            cmd: String::from("prs"),
            args: vec!["-da::b".into(), sfile.to_string_lossy().into()],
            stdin_data: String::new(),
            expected_out: String::new(),
            expected_err: String::new(),
            expected_exit_code: 0,
        },
        |_p: &TestPlan, o: &Output| {
            assert!(o.status.success());
            let stdout = String::from_utf8_lossy(&o.stdout);
            assert_eq!(stdout, "a::b\n", "double colon is literal");
        },
    );
}

/// #P6: unset boundary/locked keywords print "none".
#[test]
fn prs_unset_keywords_none() {
    let tmp = TempDir::new().unwrap();
    let sfile = create_sccs_file(&tmp, "test", "content\n");

    for kw in ["LK", "FB", "CB", "Ds"] {
        run_test_with_checker(
            TestPlan {
                cmd: String::from("prs"),
                args: vec![format!("-d:{}:", kw), sfile.to_string_lossy().into()],
                stdin_data: String::new(),
                expected_out: String::new(),
                expected_err: String::new(),
                expected_exit_code: 0,
            },
            |_p: &TestPlan, o: &Output| {
                assert!(o.status.success());
                let stdout = String::from_utf8_lossy(&o.stdout);
                assert_eq!(stdout, "none\n", "unset keyword prints none");
            },
        );
    }
}

#[test]
fn prs_filename() {
    let tmp = TempDir::new().unwrap();
    let sfile = create_sccs_file(&tmp, "test", "content\n");

    run_test_with_checker(
        TestPlan {
            cmd: String::from("prs"),
            args: vec!["-d:F:".into(), sfile.to_string_lossy().into()],
            stdin_data: String::new(),
            expected_out: String::new(),
            expected_err: String::new(),
            expected_exit_code: 0,
        },
        |_plan: &TestPlan, output: &Output| {
            assert!(output.status.success(), "prs should succeed");
            let stdout = String::from_utf8_lossy(&output.stdout);
            assert!(stdout.contains("s.test"), "should show filename");
        },
    );
}

use super::common::run_in;

/// Build an s-file with `n` deltas in `dir`, returning its path.
fn prs_multi_delta(dir: &std::path::Path, name: &str, n: usize) -> std::path::PathBuf {
    let sname = format!("s.{name}");
    let out = run_in("admin", &["-i", &sname], dir, "v1\n");
    assert!(
        out.status.success(),
        "admin failed: {}",
        String::from_utf8_lossy(&out.stderr)
    );
    for i in 2..=n {
        let out = run_in("get", &["-e", &sname], dir, "");
        assert!(out.status.success(), "get -e failed");
        std::fs::write(dir.join(name), format!("v{i}\n")).unwrap();
        let out = run_in("delta", &["-ynext", &sname], dir, "");
        assert!(
            out.status.success(),
            "delta failed: {}",
            String::from_utf8_lossy(&out.stderr)
        );
    }
    dir.join(sname)
}

/// #P1: with `-e` each delta's data specification is terminated by a newline,
/// so the output of `-d:I:` over three deltas is exactly three lines. The
/// default fixture elsewhere is single-delta, which cannot show this.
#[test]
fn prs_emits_one_newline_terminated_record_per_delta() {
    let tmp = TempDir::new().unwrap();
    prs_multi_delta(tmp.path(), "chain", 3);

    let out = run_in("prs", &["-e", "-d:I:", "s.chain"], tmp.path(), "");
    assert!(out.status.success());
    assert_eq!(
        String::from_utf8_lossy(&out.stdout),
        "1.3\n1.2\n1.1\n",
        "one newline-terminated record per delta, newest first"
    );

    // Without -e only the single default (most recent) delta is reported.
    let out = run_in("prs", &["-d:I:", "s.chain"], tmp.path(), "");
    assert_eq!(String::from_utf8_lossy(&out.stdout), "1.3\n");
}

/// `-e` selects the given delta "and earlier", `-l` the given delta "and
/// later" — the pair only distinguishable on a multi-delta file.
#[test]
fn prs_earlier_and_later_selectors() {
    let tmp = TempDir::new().unwrap();
    prs_multi_delta(tmp.path(), "sel", 3);

    let out = run_in("prs", &["-e", "-r1.2", "-d:I:", "s.sel"], tmp.path(), "");
    assert_eq!(
        String::from_utf8_lossy(&out.stdout),
        "1.2\n1.1\n",
        "-e must report the named delta and earlier ones"
    );

    let out = run_in("prs", &["-l", "-r1.2", "-d:I:", "s.sel"], tmp.path(), "");
    assert_eq!(
        String::from_utf8_lossy(&out.stdout),
        "1.3\n1.2\n",
        "-l must report the named delta and later ones"
    );
}

/// #P2: `-r` with no SID defaults to the most recently created delta and
/// prints the default report format.
#[test]
fn prs_r_without_a_sid_uses_the_most_recent_delta() {
    let tmp = TempDir::new().unwrap();
    prs_multi_delta(tmp.path(), "nosid", 3);

    let out = run_in("prs", &["-r", "s.nosid"], tmp.path(), "");
    assert!(
        out.status.success(),
        "prs -r with no SID failed: {}",
        String::from_utf8_lossy(&out.stderr)
    );
    let stdout = String::from_utf8_lossy(&out.stdout);
    assert!(
        stdout.contains("1.3"),
        "the default is the newest delta: {stdout:?}"
    );
    assert!(
        stdout.contains("MRs:") && stdout.contains("COMMENTS:"),
        "the default report format is used: {stdout:?}"
    );
}

/// `-a` includes deltas that `rmdel` marked removed; without it they are
/// omitted.
#[test]
fn prs_a_includes_removed_deltas() {
    let tmp = TempDir::new().unwrap();
    prs_multi_delta(tmp.path(), "rem", 3);

    let out = run_in("rmdel", &["-r", "1.3", "s.rem"], tmp.path(), "");
    assert!(out.status.success(), "rmdel failed");

    let out = run_in("prs", &["-e", "-d:I:", "s.rem"], tmp.path(), "");
    assert_eq!(
        String::from_utf8_lossy(&out.stdout),
        "1.2\n1.1\n",
        "a removed delta is omitted by default"
    );

    let out = run_in("prs", &["-e", "-a", "-d:I:", "s.rem"], tmp.path(), "");
    assert_eq!(
        String::from_utf8_lossy(&out.stdout),
        "1.3\n1.2\n1.1\n",
        "-a must include the removed delta"
    );
}

/// Line statistics are zero-padded to five digits, and `:DL:` is the
/// slash-joined triple of them.
#[test]
fn prs_line_statistics_are_five_digit_padded() {
    let tmp = TempDir::new().unwrap();
    prs_multi_delta(tmp.path(), "stats", 2);

    for kw in [":Li:", ":Ld:", ":Lu:"] {
        let out = run_in("prs", &["-d", kw, "s.stats"], tmp.path(), "");
        let value = String::from_utf8_lossy(&out.stdout).trim_end().to_string();
        assert_eq!(value.len(), 5, "{kw} must be five digits, got {value:?}");
        assert!(
            value.chars().all(|c| c.is_ascii_digit()),
            "{kw} must be numeric, got {value:?}"
        );
    }

    let out = run_in("prs", &["-d", ":DL:", "s.stats"], tmp.path(), "");
    let dl = String::from_utf8_lossy(&out.stdout).trim_end().to_string();
    let parts: Vec<&str> = dl.split('/').collect();
    assert_eq!(parts.len(), 3, ":DL: is inserted/deleted/unchanged: {dl:?}");
    for p in parts {
        assert_eq!(p.len(), 5, ":DL: components are five digits: {dl:?}");
    }
}

/// The `what`-string keywords. `:A:` is `:Z::Y: :M: :I::Z:` (POSIX prs, Data
/// Keywords) and `:Z:` is the literal `@(#)`.
///
/// *Recorded divergence:* when the module-type flag is unset, CSSC 1.4.1
/// renders `:Y:` inside `:A:` as the literal `none` (`@(#)none p1 1.3@(#)`)
/// while we render it empty. The spec does not mandate a "none" spelling for
/// an unset keyword, and embedding the word into a what-string is the less
/// useful reading, so ours is kept. With the flag set the two agree exactly.
#[test]
fn prs_what_string_keywords() {
    let tmp = TempDir::new().unwrap();
    prs_multi_delta(tmp.path(), "wh", 2);

    let out = run_in("prs", &["-d", ":Z:", "s.wh"], tmp.path(), "");
    assert_eq!(String::from_utf8_lossy(&out.stdout), "@(#)\n");

    // With the module type flag set, :A: is fully determined.
    let out = run_in("admin", &["-fttextfile", "s.wh"], tmp.path(), "");
    assert!(out.status.success());

    let out = run_in("prs", &["-d", ":A:", "s.wh"], tmp.path(), "");
    assert_eq!(
        String::from_utf8_lossy(&out.stdout),
        "@(#)textfile wh 1.2@(#)\n",
        ":A: is :Z::Y: :M: :I::Z:"
    );

    let out = run_in("prs", &["-d", ":W:", "s.wh"], tmp.path(), "");
    assert_eq!(
        String::from_utf8_lossy(&out.stdout),
        "@(#)wh\t1.2\n",
        ":W: is :Z::M:\\t:I:"
    );
}

/// Multiple operands, a directory operand and a `-` stdin list all work, and a
/// missing operand is an error.
#[test]
fn prs_operand_forms_and_exit_status() {
    let tmp = TempDir::new().unwrap();
    prs_multi_delta(tmp.path(), "one", 1);
    prs_multi_delta(tmp.path(), "two", 1);

    let out = run_in("prs", &["-d:M:", "s.one", "s.two"], tmp.path(), "");
    assert!(out.status.success());
    let stdout = String::from_utf8_lossy(&out.stdout);
    assert!(stdout.contains("one") && stdout.contains("two"));

    // Directory operand.
    let dir = tmp.path().join("proj");
    std::fs::create_dir(&dir).unwrap();
    std::fs::copy(tmp.path().join("s.one"), dir.join("s.one")).unwrap();
    let out = run_in("prs", &["-d:M:", "proj"], tmp.path(), "");
    assert!(out.status.success());
    assert!(String::from_utf8_lossy(&out.stdout).contains("one"));

    // `-` reads the pathname list from stdin.
    let out = run_in("prs", &["-d:M:", "-"], tmp.path(), "s.two\n");
    assert!(out.status.success());
    assert!(String::from_utf8_lossy(&out.stdout).contains("two"));

    // A missing operand is an error.
    let out = run_in("prs", &["s.does-not-exist"], tmp.path(), "");
    assert_eq!(out.status.code(), Some(1));
    assert!(!out.stderr.is_empty(), "a diagnostic is required");
}

/// The `-c` cutoff applies whether or not `-e`/`-l` is given: "No changes
/// (deltas) to the SCCS file that were created after the specified cutoff
/// date-time shall be included in the output" (OPTIONS, -c) is unconditional,
/// and the SYNOPSIS makes `[-e|-l]` optional in the `-c` form.
///
/// Uses the checked-in fixture, whose deltas are pinned at 25/12/12 22:24:47
/// (1.1), 22:24:57 (1.2) and 22:25:05 (1.3), so the expectations do not depend
/// on when the suite runs.
#[test]
fn prs_cutoff_applies_without_e_or_l() {
    let tmp = TempDir::new().unwrap();
    let sfile = tmp.path().join("s.multi");
    std::fs::copy(
        std::path::PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("tests/fixtures/s.multi"),
        &sfile,
    )
    .unwrap();

    let sids = |args: &[&str]| -> String {
        let out = run_in("prs", args, tmp.path(), "");
        assert!(
            out.status.success(),
            "prs {args:?} failed: {}",
            String::from_utf8_lossy(&out.stderr)
        );
        String::from_utf8_lossy(&out.stdout).into_owned()
    };

    // Cutoff after the whole history: the newest delta is still reported.
    assert_eq!(sids(&["-c25", "-d:I:", "s.multi"]), "1.3\n");

    // Cutoff before the whole history: nothing survives it. Without the fix
    // this printed 1.3, because -c was parsed and then ignored.
    assert_eq!(
        sids(&["-c2412", "-d:I:", "s.multi"]),
        "",
        "a cutoff before every delta must exclude them all"
    );

    // -e and -l keep working, and agree on the same boundary.
    assert_eq!(
        sids(&["-e", "-c2512122224", "-d:I:", "s.multi"]),
        "1.2\n1.1\n",
        "-e takes everything up to and including the cutoff"
    );
    assert_eq!(
        sids(&["-l", "-c251212222500", "-d:I:", "s.multi"]),
        "1.3\n",
        "-l takes everything from the cutoff onward"
    );
}

/// The cutoff's year is always two digits with the [69,99]=19xx / [00,68]=20xx
/// pivot (POSIX prs, OPTIONS, -c). There is no 4-digit-year form to infer.
#[test]
fn prs_cutoff_year_is_always_two_digits() {
    let tmp = TempDir::new().unwrap();
    let sfile = tmp.path().join("s.multi");
    std::fs::copy(
        std::path::PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("tests/fixtures/s.multi"),
        &sfile,
    )
    .unwrap();

    let sids = |args: &[&str]| -> String {
        let out = run_in("prs", args, tmp.path(), "");
        String::from_utf8_lossy(&out.stdout).into_owned()
    };

    // "2512" is December 2025, not the year 2512. Reading it as a 4-digit year
    // put the cutoff five centuries out and let every delta through.
    assert_eq!(
        sids(&["-e", "-c2512", "-d:I:", "s.multi"]),
        "1.3\n1.2\n1.1\n",
        "2512 means December 2025, which is after the whole fixture"
    );
    assert_eq!(
        sids(&["-e", "-c2511", "-d:I:", "s.multi"]),
        "",
        "November 2025 precedes the fixture's deltas"
    );

    // 69-99 select the 20th century, so these precede everything.
    assert_eq!(sids(&["-e", "-c99", "-d:I:", "s.multi"]), "");
    assert_eq!(sids(&["-e", "-c69", "-d:I:", "s.multi"]), "");
}

/// An out-of-range cutoff component is rejected rather than ignored. Dropping
/// an unparseable `-c` would report every delta, which reads as a successful
/// query rather than a rejected one.
#[test]
fn prs_cutoff_invalid_field_rejected() {
    let tmp = TempDir::new().unwrap();
    std::fs::copy(
        std::path::PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("tests/fixtures/s.multi"),
        tmp.path().join("s.multi"),
    )
    .unwrap();

    for bad in ["-c251312", "-c25121225", "-c2512122260"] {
        let out = run_in("prs", &["-e", bad, "-d:I:", "s.multi"], tmp.path(), "");
        assert_eq!(
            out.status.code(),
            Some(1),
            "{bad} must be rejected, got stdout {:?}",
            String::from_utf8_lossy(&out.stdout)
        );
        assert!(out.stdout.is_empty(), "{bad} must not report deltas anyway");
        assert!(!out.stderr.is_empty(), "{bad} needs a diagnostic");
    }
}

/// The `l a` flag locks *every* release (POSIX admin, OPTIONS, -f l). Encoding
/// "all" as an empty release list made it indistinguishable from "no releases
/// locked", so `:LK:` reported `none` for the most restrictive setting a file
/// can carry — exactly inverted. CSSC prints `a` here.
#[test]
fn prs_lk_reports_a_when_all_releases_are_locked() {
    let tmp = TempDir::new().unwrap();
    let sfile = create_sccs_file(&tmp, "alllocked", "body\n");
    let sfile = sfile.to_string_lossy().to_string();

    let out = super::common::run_in("admin", &["-fla", &sfile], tmp.path(), "");
    assert!(out.status.success(), "admin -fla should succeed");

    let out = super::common::run_in("prs", &["-d:LK:", "-r", &sfile], tmp.path(), "");
    assert_eq!(
        String::from_utf8_lossy(&out.stdout).trim(),
        "a",
        "all-releases lock must render as 'a', not 'none'"
    );
}

/// An explicit release list still renders as that list, so the `All` variant
/// did not swallow the ordinary case.
#[test]
fn prs_lk_reports_the_release_list_when_some_are_locked() {
    let tmp = TempDir::new().unwrap();
    let sfile = create_sccs_file(&tmp, "onelocked", "body\n");
    let sfile = sfile.to_string_lossy().to_string();

    let out = super::common::run_in("admin", &["-fl1", &sfile], tmp.path(), "");
    assert!(out.status.success(), "admin -fl1 should succeed");

    let out = super::common::run_in("prs", &["-d:LK:", "-r", &sfile], tmp.path(), "");
    assert_eq!(String::from_utf8_lossy(&out.stdout).trim(), "1");
}

/// An s-file with no `l` flag at all reports `none`.
#[test]
fn prs_lk_reports_none_when_no_releases_are_locked() {
    let tmp = TempDir::new().unwrap();
    let sfile = create_sccs_file(&tmp, "unlocked", "body\n");
    let sfile = sfile.to_string_lossy().to_string();

    let out = super::common::run_in("prs", &["-d:LK:", "-r", &sfile], tmp.path(), "");
    assert_eq!(String::from_utf8_lossy(&out.stdout).trim(), "none");
}

// XBD 12.2, Guideline 7: an option-argument may begin with '-'. Each option
// below used to have the word after it refused as an unknown option.
#[test]
fn option_argument_may_begin_with_hyphen() {
    for opt in ["-c", "-d"] {
        plib::testing::assert_hyphen_option_argument("prs", &[opt, "-zq", "--help"]);
    }
}

/// `:GB:` is the gotten body: the delta's text as `get` retrieves it, its
/// identification keywords expanded, and written byte for byte even where it
/// is not UTF-8. Like every multi-line keyword ending the dataspec, it is
/// followed by a blank line. (CSSC prints the same.)
#[test]
fn prs_gotten_body_is_byte_exact() {
    let tmp = TempDir::new().unwrap();
    super::common::write_sfile(tmp.path(), "s.l1", super::common::LATIN1_SFILE);
    let out = run_in("prs", &["-d:GB:", "s.l1"], tmp.path(), "");
    assert!(out.status.success(), "{out:?}");
    assert_eq!(out.stdout, b"caf\xe9 1.1\nline2\n\n");
}

/// Keywords that print what the s-file stores print it byte for byte.
#[test]
fn prs_prints_stored_text_byte_exact() {
    let tmp = TempDir::new().unwrap();
    super::common::write_sfile(tmp.path(), "s.l1", super::common::LATIN1_SFILE);
    let out = run_in("prs", &["-d:C:|:Q:|:FD:", "s.l1"], tmp.path(), "");
    assert!(out.status.success(), "{out:?}");
    assert_eq!(out.stdout, b"caf\xe9 comment\n|caf\xe9|\xe9t\xe9\n\n");
}

/// `:Dt:` names the delta's author: the composite is built from the same
/// stored login `:P:` prints.
#[test]
fn prs_delta_table_line_names_the_author() {
    let tmp = TempDir::new().unwrap();
    super::common::write_sfile(tmp.path(), "s.l1", super::common::LATIN1_SFILE);
    let out = run_in("prs", &["-d:Dt:", "s.l1"], tmp.path(), "");
    assert_eq!(
        String::from_utf8_lossy(&out.stdout),
        "D 1.1 26/01/01 00:00:00 u 1 0\n"
    );
}

/// The releases of the `l` flag are stored separated by blanks by SCCS and
/// CSSC (`^Af l 3 4`) and by commas by us; both are read. Only commas
/// were, and a file with the other form could not be read by any utility:
/// one flag line took the whole file with it.
#[test]
fn the_l_flag_is_read_with_blanks_or_commas() {
    let tmp = TempDir::new().unwrap();
    for (name, flag) in [
        ("s.blank", "l 3 4"),
        ("s.comma", "l 3,4"),
        ("s.both", "l 3, 4"),
    ] {
        let content = String::from_utf8(super::common::THREE_DELTAS.to_vec())
            .unwrap()
            .replace("\x01U\n", &format!("\x01U\n\x01f {flag}\n"));
        super::common::write_sfile(
            tmp.path(),
            name,
            format!("{content}\x01I 1\none\n\x01E 1\n").as_bytes(),
        );
        let out = super::common::run_in("prs", &["-d:LK:", name], tmp.path(), "");
        assert!(out.status.success(), "{name}: {out:?}");
        assert_eq!(String::from_utf8_lossy(&out.stdout), "3,4\n", "{name}");
        let out = super::common::run_in("val", &[name], tmp.path(), "");
        assert_eq!(out.status.code(), Some(0), "{name}: {out:?}");
    }
}

/// Deltas in order of creation: 1.1, 1.1.1.1, 1.2, 1.1.1.2.
fn branchy(dir: &std::path::Path) {
    let run = |cmd: &str, args: &[&str], stdin: &str| super::common::run_in(cmd, args, dir, stdin);
    assert!(run("admin", &["-i", "-fb", "s.o"], "1.1\n")
        .status
        .success());
    for (args, text) in [
        (&["-r1.1", "-b"][..], "1.1.1.1"),
        (&["-r1.1"], "1.2"),
        (&["-r1.1.1.1"], "1.1.1.2"),
    ] {
        let args = [&["-e", "-s"], args, &["s.o"]].concat();
        assert!(run("get", &args, "").status.success(), "{args:?}");
        std::fs::write(dir.join("o"), format!("{text}\n")).unwrap();
        assert!(run("delta", &["-s", "-yc", "s.o"], "").status.success());
    }
}

/// `-e` and `-l` select the deltas "created earlier than and including" and
/// "created later than and including" the one `-r` names (POSIX prs): by
/// when they were made. They compared SIDs, which puts a branch delta made
/// last before a trunk delta made earlier.
#[test]
fn prs_e_and_l_go_by_order_of_creation() {
    let tmp = TempDir::new().unwrap();
    branchy(tmp.path());
    let ids = |args: &[&str]| {
        let args = [args, &["-d:I:", "s.o"]].concat();
        let out = super::common::run_in("prs", &args, tmp.path(), "");
        String::from_utf8(out.stdout).unwrap().replace('\n', " ")
    };
    assert_eq!(ids(&["-e", "-r1.2"]), "1.2 1.1.1.1 1.1 ");
    assert_eq!(ids(&["-l", "-r1.2"]), "1.1.1.2 1.2 ");
    assert_eq!(ids(&["-l", "-r1.1.1.1"]), "1.1.1.2 1.2 1.1.1.1 ");
    assert_eq!(ids(&["-e", "-r1.1.1.1"]), "1.1.1.1 1.1 ");
}

/// `-r` with no SID is "the most recently created delta" (POSIX prs), which
/// need not be on the trunk. It was taken for the newest trunk delta.
#[test]
fn prs_r_alone_is_the_most_recently_created_delta() {
    let tmp = TempDir::new().unwrap();
    branchy(tmp.path());
    let out = super::common::run_in("prs", &["-r", "-d:I:", "s.o"], tmp.path(), "");
    assert_eq!(String::from_utf8_lossy(&out.stdout), "1.1.1.2\n");
}

/// `:BD:` is the body of the s-file as it is stored (POSIX prs, Data
/// Keywords): the text of every version, with the records that mark who
/// inserted and deleted it. It was not a keyword, and printed as itself.
#[test]
fn prs_bd_is_the_stored_body() {
    let tmp = TempDir::new().unwrap();
    let body = b"\x01I 1\none\n\x01D 2\ntwo\n\x01E 2\n\x01I 2\n2\n\x01E 2\n\x01E 1\n";
    super::common::write_weave(tmp.path(), "s.bd", body);
    let out = super::common::run_in("prs", &["-d:BD:", "-r1.3", "s.bd"], tmp.path(), "");
    assert!(out.status.success(), "{out:?}");
    assert_eq!(out.stdout, [&body[..], b"\n"].concat());
}
