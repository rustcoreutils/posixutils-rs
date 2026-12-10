//
// Copyright (c) 2024-2026 Jeff Garzik
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//

mod darwin;

#[cfg(target_os = "linux")]
use crate::c_compiler;
use plib::testing::{run_test, run_test_with_checker, TestPlan};
use std::fs;
use std::process::Command;

/// The archive a fixture test works on: a private copy, in a fresh directory,
/// of the tracked fixture `result_file` names, so that no test writes into the
/// source tree and a failing one leaves nothing behind there.
///
/// `previous_contents` is what the archive holds before the command runs; when
/// empty there is no archive yet and the command creates it. Returns the
/// directory (which removes itself when dropped) and the copy's path.
fn ar_scratch_archive(
    result_file: &str,
    previous_contents: &[u8],
) -> (plib::tmp::TempDir, std::path::PathBuf) {
    let dir = plib::tmp::TempDir::new().unwrap();
    let name = std::path::Path::new(result_file).file_name().unwrap();
    let archive = dir.path().join(name);
    if !previous_contents.is_empty() {
        fs::write(&archive, previous_contents).expect("could not write the scratch archive");
    }
    (dir, archive)
}

/// Run ar with `args`, the archive `result_file` replaced by its scratch copy
/// in the arguments and in the expected diagnostics, and return the archive
/// the command left.
fn ar_run_on_scratch(
    args: &[&str],
    stdout: &str,
    stderr: &str,
    previous_contents: &[u8],
    result_file: &str,
) -> Vec<u8> {
    let (_dir, archive) = ar_scratch_archive(result_file, previous_contents);
    let scratch = archive.to_str().unwrap();
    assert!(
        args.contains(&result_file),
        "the arguments must name {result_file}"
    );
    run_test(TestPlan {
        cmd: "ar".to_string(),
        args: args
            .iter()
            .map(|s| s.replace(result_file, scratch))
            .collect(),
        stdin_data: "".to_string(),
        expected_out: stdout.to_string(),
        expected_err: stderr.replace(result_file, scratch),
        expected_exit_code: 0,
    });
    fs::read(&archive).expect("could not open result file")
}

fn ar_compare_test(
    args: &[&str],
    stdout: &str,
    stderr: &str,
    correct_contents: &[u8],
    previous_contents: &[u8],
    result_file: &str,
) {
    let result = ar_run_on_scratch(args, stdout, stderr, previous_contents, result_file);
    assert_eq!(result, correct_contents);
}

/// Tests the ar command with the given arguments and expected output.
/// It approximates equality by disregarding member metadata like date, uid, gid, and mode.
/// It's used for tests where the exact metadata is not important, for example for replacing members.
fn ar_compare_approx_test(
    args: &[&str],
    stdout: &str,
    stderr: &str,
    correct_contents: &[u8],
    previous_contents: &[u8],
    result_file: &str,
) {
    let result = ar_run_on_scratch(args, stdout, stderr, previous_contents, result_file);
    let archive = object::read::archive::ArchiveFile::parse(&*result).unwrap();
    let correct_archive = object::read::archive::ArchiveFile::parse(correct_contents).unwrap();
    // The same number of members, or the pairing below stops at the shorter
    // list and passes an archive that lacks some, or has some to spare.
    assert_eq!(archive.members().count(), correct_archive.members().count());
    for (entry, correct_entry) in archive.members().zip(correct_archive.members()) {
        let entry = entry.unwrap();
        let correct_entry = correct_entry.unwrap();

        assert_eq!(entry.name(), correct_entry.name());
        assert_eq!(entry.data(&*result), correct_entry.data(correct_contents));
    }
}

fn ar_print_test(args: &[&str], stdout_bytes: &[u8]) {
    run_test_with_checker(
        TestPlan {
            cmd: "ar".to_string(),
            args: args.iter().map(|s| s.to_string()).collect(),
            stdin_data: "".to_string(),
            expected_out: "".to_string(),
            expected_err: "".to_string(),
            expected_exit_code: 0,
        },
        |_, output| {
            assert!(output.status.success());
            assert_eq!(output.stdout, stdout_bytes);
        },
    );
}

#[test]
fn test_ar_delete_one() {
    ar_compare_test(
        &["-d", "tests/ar/delete_one.a", "lib3.o"],
        "",
        "",
        include_bytes!("delete_one.correct.a"),
        include_bytes!("delete_one.a"),
        "tests/ar/delete_one.a",
    );
}

#[test]
fn test_ar_delete_multiple() {
    ar_compare_test(
        &[
            "-d",
            "tests/ar/delete_multiple.a",
            "lib4.o",
            "lib2.o",
            "lib6.o",
        ],
        "",
        "",
        include_bytes!("delete_multiple.correct.a"),
        include_bytes!("delete_multiple.a"),
        "tests/ar/delete_multiple.a",
    );
}

#[test]
fn test_ar_delete_verbose() {
    ar_compare_test(
        &["-d", "-v", "tests/ar/delete_verbose.a", "lib1.o"],
        "d - lib1.o\n",
        "",
        include_bytes!("delete_verbose.correct.a"),
        include_bytes!("delete_verbose.a"),
        "tests/ar/delete_verbose.a",
    );
}

#[test]
fn test_ar_move_to_end() {
    ar_compare_test(
        &["-m", "tests/ar/move_to_end.a", "lib4.o", "lib2.o"],
        "",
        "",
        include_bytes!("move_to_end.correct.a"),
        include_bytes!("move_to_end.a"),
        "tests/ar/move_to_end.a",
    );
}

#[test]
fn test_ar_move_after() {
    ar_compare_test(
        &[
            "-m",
            "-a",
            "lib3.o",
            "tests/ar/move_after.a",
            "lib2.o",
            "lib4.o",
        ],
        "",
        "",
        include_bytes!("move_after.correct.a"),
        include_bytes!("move_after.a"),
        "tests/ar/move_after.a",
    );
}

#[test]
fn test_ar_move_before() {
    ar_compare_test(
        &[
            "-m",
            "-b",
            "lib3.o",
            "tests/ar/move_before.a",
            "lib2.o",
            "lib4.o",
        ],
        "",
        "",
        include_bytes!("move_before.correct.a"),
        include_bytes!("move_before.a"),
        "tests/ar/move_before.a",
    );
}

// -p
#[test]
fn test_ar_print_all() {
    ar_print_test(
        &["-p", "tests/ar/print.a"],
        include_bytes!("print_all.correct"),
    );
}

#[test]
fn test_ar_print_some() {
    ar_print_test(
        &["-p", "tests/ar/print.a", "lib1.o", "lib5.o", "lib2.o"],
        include_bytes!("print_some.correct"),
    );
}

#[test]
fn test_ar_print_verbose() {
    ar_print_test(
        &["-p", "-v", "tests/ar/print.a"],
        include_bytes!("print_verbose.correct"),
    );
}

// -q
#[test]
fn test_ar_quick_append() {
    ar_compare_approx_test(
        &[
            "-q",
            "tests/ar/quick_append.a",
            "tests/ar/lib2.o",
            "tests/ar/lib6.o",
        ],
        "",
        "",
        include_bytes!("quick_append.correct.a"),
        include_bytes!("quick_append.a"),
        "tests/ar/quick_append.a",
    );
}

#[test]
fn test_ar_quick_append_create_archive() {
    ar_compare_approx_test(
        &[
            "-q",
            "tests/ar/quick_append_create.a",
            "tests/ar/lib1.o",
            "tests/ar/lib4.o",
        ],
        "",
        "ar: creating tests/ar/quick_append_create.a\n",
        include_bytes!("quick_append_create.correct.a"),
        &[],
        "tests/ar/quick_append_create.a",
    )
}

#[test]
fn test_ar_quick_append_create_archive_dont_report_creation() {
    ar_compare_approx_test(
        &[
            "-q",
            "-c",
            "tests/ar/quick_append_create2.a",
            "tests/ar/lib1.o",
            "tests/ar/lib4.o",
        ],
        "",
        "",
        include_bytes!("quick_append_create.correct.a"),
        &[],
        "tests/ar/quick_append_create2.a",
    )
}

#[test]
fn test_ar_replace() {
    ar_compare_approx_test(
        &[
            "-r",
            "tests/ar/replace.a",
            "tests/ar/lib7.o",
            "tests/ar/lib8.o",
        ],
        "",
        "",
        include_bytes!("replace.correct.a"),
        include_bytes!("replace.a"),
        "tests/ar/replace.a",
    );
}

#[test]
fn test_ar_replace_verbose() {
    ar_compare_approx_test(
        &[
            "-r",
            "-v",
            "tests/ar/replace_verbose.a",
            "tests/ar/lib7.o",
            "tests/ar/lib8.o",
        ],
        "r - tests/ar/lib7.o\nr - tests/ar/lib8.o\n",
        "",
        include_bytes!("replace.correct.a"),
        include_bytes!("replace_verbose.a"),
        "tests/ar/replace_verbose.a",
    );
}

#[test]
fn test_ar_replace_missing() {
    ar_compare_approx_test(
        &[
            "-r",
            "tests/ar/replace_missing.a",
            "tests/ar/lib2.o",
            "tests/ar/lib6.o",
        ],
        "",
        "",
        include_bytes!("replace_missing.correct.a"),
        include_bytes!("replace_missing.a"),
        "tests/ar/replace_missing.a",
    );
}

#[test]
fn test_ar_replace_missing_insert_before() {
    ar_compare_approx_test(
        &[
            "-r",
            "-b",
            "lib3.o",
            "tests/ar/replace_missing_insert_before.a",
            "tests/ar/lib2.o",
            "tests/ar/lib6.o",
        ],
        "",
        "",
        include_bytes!("replace_missing_insert_before.correct.a"),
        include_bytes!("replace_missing_insert_before.a"),
        "tests/ar/replace_missing_insert_before.a",
    );
}

#[test]
fn test_ar_replace_missing_insert_after() {
    ar_compare_approx_test(
        &[
            "-r",
            "-a",
            "lib3.o",
            "tests/ar/replace_missing_insert_after.a",
            "tests/ar/lib2.o",
            "tests/ar/lib6.o",
        ],
        "",
        "",
        include_bytes!("replace_missing_insert_after.correct.a"),
        include_bytes!("replace_missing_insert_after.a"),
        "tests/ar/replace_missing_insert_after.a",
    );
}

#[test]
fn test_ar_replace_missing_verbose() {
    ar_compare_approx_test(
        &[
            "-r",
            "-v",
            "tests/ar/replace_missing_verbose.a",
            "tests/ar/lib2.o",
            "tests/ar/lib6.o",
        ],
        "a - tests/ar/lib2.o\na - tests/ar/lib6.o\n",
        "",
        include_bytes!("replace_missing.correct.a"),
        include_bytes!("replace_missing_verbose.a"),
        "tests/ar/replace_missing_verbose.a",
    );
}

#[test]
fn test_ar_replace_create_archive() {
    ar_compare_approx_test(
        &[
            "-r",
            "tests/ar/replace_create1.a",
            "tests/ar/lib1.o",
            "tests/ar/lib4.o",
            "tests/ar/lib5.o",
        ],
        "",
        "ar: creating tests/ar/replace_create1.a\n",
        include_bytes!("replace_create.correct.a"),
        &[],
        "tests/ar/replace_create1.a",
    );
}

#[test]
fn test_ar_replace_create_archive_dont_report_creation() {
    ar_compare_approx_test(
        &[
            "-r",
            "-c",
            "tests/ar/replace_create2.a",
            "tests/ar/lib1.o",
            "tests/ar/lib4.o",
            "tests/ar/lib5.o",
        ],
        "",
        "",
        include_bytes!("replace_create.correct.a"),
        &[],
        "tests/ar/replace_create2.a",
    );
}

#[test]
fn test_ar_list() {
    run_test(TestPlan {
        cmd: "ar".to_string(),
        args: vec!["-t".to_string(), "tests/ar/list.a".to_string()],
        stdin_data: "".to_string(),
        expected_out: "lib1.o\nlib4.o\nlib5.o\n".to_string(),
        expected_err: "".to_string(),
        expected_exit_code: 0,
    });
}

#[test]
fn test_ar_list_some() {
    run_test(TestPlan {
        cmd: "ar".to_string(),
        args: vec![
            "-t".to_string(),
            "tests/ar/list.a".to_string(),
            "lib4.o".to_string(),
        ],
        stdin_data: "".to_string(),
        expected_out: "lib4.o\n".to_string(),
        expected_err: "".to_string(),
        expected_exit_code: 0,
    });
}

// ELF-specific: the static function must be a local ELF symbol.
#[cfg(target_os = "linux")]
#[test]
fn test_ar_index_lists_only_global_symbols() {
    // The archive index listed static functions and tables too.
    let dir = plib::tmp::TempDir::new().unwrap();
    fs::write(
        dir.path().join("s.c"),
        "static int hidden(int x){return x*3;}\nint shown(int x){return hidden(x);}\n",
    )
    .unwrap();
    assert!(c_compiler()
        .current_dir(dir.path())
        .args(["-O0", "-c", "-o", "s.o", "s.c"])
        .status()
        .expect("cc")
        .success());
    let arc = dir.path().join("lib.a");
    assert!(Command::new(env!("CARGO_BIN_EXE_ar"))
        .args(["-r", "-c", arc.to_str().unwrap()])
        .arg(dir.path().join("s.o"))
        .status()
        .expect("ar")
        .success());
    let bytes = fs::read(&arc).unwrap();
    let archive = object::read::archive::ArchiveFile::parse(&*bytes).unwrap();
    let index: Vec<String> = archive
        .symbols()
        .unwrap()
        .expect("archive must have a symbol index")
        .map(|s| String::from_utf8_lossy(s.unwrap().name()).into_owned())
        .collect();
    assert_eq!(index, ["shown"]);
}

/// Run ar with `args`, asserting success and returning its stdout.
fn ar_ok(args: &[&std::ffi::OsStr]) -> String {
    let out = Command::new(env!("CARGO_BIN_EXE_ar"))
        .args(args)
        .output()
        .expect("ar");
    assert!(
        out.status.success(),
        "ar {:?}: {}",
        args,
        String::from_utf8_lossy(&out.stderr)
    );
    String::from_utf8(out.stdout).unwrap()
}

// The traditional key form without a leading '-', as Makefiles, libtool and
// automake's archiver-interface probe write it: `ar cr`, `ar cq`, `ar rcs`,
// `ar cru`, `ar t`.
#[test]
fn test_ar_dashless_key() {
    let dir = plib::tmp::TempDir::new().unwrap();
    let lib1 = std::path::Path::new("tests/ar/lib1.o").as_os_str();
    let lib4 = std::path::Path::new("tests/ar/lib4.o").as_os_str();
    for key in ["cr", "cq", "rcs", "cru"] {
        let arc = dir.path().join(format!("{key}.a"));
        let arc = arc.as_os_str();
        ar_ok(&[key.as_ref(), arc, lib1, lib4]);
        assert_eq!(ar_ok(&["t".as_ref(), arc]), "lib1.o\nlib4.o\n", "{key}");
        assert_eq!(ar_ok(&["-t".as_ref(), arc]), "lib1.o\nlib4.o\n", "{key}");
    }
}

#[test]
fn test_ar_tv_date_uses_mtime_not_age() {
    // The archive date field is the member's mtime (Unix epoch), so
    // `ar -tv` shows the real year, not 1970 (the old file-age bug).
    use std::io::Write;
    use std::time::{Duration, SystemTime};
    let dir = plib::tmp::TempDir::new().unwrap();
    let f = dir.path().join("member.txt");
    {
        let mut file = fs::File::create(&f).unwrap();
        file.write_all(b"hello world payload").unwrap();
        // 1_600_000_000 = 2020-09-13 UTC.
        file.set_modified(SystemTime::UNIX_EPOCH + Duration::from_secs(1_600_000_000))
            .unwrap();
    }
    let arc = dir.path().join("a.a");
    let create = std::process::Command::new(env!("CARGO_BIN_EXE_ar"))
        .args(["-r", "-c", arc.to_str().unwrap(), f.to_str().unwrap()])
        .output()
        .expect("run ar -r");
    assert!(
        create.status.success(),
        "ar -r failed: {}",
        String::from_utf8_lossy(&create.stderr)
    );

    let tv = std::process::Command::new(env!("CARGO_BIN_EXE_ar"))
        .args(["-t", "-v", arc.to_str().unwrap()])
        .env("TZ", "UTC")
        .output()
        .expect("run ar -t -v");
    assert!(
        tv.status.success(),
        "ar -t -v failed: {}",
        String::from_utf8_lossy(&tv.stderr)
    );
    let out = String::from_utf8_lossy(&tv.stdout);
    assert!(
        out.contains("2020"),
        "ar -tv date must reflect the member mtime (2020): {}",
        out
    );
    assert!(
        !out.contains("1970"),
        "ar -tv date must not show the 1970 file-age bug: {}",
        out
    );
}

/// The abbreviated month names in force under `LC_ALL=locale`, from the
/// system's own locale data.
///
/// glibc falls back to the C locale, silently and with a zero exit status,
/// when a locale is not installed -- so this cannot answer "is it installed",
/// only "what does it render". The caller compares against C, which is the
/// question that matters: a locale rendering a month the way C does can prove
/// nothing about LC_TIME either way.
fn abbreviated_months(locale: &str) -> Option<Vec<String>> {
    let out = std::process::Command::new("locale")
        .arg("abmon")
        .env("LC_ALL", locale)
        .output()
        .ok()?;
    let line = String::from_utf8_lossy(&out.stdout).trim().to_string();
    let months: Vec<String> = line.split(';').map(str::to_string).collect();
    (months.len() == 12).then_some(months)
}

// `ar -tv` renders the member date through `plib::locale::strftime_bytes` with
// "%b %e %H:%M %Y". `%b` is the one locale-sensitive conversion in that format,
// so LC_TIME selects the month name. `test_ar_tv_date_uses_mtime_not_age` pins
// TZ and the year but no LC_*, which is the gap this closes.
//
// Behind `posixutils_test_all`: it needs a locale beyond the C/POSIX pair,
// which a stripped-down CI image need not have.
#[test]
#[cfg_attr(not(feature = "posixutils_test_all"), ignore)]
fn test_ar_tv_date_follows_lc_time() {
    use std::io::Write;
    use std::time::{Duration, SystemTime};

    // 1_600_000_000 is 2020-09-13 UTC, so the month is September.
    const MTIME: u64 = 1_600_000_000;
    const SEPTEMBER: usize = 8;

    let c_months = abbreviated_months("C").expect("the C locale always resolves");
    let candidates = ["fr_FR.UTF-8", "fr_FR.utf8", "de_DE.UTF-8", "de_DE.utf8"];
    let Some((locale, months)) = candidates
        .into_iter()
        .filter_map(|name| abbreviated_months(name).map(|m| (name, m)))
        .find(|(_, m)| m[SEPTEMBER] != c_months[SEPTEMBER])
    else {
        eprintln!("skipping: no installed locale renders September differently from C");
        return;
    };

    let dir = plib::tmp::TempDir::new().unwrap();
    let f = dir.path().join("member.txt");
    {
        let mut file = fs::File::create(&f).unwrap();
        file.write_all(b"payload").unwrap();
        file.set_modified(SystemTime::UNIX_EPOCH + Duration::from_secs(MTIME))
            .unwrap();
    }
    let arc = dir.path().join("a.a");
    let create = std::process::Command::new(env!("CARGO_BIN_EXE_ar"))
        .args(["-r", "-c", arc.to_str().unwrap(), f.to_str().unwrap()])
        .output()
        .expect("run ar -r");
    assert!(
        create.status.success(),
        "ar -r failed: {}",
        String::from_utf8_lossy(&create.stderr)
    );

    let list = |lc: &str| -> String {
        let out = std::process::Command::new(env!("CARGO_BIN_EXE_ar"))
            .args(["-t", "-v", arc.to_str().unwrap()])
            .env("TZ", "UTC")
            .env("LC_ALL", lc)
            .env("LC_TIME", lc)
            .output()
            .expect("run ar -t -v");
        assert!(
            out.status.success(),
            "ar -t -v failed under {lc}: {}",
            String::from_utf8_lossy(&out.stderr)
        );
        String::from_utf8_lossy(&out.stdout).to_string()
    };

    let in_c = list("C");
    let localized = list(locale);

    assert!(
        in_c.contains(&c_months[SEPTEMBER]),
        "under C the month must render as {:?}: {in_c}",
        c_months[SEPTEMBER]
    );
    assert!(
        localized.contains(&months[SEPTEMBER]),
        "under {locale} the month must render as {:?}: {localized}",
        months[SEPTEMBER]
    );
    assert_ne!(
        in_c, localized,
        "LC_TIME must change the rendering, not just be accepted"
    );
}

// LC_TIME names are written in the locale's own encoding: under a Latin-1
// locale `ar -tv` dates a February member f\xe9vr., not with an empty field.
#[test]
fn test_ar_tv_latin1_month_name() {
    use std::io::Write;
    use std::time::{Duration, SystemTime};

    let Some(locale) = plib::testing::latin1_french_locale() else {
        return;
    };
    let dir = plib::tmp::TempDir::new().unwrap();
    let f = dir.path().join("member.txt");
    {
        let mut file = fs::File::create(&f).unwrap();
        file.write_all(b"payload").unwrap();
        // 2020-02-15 12:00 UTC.
        file.set_modified(SystemTime::UNIX_EPOCH + Duration::from_secs(1_581_768_000))
            .unwrap();
    }
    let arc = dir.path().join("a.a");
    assert!(std::process::Command::new(env!("CARGO_BIN_EXE_ar"))
        .args(["-r", "-c", arc.to_str().unwrap(), f.to_str().unwrap()])
        .output()
        .expect("run ar -r")
        .status
        .success());

    let out = std::process::Command::new(env!("CARGO_BIN_EXE_ar"))
        .args(["-t", "-v", arc.to_str().unwrap()])
        .env("TZ", "UTC")
        .envs(locale.iter().map(|(k, v)| (k.as_str(), v.as_str())))
        .output()
        .expect("run ar -t -v");
    assert!(out.status.success(), "{out:?}");
    assert!(
        out.stdout.windows(4).any(|w| w == b"f\xe9vr"),
        "{:?}",
        String::from_utf8_lossy(&out.stdout)
    );
}

#[test]
fn test_ar_delete_matches_basename() {
    // A file operand is matched to a member by its last pathname
    // component, so `ar -d arc some/dir/foo.o` deletes the member `foo.o`.
    let dir = plib::tmp::TempDir::new().unwrap();
    let f = dir.path().join("foo.o");
    fs::write(&f, b"member contents").unwrap();
    let arc = dir.path().join("a.a");
    assert!(std::process::Command::new(env!("CARGO_BIN_EXE_ar"))
        .args(["-r", "-c", arc.to_str().unwrap(), f.to_str().unwrap()])
        .output()
        .expect("run ar -r")
        .status
        .success());

    let del = std::process::Command::new(env!("CARGO_BIN_EXE_ar"))
        .args(["-d", arc.to_str().unwrap(), "some/dir/foo.o"])
        .output()
        .expect("run ar -d");
    assert!(
        del.status.success(),
        "ar -d failed: {}",
        String::from_utf8_lossy(&del.stderr)
    );

    let bytes = fs::read(&arc).unwrap();
    let archive = object::read::archive::ArchiveFile::parse(&*bytes).unwrap();
    assert_eq!(
        archive.members().count(),
        0,
        "the basename-matched member should have been deleted"
    );
}

#[test]
fn test_ar_bundled_mode_flags() {
    // Grouped mode+modifier flags like -rc/-tv/-dv must work (XBD 12.2).
    let dir = plib::tmp::TempDir::new().unwrap();
    let f = dir.path().join("m.o");
    fs::write(&f, b"some object bytes").unwrap();
    let arc = dir.path().join("b.a");

    let create = std::process::Command::new(env!("CARGO_BIN_EXE_ar"))
        .args(["-rc", arc.to_str().unwrap(), f.to_str().unwrap()])
        .output()
        .expect("run ar -rc");
    assert!(
        create.status.success(),
        "ar -rc (bundled) must work: {}",
        String::from_utf8_lossy(&create.stderr)
    );

    let tv = std::process::Command::new(env!("CARGO_BIN_EXE_ar"))
        .args(["-tv", arc.to_str().unwrap()])
        .output()
        .expect("run ar -tv");
    assert!(
        tv.status.success(),
        "ar -tv (bundled) must work: {}",
        String::from_utf8_lossy(&tv.stderr)
    );
    assert!(String::from_utf8_lossy(&tv.stdout).contains("m.o"));

    let dv = std::process::Command::new(env!("CARGO_BIN_EXE_ar"))
        .args(["-dv", arc.to_str().unwrap(), "m.o"])
        .output()
        .expect("run ar -dv");
    assert!(
        dv.status.success(),
        "ar -dv (bundled) must work: {}",
        String::from_utf8_lossy(&dv.stderr)
    );
    assert_eq!(String::from_utf8_lossy(&dv.stdout), "d - m.o\n");
}

/// Build an archive from `(name, contents)` pairs and return (dir, archive path).
fn ar_make_archive(members: &[(&str, &[u8])]) -> (plib::tmp::TempDir, std::path::PathBuf) {
    let dir = plib::tmp::TempDir::new().unwrap();
    let mut argv = vec!["-r".to_string(), "-c".to_string()];
    let arc = dir.path().join("a.a");
    argv.push(arc.to_str().unwrap().to_string());
    for (name, data) in members {
        let p = dir.path().join(name);
        fs::write(&p, data).unwrap();
        argv.push(p.to_str().unwrap().to_string());
    }
    let out = std::process::Command::new(env!("CARGO_BIN_EXE_ar"))
        .args(&argv)
        .output()
        .expect("run ar -rc");
    assert!(
        out.status.success(),
        "ar -rc failed: {}",
        String::from_utf8_lossy(&out.stderr)
    );
    (dir, arc)
}

#[test]
fn test_ar_odd_length_member_roundtrip() {
    // The header `size` field is the payload size; the 2-byte alignment
    // pad is not part of the member. Counting the pad made `ar -x` write an
    // extra trailing newline for every odd-length member.
    let payload: &[u8] = b"odd";
    assert_eq!(payload.len() % 2, 1, "fixture must be odd-length");
    let (dir, arc) = ar_make_archive(&[("odd.txt", payload), ("even.txt", b"even")]);

    let xdir = dir.path().join("x");
    fs::create_dir(&xdir).unwrap();
    let x = std::process::Command::new(env!("CARGO_BIN_EXE_ar"))
        .args(["-x", arc.to_str().unwrap()])
        .current_dir(&xdir)
        .output()
        .expect("run ar -x");
    assert!(
        x.status.success(),
        "ar -x failed: {}",
        String::from_utf8_lossy(&x.stderr)
    );

    let extracted = fs::read(xdir.join("odd.txt")).unwrap();
    assert_eq!(
        extracted,
        payload,
        "odd-length member must extract byte-identical (got {} bytes, want {})",
        extracted.len(),
        payload.len()
    );
    assert_eq!(fs::read(xdir.join("even.txt")).unwrap(), b"even");
}

#[test]
fn test_ar_odd_length_member_size_field_excludes_pad() {
    // At the byte level: the ASCII size field must read the payload
    // length, with the pad newline following the payload uncounted.
    let (_dir, arc) = ar_make_archive(&[("odd.txt", b"odd")]);
    let raw = fs::read(&arc).unwrap();
    let text = String::from_utf8_lossy(&raw);
    let hdr = text
        .find("odd.txt/")
        .expect("member header must be present in the archive");
    // Header layout after the 16-byte name: 12 date + 6 uid + 6 gid + 8 mode,
    // then the 10-byte size field.
    let size_at = hdr + 16 + 12 + 6 + 6 + 8;
    let size_field = text[size_at..size_at + 10].trim();
    assert_eq!(
        size_field, "3",
        "size field must be the unpadded payload length, got {:?}",
        size_field
    );
}

#[test]
fn test_ar_repeated_rewrite_is_stable() {
    // Mis-counting the pad byte made each rewrite re-read the pad as
    // payload, growing every odd-length member by one newline per pass.
    let (dir, arc) = ar_make_archive(&[("odd.txt", b"odd")]);
    let extra = dir.path().join("extra.txt");
    fs::write(&extra, b"even").unwrap();

    // Sample the size *before* the first rewrite: the pad byte is absorbed on
    // pass one and the archive is stable thereafter, so a post-rewrite-only
    // sample would miss the growth entirely.
    let mut sizes = vec![fs::metadata(&arc).unwrap().len()];
    for _ in 0..3 {
        let out = std::process::Command::new(env!("CARGO_BIN_EXE_ar"))
            .args(["-r", arc.to_str().unwrap(), extra.to_str().unwrap()])
            .output()
            .expect("run ar -r");
        assert!(
            out.status.success(),
            "ar -r failed: {}",
            String::from_utf8_lossy(&out.stderr)
        );
        sizes.push(fs::metadata(&arc).unwrap().len());
    }
    // extra.txt is added once on the first pass, so allow that one delta and
    // require every later pass to be a no-op in size terms.
    assert!(
        sizes[1..].iter().all(|s| *s == sizes[1]),
        "archive size must not grow across repeated rewrites: {:?}",
        sizes
    );

    // The odd-length member must still be exactly its original payload.
    let xdir = dir.path().join("x");
    fs::create_dir(&xdir).unwrap();
    let x = std::process::Command::new(env!("CARGO_BIN_EXE_ar"))
        .args(["-x", arc.to_str().unwrap(), "odd.txt"])
        .current_dir(&xdir)
        .output()
        .expect("run ar -x");
    assert!(
        x.status.success(),
        "ar -x failed: {}",
        String::from_utf8_lossy(&x.stderr)
    );
    assert_eq!(
        fs::read(xdir.join("odd.txt")).unwrap(),
        b"odd",
        "odd-length member must survive repeated archive rewrites unchanged"
    );
}

#[test]
fn test_ar_list_missing_operand_names_the_operand() {
    // `ar -t arc nosuch.o` must name the missing operand, not the
    // archive (which exists and was read successfully).
    let (_dir, arc) = ar_make_archive(&[("present.o", b"data")]);
    let out = std::process::Command::new(env!("CARGO_BIN_EXE_ar"))
        .args(["-t", arc.to_str().unwrap(), "nosuch.o"])
        .output()
        .expect("run ar -t");
    assert!(!out.status.success(), "missing operand must fail");
    let err = String::from_utf8_lossy(&out.stderr);
    assert!(
        err.contains("nosuch.o"),
        "diagnostic must name the missing operand: {}",
        err
    );
}

#[test]
fn test_ar_move_verbose() {
    // `ar -m -v` reports each moved member as "m - <name>".
    let dir = plib::tmp::TempDir::new().unwrap();
    let a = dir.path().join("a.o");
    let b = dir.path().join("b.o");
    fs::write(&a, b"aaaa").unwrap();
    fs::write(&b, b"bbbb").unwrap();
    let arc = dir.path().join("mv.a");
    assert!(std::process::Command::new(env!("CARGO_BIN_EXE_ar"))
        .args([
            "-rc",
            arc.to_str().unwrap(),
            a.to_str().unwrap(),
            b.to_str().unwrap()
        ])
        .output()
        .expect("ar -rc")
        .status
        .success());

    let mv = std::process::Command::new(env!("CARGO_BIN_EXE_ar"))
        .args(["-m", "-v", arc.to_str().unwrap(), "a.o"])
        .output()
        .expect("ar -m -v");
    assert!(
        mv.status.success(),
        "ar -m -v failed: {}",
        String::from_utf8_lossy(&mv.stderr)
    );
    assert_eq!(String::from_utf8_lossy(&mv.stdout), "m - a.o\n");
}

#[test]
fn test_ar_extract_long_name_truncation() {
    // Extracting a member whose name exceeds NAME_MAX errors by default
    // and is truncated with -T. Build the long-name archive with the ar crate
    // (a real file with a 300-byte name can't exist on disk).
    let dir = plib::tmp::TempDir::new().unwrap();
    let longname = format!("{}.o", "x".repeat(300));
    let data = b"member-data";
    let arc = dir.path().join("long.a");
    {
        let f = fs::File::create(&arc).unwrap();
        let mut builder = ar::GnuBuilder::new(f, vec![longname.clone().into_bytes()]);
        let header = ar::Header::new(longname.clone().into_bytes(), data.len() as u64);
        builder.append(&header, &data[..]).unwrap();
    }

    // Without -T: error, no file created.
    let no_t = std::process::Command::new(env!("CARGO_BIN_EXE_ar"))
        .args(["-x", arc.to_str().unwrap()])
        .current_dir(dir.path())
        .output()
        .expect("ar -x");
    assert!(
        !no_t.status.success(),
        "extract of an over-long name must fail without -T"
    );
    assert!(
        String::from_utf8_lossy(&no_t.stderr).contains("too long"),
        "diagnostic should mention the name is too long: {}",
        String::from_utf8_lossy(&no_t.stderr)
    );

    // With -T: name is truncated to NAME_MAX and the file is created.
    let with_t = std::process::Command::new(env!("CARGO_BIN_EXE_ar"))
        .args(["-x", "-T", arc.to_str().unwrap()])
        .current_dir(dir.path())
        .output()
        .expect("ar -x -T");
    assert!(
        with_t.status.success(),
        "extract with -T must succeed: {}",
        String::from_utf8_lossy(&with_t.stderr)
    );
    // The first 255 bytes of the name are all 'x'.
    let truncated = dir.path().join("x".repeat(255));
    assert!(
        truncated.exists(),
        "the truncated-name file should have been created"
    );
}

/// NTFS limits a name to 255 UTF-16 units, not bytes: a name of 100 CJK
/// characters (300 bytes) fits, and `-T` cuts a longer one at a character.
#[cfg(windows)]
#[test]
fn test_ar_extract_name_max_counts_characters_on_windows() {
    let extract = |name: &str, truncate: bool| {
        let dir = plib::tmp::TempDir::new().unwrap();
        let arc = dir.path().join("cjk.a");
        {
            let f = fs::File::create(&arc).unwrap();
            let mut builder = ar::GnuBuilder::new(f, vec![name.as_bytes().to_vec()]);
            let header = ar::Header::new(name.as_bytes().to_vec(), 4);
            builder.append(&header, &b"data"[..]).unwrap();
        }
        let mut args = vec!["-x"];
        if truncate {
            args.push("-T");
        }
        args.push(arc.to_str().unwrap());
        let out = std::process::Command::new(env!("CARGO_BIN_EXE_ar"))
            .args(&args)
            .current_dir(dir.path())
            .output()
            .expect("ar -x");
        assert!(
            out.status.success(),
            "{}",
            String::from_utf8_lossy(&out.stderr)
        );
        dir
    };

    let fits = "\u{6f22}".repeat(100);
    let dir = extract(&fits, false);
    assert!(dir.path().join(&fits).exists(), "a 100-character name fits");

    let long = "\u{6f22}".repeat(300);
    let dir = extract(&long, true);
    let cut = "\u{6f22}".repeat(255);
    assert!(
        dir.path().join(&cut).exists(),
        "-T keeps 255 whole characters"
    );
}

#[test]
fn test_ar_long_member_name() {
    // A member name longer than 15 bytes is stored via a "//" long-name
    // table (POSIX: valid filenames must not be rejected), and round-trips
    // through list/parse/extract.
    let dir = plib::tmp::TempDir::new().unwrap();
    let longname = "this_is_a_long_member_name.o"; // 28 bytes > 15
    let f = dir.path().join(longname);
    fs::write(&f, b"payload-bytes-here").unwrap();
    let arc = dir.path().join("l.a");
    let create = std::process::Command::new(env!("CARGO_BIN_EXE_ar"))
        .args(["-rc", arc.to_str().unwrap(), f.to_str().unwrap()])
        .output()
        .expect("ar -rc");
    assert!(
        create.status.success(),
        "ar -rc failed for a long name: {}",
        String::from_utf8_lossy(&create.stderr)
    );

    // ar -t lists the full name.
    let t = std::process::Command::new(env!("CARGO_BIN_EXE_ar"))
        .args(["-t", arc.to_str().unwrap()])
        .output()
        .expect("ar -t");
    assert!(t.status.success());
    assert_eq!(
        String::from_utf8_lossy(&t.stdout),
        format!("{}\n", longname)
    );

    // The archive parses and the member name/data are preserved.
    let bytes = fs::read(&arc).unwrap();
    let archive = object::read::archive::ArchiveFile::parse(&*bytes).unwrap();
    let m = archive.members().next().unwrap().unwrap();
    assert_eq!(m.name(), longname.as_bytes());
    assert_eq!(m.data(&*bytes).unwrap(), b"payload-bytes-here");

    // Extract recreates the file under its full name.
    let exdir = dir.path().join("ex");
    fs::create_dir(&exdir).unwrap();
    let x = std::process::Command::new(env!("CARGO_BIN_EXE_ar"))
        .args(["-x", arc.to_str().unwrap()])
        .current_dir(&exdir)
        .output()
        .expect("ar -x");
    assert!(
        x.status.success(),
        "ar -x failed: {}",
        String::from_utf8_lossy(&x.stderr)
    );
    assert_eq!(
        fs::read(exdir.join(longname)).unwrap(),
        b"payload-bytes-here"
    );
}

#[test]
fn test_ar_print_verbose_uses_operand_prefix() {
    // With file operands, the -pv prefix is the operand, not the member.
    let dir = plib::tmp::TempDir::new().unwrap();
    let f = dir.path().join("m.o");
    fs::write(&f, b"PAYLOAD").unwrap();
    let arc = dir.path().join("p.a");
    assert!(std::process::Command::new(env!("CARGO_BIN_EXE_ar"))
        .args(["-rc", arc.to_str().unwrap(), f.to_str().unwrap()])
        .output()
        .expect("ar -rc")
        .status
        .success());

    // Operand with a directory prefix; matches member m.o by basename.
    let pv = std::process::Command::new(env!("CARGO_BIN_EXE_ar"))
        .args(["-p", "-v", arc.to_str().unwrap(), "sub/m.o"])
        .output()
        .expect("ar -p -v");
    assert!(pv.status.success());
    let out = String::from_utf8_lossy(&pv.stdout);
    assert!(
        out.contains("<sub/m.o>"),
        "the -pv prefix must be the operand, got: {}",
        out
    );
    assert!(out.contains("PAYLOAD"));
}

// The set-user-ID bit is the subject; Windows has no such mode bit.
#[cfg(unix)]
#[test]
fn test_ar_tv_shows_setuid_bit() {
    // The -tv mode column renders setuid/setgid/sticky like ls.
    use std::os::unix::fs::PermissionsExt;
    let dir = plib::tmp::TempDir::new().unwrap();
    let f = dir.path().join("s.o");
    fs::write(&f, b"x").unwrap();
    fs::set_permissions(&f, fs::Permissions::from_mode(0o4755)).unwrap();
    let arc = dir.path().join("s.a");
    assert!(std::process::Command::new(env!("CARGO_BIN_EXE_ar"))
        .args(["-rc", arc.to_str().unwrap(), f.to_str().unwrap()])
        .output()
        .expect("ar -rc")
        .status
        .success());

    let tv = std::process::Command::new(env!("CARGO_BIN_EXE_ar"))
        .args(["-tv", arc.to_str().unwrap()])
        .output()
        .expect("ar -tv");
    assert!(tv.status.success());
    let out = String::from_utf8_lossy(&tv.stdout);
    assert!(
        out.contains("rwsr-xr-x"),
        "setuid bit must render as 's': {}",
        out
    );
}

#[test]
fn test_ar_replace_no_files_errors() {
    // -r with no file operands is a clear error, not a silent no-op or a
    // misleading "missing archive operand".
    let dir = plib::tmp::TempDir::new().unwrap();
    let arc = dir.path().join("r.a");
    let out = std::process::Command::new(env!("CARGO_BIN_EXE_ar"))
        .args(["-r", arc.to_str().unwrap()])
        .output()
        .expect("ar -r");
    assert!(
        !out.status.success(),
        "ar -r with no file operands must error"
    );
    assert!(
        String::from_utf8_lossy(&out.stderr).contains("no file operands"),
        "diagnostic should mention missing file operands: {}",
        String::from_utf8_lossy(&out.stderr)
    );
}

/// A one-member archive in the BSD layout, whose `#1/len` header puts the
/// member's name -- any bytes at all -- in front of its data.
fn ar_bsd_archive(name: &[u8], data: &[u8]) -> Vec<u8> {
    fn field(v: &[u8], n: usize) -> Vec<u8> {
        let mut f = v.to_vec();
        f.resize(n, b' ');
        f
    }
    let mut out = b"!<arch>\n".to_vec();
    out.extend(field(format!("#1/{}", name.len()).as_bytes(), 16));
    out.extend(field(b"0", 12));
    out.extend(field(b"0", 6));
    out.extend(field(b"0", 6));
    out.extend(field(b"100644", 8));
    out.extend(field((name.len() + data.len()).to_string().as_bytes(), 10));
    out.extend(b"`\n");
    out.extend(name);
    out.extend(data);
    if out.len() % 2 == 1 {
        out.push(b'\n');
    }
    out
}

/// `ar -x` creates a member under the current directory, never elsewhere: a
/// name that is a path out of it (`../`, absolute, or on Windows a drive, a
/// stream or a device) is refused.
#[test]
fn test_ar_x_refuses_a_member_name_that_leaves_the_directory() {
    let mut names = vec![
        &b"../evil.o"[..],
        b"/tmp/evil.o",
        b"sub/evil.o",
        b".",
        b"..",
    ];
    if cfg!(windows) {
        names.extend([&b"..\\evil.o"[..], b"C:evil.o", b"evil.o:stream"]);
        // Device names, which open the device whatever the extension, and
        // with the trailing dots and spaces Windows strips.
        names.extend([
            &b"CON"[..],
            b"nul",
            b"AUX.o",
            b"COM1",
            b"lpt9.txt",
            b"PRN.",
            b"NUL ",
        ]);
    }
    for name in names {
        let dir = plib::tmp::TempDir::new().unwrap();
        let xdir = dir.path().join("x");
        fs::create_dir(&xdir).unwrap();
        fs::create_dir(xdir.join("sub")).unwrap();
        let arc = dir.path().join("t.a");
        fs::write(&arc, ar_bsd_archive(name, b"PAYLOAD\n")).unwrap();

        let out = std::process::Command::new(env!("CARGO_BIN_EXE_ar"))
            .args(["-x", arc.to_str().unwrap()])
            .current_dir(&xdir)
            .output()
            .expect("run ar -x");
        let shown = String::from_utf8_lossy(name);
        assert!(!out.status.success(), "{shown}: ar -x must fail");
        // Refused for its name -- not by some later failure to create it,
        // which is all that stops a device name under Wine.
        assert!(
            String::from_utf8_lossy(&out.stderr)
                .contains("member name is not a file name in the current directory"),
            "{shown}: {}",
            String::from_utf8_lossy(&out.stderr)
        );
        assert!(!dir.path().join("evil.o").exists(), "{shown} escaped");
        assert!(!xdir.join("sub/evil.o").exists(), "{shown} went into sub/");
        assert!(!xdir.join("evil.o").exists(), "{shown} was written");
    }
}

// A failed write of member contents to standard output is "ar: write error:
// REASON", with the system's text for the error.
#[cfg(target_os = "linux")]
#[test]
fn test_ar_print_write_error_on_full_device() {
    let archive = concat!(env!("CARGO_MANIFEST_DIR"), "/tests/ar/print.a");
    plib::testing::assert_write_error_message_on_full_device("ar", &["-p", archive], b"", 1);
    plib::testing::assert_write_error_message_on_full_device(
        "ar",
        &["-p", archive, "lib1.o"],
        b"",
        1,
    );
}

// A failed write of the help text is a write error, not a silent success.
#[cfg(target_os = "linux")]
#[test]
fn help_write_error_on_full_device() {
    plib::testing::assert_write_error_message_on_full_device("ar", &["--help"], b"", 1);
}

/// Run ar in the directory `dir` with `args`, in the C locale so that the
/// system's error texts are the ones the tests name.
fn ar_in(dir: &std::path::Path, args: &[&str]) -> std::process::Output {
    Command::new(env!("CARGO_BIN_EXE_ar"))
        .args(args)
        .current_dir(dir)
        .env("LC_ALL", "C")
        .output()
        .expect("run ar")
}

/// `ar_in`, the command required to succeed with nothing on standard error;
/// returns its standard output.
fn ar_in_ok(dir: &std::path::Path, args: &[&str]) -> Vec<u8> {
    let out = ar_in(dir, args);
    assert!(
        out.status.success() && out.stderr.is_empty(),
        "ar {args:?}: {:?}, stderr {:?}",
        out.status,
        String::from_utf8_lossy(&out.stderr)
    );
    out.stdout
}

// A member's size is the number of bytes read from the file, not the size
// stat reported for it. The two differ for a file that grows while ar reads
// it and for the files of procfs, which stat as empty: the header then
// claimed 0 bytes, the data followed anyway, and every later header was
// misplaced -- an archive no ar could read, written with exit status 0.
#[cfg(target_os = "linux")]
#[test]
fn test_ar_member_size_is_the_bytes_read() {
    let Ok(version) = fs::read("/proc/version") else {
        return;
    };
    assert!(!version.is_empty());
    assert_eq!(fs::metadata("/proc/version").unwrap().len(), 0);

    let dir = plib::tmp::TempDir::new().unwrap();
    fs::write(dir.path().join("a.txt"), "alpha\n").unwrap();
    ar_in_ok(dir.path(), &["-rc", "p.a", "/proc/version", "a.txt"]);

    assert_eq!(ar_in_ok(dir.path(), &["-t", "p.a"]), b"version\na.txt\n");
    assert_eq!(ar_in_ok(dir.path(), &["-p", "p.a", "version"]), version);
    assert_eq!(ar_in_ok(dir.path(), &["-p", "p.a", "a.txt"]), b"alpha\n");
}

// A file operand that cannot be read is reported by its name, and nothing is
// written: the archive is neither created nor changed.
#[test]
fn test_ar_unreadable_member_is_named_and_nothing_is_written() {
    let dir = plib::tmp::TempDir::new().unwrap();
    fs::write(dir.path().join("a.txt"), "alpha\n").unwrap();
    fs::create_dir(dir.path().join("subdir")).unwrap();

    for operand in ["nosuch.o", "subdir"] {
        let out = ar_in(dir.path(), &["-rc", "x.a", "a.txt", operand]);
        assert!(!out.status.success(), "{operand}");
        let stderr = String::from_utf8_lossy(&out.stderr);
        assert!(
            stderr.starts_with(&format!("ar: {operand}: ")),
            "{operand}: {stderr}"
        );
        assert!(!dir.path().join("x.a").exists(), "{operand}");
    }

    ar_in_ok(dir.path(), &["-rc", "x.a", "a.txt"]);
    let before = fs::read(dir.path().join("x.a")).unwrap();
    let out = ar_in(dir.path(), &["-r", "x.a", "nosuch.o"]);
    assert!(!out.status.success());
    assert_eq!(fs::read(dir.path().join("x.a")).unwrap(), before);
}

/// Whether `bytes` is text a terminal or printer shows as written: tabs,
/// newlines and the printable ASCII characters.
fn is_printable(bytes: &[u8]) -> bool {
    bytes
        .iter()
        .all(|&b| b == b'\t' || b == b'\n' || (0x20..=0x7e).contains(&b))
}

// POSIX 84369-84370: "If an archive consists entirely of printable files, the
// entire archive shall be printable." The symbol table is for object files
// (84372-84373) and an archive without one has no table: it used to be
// written regardless, empty, as a count of four NUL bytes.
#[test]
fn test_ar_archive_of_text_files_is_printable() {
    let dir = plib::tmp::TempDir::new().unwrap();
    fs::write(dir.path().join("a.txt"), "alpha\n").unwrap();
    fs::write(dir.path().join("b.txt"), "bravo\tcharlie\n").unwrap();
    ar_in_ok(dir.path(), &["-rc", "t.a", "a.txt", "b.txt"]);
    let archive = fs::read(dir.path().join("t.a")).unwrap();
    assert!(
        is_printable(&archive),
        "{:?}",
        String::from_utf8_lossy(&archive)
    );
    assert!(archive.starts_with(b"!<arch>\na.txt/"));

    // strip rewrites the archive and leaves it as it was.
    let strip = Command::new(env!("CARGO_BIN_EXE_strip"))
        .arg(dir.path().join("t.a"))
        .output()
        .expect("run strip");
    assert!(
        strip.status.success(),
        "{}",
        String::from_utf8_lossy(&strip.stderr)
    );
    assert_eq!(fs::read(dir.path().join("t.a")).unwrap(), archive);

    // The members still read back, and an archive emptied of them is the
    // magic alone.
    assert_eq!(
        ar_in_ok(dir.path(), &["-p", "t.a", "b.txt"]),
        b"bravo\tcharlie\n"
    );
    ar_in_ok(dir.path(), &["-d", "t.a", "a.txt", "b.txt"]);
    assert_eq!(fs::read(dir.path().join("t.a")).unwrap(), b"!<arch>\n");
    assert_eq!(ar_in_ok(dir.path(), &["-t", "t.a"]), b"");
}

// XBD 12.2, Guideline 11: the order of options does not matter. The mode
// option used to have to be the first argument: `ar -v -t` and `ar -c -r`
// were refused.
#[test]
fn test_ar_options_in_any_order() {
    let dir = plib::tmp::TempDir::new().unwrap();
    fs::write(dir.path().join("a.txt"), "alpha\n").unwrap();
    fs::write(dir.path().join("b.txt"), "bravo\n").unwrap();

    ar_in_ok(dir.path(), &["-c", "-r", "x.a", "a.txt", "b.txt"]);
    assert_eq!(ar_in_ok(dir.path(), &["-t", "x.a"]), b"a.txt\nb.txt\n");

    let long = ar_in_ok(dir.path(), &["-t", "-v", "x.a"]);
    assert_eq!(long.iter().filter(|&&b| b == b'\n').count(), 2);
    for args in [
        &["-v", "-t", "x.a"][..],
        &["-vt", "x.a"],
        &["vt", "x.a"],
        &["-t", "x.a", "-v"],
    ] {
        assert_eq!(ar_in_ok(dir.path(), args), long, "{args:?}");
    }

    ar_in_ok(dir.path(), &["-v", "-d", "x.a", "a.txt"]);
    assert_eq!(ar_in_ok(dir.path(), &["-t", "x.a"]), b"b.txt\n");
}

// A command line that lacks an operand is a usage error: a diagnostic, the
// usage line and exit status 2, whatever the mode. `ar -m` used to panic.
#[test]
fn test_ar_missing_operand_is_a_usage_error() {
    let dir = plib::tmp::TempDir::new().unwrap();
    for (args, message) in [
        (&["-d"][..], "missing archive operand"),
        (&["-m"], "missing archive operand"),
        (&["-p"], "missing archive operand"),
        (&["-q"], "missing archive operand"),
        (&["-r"], "missing archive operand"),
        (&["-t"], "missing archive operand"),
        (&["-x"], "missing archive operand"),
        (&["-m", "-a"], "missing posname operand"),
        (&["-r", "-b"], "missing posname operand"),
        (&["-r", "-a", "pos"], "missing archive operand"),
        (&["-r", "x.a"], "no file operands specified"),
    ] {
        let out = ar_in(dir.path(), args);
        let stderr = String::from_utf8_lossy(&out.stderr);
        assert_eq!(out.status.code(), Some(2), "{args:?}: {stderr}");
        assert!(stderr.contains(message), "{args:?}: {stderr}");
        assert!(stderr.contains("Usage: ar "), "{args:?}: {stderr}");
        assert!(!stderr.contains("panicked"), "{args:?}: {stderr}");
        assert!(out.stdout.is_empty(), "{args:?}");
    }
    assert!(fs::read_dir(dir.path()).unwrap().next().is_none());
}

// -q takes a file name that is not UTF-8, as every other mode does: its
// operands used to be declared as text, and such a name was refused.
#[cfg(unix)]
#[test]
fn test_ar_quick_append_takes_a_non_utf8_name() {
    let dir = plib::tmp::TempDir::new().unwrap();
    let name: &[u8] = b"f\xff.o";
    if plib::testing::create_non_utf8(dir.path(), name, |p| fs::write(p, "x\n")).is_none() {
        return;
    }
    let out = Command::new(env!("CARGO_BIN_EXE_ar"))
        .args(["-q", "-c", "q.a"])
        .arg(plib::testing::os_bytes(name))
        .current_dir(dir.path())
        .output()
        .expect("run ar");
    assert!(
        out.status.success(),
        "{}",
        String::from_utf8_lossy(&out.stderr)
    );
    let bytes = fs::read(dir.path().join("q.a")).unwrap();
    let archive = object::read::archive::ArchiveFile::parse(&*bytes).unwrap();
    let member = archive.members().next().unwrap().unwrap();
    assert_eq!(member.name(), name);
    assert_eq!(member.data(&*bytes).unwrap(), b"x\n");
}

/// A directory holding three text files and the archive `base.a` of the
/// first two.
#[cfg(unix)]
fn ar_text_dir() -> plib::tmp::TempDir {
    let dir = plib::tmp::TempDir::new().unwrap();
    for (name, text) in [
        ("a.txt", "alpha\n"),
        ("b.txt", "bravo\n"),
        ("c.txt", "charlie\n"),
    ] {
        fs::write(dir.path().join(name), text).unwrap();
    }
    ar_in_ok(dir.path(), &["-rc", "base.a", "a.txt", "b.txt"]);
    dir
}

// XCU 1.1.1.4, Table 1-1: writing a file whose name is a symbolic link is
// done "as if the target of the symbolic link ... had been named". The
// archive is replaced by renaming a new file over it, and the rename used to
// land on the link: the link became a regular file and the archive it named
// was left as it had been.
#[cfg(unix)]
#[test]
fn test_ar_writes_through_a_symlink_to_the_archive() {
    use std::os::unix::fs::symlink;
    let dir = ar_text_dir();
    let at = |name: &str| dir.path().join(name);
    let is_link = |name: &str| {
        fs::symlink_metadata(at(name))
            .unwrap()
            .file_type()
            .is_symlink()
    };

    // A link beside the archive.
    symlink("base.a", at("link.a")).unwrap();
    ar_in_ok(dir.path(), &["-d", "link.a", "a.txt"]);
    assert!(is_link("link.a"));
    assert_eq!(ar_in_ok(dir.path(), &["-t", "base.a"]), b"b.txt\n");

    // A link in another directory, to a relative name, through a second link.
    fs::create_dir(at("sub")).unwrap();
    symlink("../link.a", at("sub/far.a")).unwrap();
    ar_in_ok(dir.path(), &["-q", "sub/far.a", "c.txt"]);
    assert!(is_link("sub/far.a") && is_link("link.a"));
    assert_eq!(ar_in_ok(dir.path(), &["-t", "base.a"]), b"b.txt\nc.txt\n");

    // A link to an absolute name.
    symlink(at("base.a"), at("abs.a")).unwrap();
    ar_in_ok(dir.path(), &["-r", "abs.a", "a.txt"]);
    assert!(is_link("abs.a"));
    assert_eq!(
        ar_in_ok(dir.path(), &["-t", "base.a"]),
        b"b.txt\nc.txt\na.txt\n"
    );

    // A link to a file that does not exist: the file is created.
    symlink("new.a", at("dangling.a")).unwrap();
    ar_in_ok(dir.path(), &["-rc", "dangling.a", "a.txt"]);
    assert!(is_link("dangling.a"));
    assert!(!is_link("new.a"));
    assert_eq!(ar_in_ok(dir.path(), &["-t", "new.a"]), b"a.txt\n");

    // Links that lead nowhere are an error, not a hang.
    symlink("loop2.a", at("loop1.a")).unwrap();
    symlink("loop1.a", at("loop2.a")).unwrap();
    let out = ar_in(dir.path(), &["-rc", "loop1.a", "a.txt"]);
    assert!(!out.status.success());
    assert!(String::from_utf8_lossy(&out.stderr).starts_with("ar: loop1.a: "));
    assert!(is_link("loop1.a") && is_link("loop2.a"));

    // So are a link to something that is no file, and one into a directory
    // that does not exist; neither leaves anything behind.
    symlink("sub", at("todir.a")).unwrap();
    symlink("nodir/new.a", at("nowhere.a")).unwrap();
    for name in ["todir.a", "nowhere.a"] {
        let out = ar_in(dir.path(), &["-rc", name, "a.txt"]);
        assert!(!out.status.success(), "{name}");
        let stderr = String::from_utf8_lossy(&out.stderr);
        assert!(
            stderr.starts_with(&format!("ar: {name}: ")),
            "{name}: {stderr}"
        );
        assert!(is_link(name), "{name}");
    }
    assert!(!at("nodir").exists());
    let in_sub: Vec<_> = fs::read_dir(at("sub"))
        .unwrap()
        .map(|e| e.unwrap().file_name())
        .collect();
    assert_eq!(in_sub, ["far.a"]);
}

// Table 1-1 again: an existing regular file is written with its permission
// bits unchanged -- which for a file without write permission means it is
// not written. Replacing by rename needs only the directory's permission,
// and a read-only archive used to be modified all the same.
#[cfg(unix)]
#[test]
fn test_ar_refuses_an_archive_it_may_not_write() {
    use std::os::unix::fs::PermissionsExt;
    let dir = ar_text_dir();
    let archive = dir.path().join("base.a");
    fs::set_permissions(&archive, fs::Permissions::from_mode(0o444)).unwrap();
    if fs::OpenOptions::new().write(true).open(&archive).is_ok() {
        // The superuser writes what it likes.
        return;
    }
    let before = fs::read(&archive).unwrap();

    for args in [
        &["-d", "base.a", "a.txt"][..],
        &["-q", "base.a", "c.txt"],
        &["-r", "base.a", "c.txt"],
        &["-m", "base.a", "a.txt"],
        &["-t", "-s", "base.a"],
    ] {
        let out = ar_in(dir.path(), args);
        assert!(!out.status.success(), "{args:?}");
        assert!(
            String::from_utf8_lossy(&out.stderr).ends_with("ar: base.a: Permission denied\n"),
            "{args:?}: {}",
            String::from_utf8_lossy(&out.stderr)
        );
        assert_eq!(fs::read(&archive).unwrap(), before, "{args:?}");
        let mode = fs::metadata(&archive).unwrap().permissions().mode();
        assert_eq!(mode & 0o777, 0o444, "{args:?}");
    }
    // Reading it is no trouble.
    assert_eq!(ar_in_ok(dir.path(), &["-t", "base.a"]), b"a.txt\nb.txt\n");

    // Nothing was left beside it.
    let mut names: Vec<_> = fs::read_dir(dir.path())
        .unwrap()
        .map(|e| e.unwrap().file_name().into_string().unwrap())
        .collect();
    names.sort();
    assert_eq!(names, ["a.txt", "b.txt", "base.a", "c.txt"]);
}

// The archive is replaced whole, by a rename: a reader sees the old archive
// or the new one and never part of one. The price is that the name is given
// a new file, so another hard link to the old one keeps the old contents,
// and the archive's mode is carried over to the new file.
#[cfg(unix)]
#[test]
fn test_ar_replaces_the_archive_keeping_its_mode() {
    use std::os::unix::fs::PermissionsExt;
    let dir = ar_text_dir();
    let archive = dir.path().join("base.a");
    fs::set_permissions(&archive, fs::Permissions::from_mode(0o640)).unwrap();
    fs::hard_link(&archive, dir.path().join("other.a")).unwrap();

    ar_in_ok(dir.path(), &["-d", "base.a", "a.txt"]);
    assert_eq!(ar_in_ok(dir.path(), &["-t", "base.a"]), b"b.txt\n");
    let mode = fs::metadata(&archive).unwrap().permissions().mode();
    assert_eq!(mode & 0o7777, 0o640);
    assert_eq!(ar_in_ok(dir.path(), &["-t", "other.a"]), b"a.txt\nb.txt\n");
}

// A file name is bytes, and ar writes it as it is. One that is not UTF-8
// used to come out with U+FFFD in place of the bytes that were not, so that
// what `ar -t` printed was not the member's name and could not be given
// back as an operand.
#[cfg(unix)]
#[test]
fn test_ar_writes_a_non_utf8_name_as_its_bytes() {
    let dir = plib::tmp::TempDir::new().unwrap();
    let name: &[u8] = b"f\xff.o";
    if plib::testing::create_non_utf8(dir.path(), name, |p| fs::write(p, "x\n")).is_none() {
        return;
    }
    let run = |args: &[&str], with_name: bool| {
        let mut command = Command::new(env!("CARGO_BIN_EXE_ar"));
        command
            .args(args)
            .current_dir(dir.path())
            .env("LC_ALL", "C");
        if with_name {
            command.arg(plib::testing::os_bytes(name));
        }
        let out = command.output().expect("run ar");
        assert!(
            out.status.success() && out.stderr.is_empty(),
            "{args:?}: {}",
            String::from_utf8_lossy(&out.stderr)
        );
        out.stdout
    };

    assert_eq!(run(&["-rcv", "n.a"], true), b"a - f\xff.o\n");
    assert_eq!(run(&["-rv", "n.a"], true), b"r - f\xff.o\n");
    assert_eq!(run(&["-t", "n.a"], false), b"f\xff.o\n");
    assert_eq!(run(&["-t", "n.a"], true), b"f\xff.o\n");
    assert!(run(&["-tv", "n.a"], false).ends_with(b" f\xff.o\n"));
    assert_eq!(run(&["-pv", "n.a"], false), b"\n<f\xff.o>\n\nx\n");
    assert_eq!(run(&["-pv", "n.a"], true), b"\n<f\xff.o>\n\nx\n");
    assert_eq!(run(&["-mv", "n.a"], true), b"m - f\xff.o\n");

    let out_dir = dir.path().join("out");
    fs::create_dir(&out_dir).unwrap();
    let extracted = Command::new(env!("CARGO_BIN_EXE_ar"))
        .args(["-xv", "../n.a"])
        .current_dir(&out_dir)
        .output()
        .expect("run ar");
    assert_eq!(extracted.stdout, b"x - f\xff.o\n");
    assert_eq!(
        fs::read(out_dir.join(plib::testing::os_bytes(name))).unwrap(),
        b"x\n"
    );

    assert_eq!(run(&["-dv", "n.a"], true), b"d - f\xff.o\n");
    assert_eq!(run(&["-t", "n.a"], false), b"");
}

// POSIX STDOUT, 84487-84491 and 84516-84519: the name -t and -x -v write is
// "the operand specified on the command line, if file operands were
// specified", and the member's name only when there were none. They wrote
// the member's name in both cases, where -p -v, -d -v and -r -v already
// wrote the operand.
#[cfg(unix)]
#[test]
fn test_ar_list_and_extract_name_the_operand() {
    let dir = ar_text_dir();
    assert_eq!(
        ar_in_ok(dir.path(), &["-t", "base.a", "./a.txt", "sub/dir/b.txt"]),
        b"./a.txt\nsub/dir/b.txt\n"
    );
    let long = String::from_utf8(ar_in_ok(dir.path(), &["-tv", "base.a", "./b.txt"])).unwrap();
    assert!(long.ends_with(" ./b.txt\n"), "{long}");
    assert!(long.starts_with("rw-"), "{long}");

    let out_dir = dir.path().join("out");
    fs::create_dir(&out_dir).unwrap();
    assert_eq!(
        ar_in_ok(
            &out_dir,
            &["-xv", "../base.a", "./a.txt", "elsewhere/b.txt"]
        ),
        b"x - ./a.txt\nx - elsewhere/b.txt\n"
    );
    // The files are created in the current directory under the members'
    // names, whatever path the operand had.
    assert_eq!(fs::read(out_dir.join("a.txt")).unwrap(), b"alpha\n");
    assert_eq!(fs::read(out_dir.join("b.txt")).unwrap(), b"bravo\n");
    assert!(!out_dir.join("elsewhere").exists());

    // Without operands, the members' names.
    assert_eq!(ar_in_ok(dir.path(), &["-t", "base.a"]), b"a.txt\nb.txt\n");
    assert_eq!(
        ar_in_ok(&out_dir, &["-xv", "../base.a"]),
        b"x - a.txt\nx - b.txt\n"
    );
}

// A GNU thin archive ("!<thin>") holds the names of its members and not
// their contents. ar does not read that format, and says so: it used to
// take each member for an empty file -- listing it with size 0, printing
// nothing for it, and on any change rewriting the archive as an ordinary
// one made of empty members, all with exit status 0.
#[test]
fn test_ar_refuses_a_thin_archive() {
    let dir = plib::tmp::TempDir::new().unwrap();
    fs::write(dir.path().join("a.txt"), "alpha\n").unwrap();
    // A thin archive of one member, a.txt, as GNU `ar rcT` writes it.
    let mut thin = b"!<thin>\n".to_vec();
    thin.extend(b"a.txt/          0           0     0     644     6         `\n");
    fs::write(dir.path().join("thin.a"), &thin).unwrap();

    for args in [
        &["-t", "thin.a"][..],
        &["-tv", "thin.a"],
        &["-p", "thin.a"],
        &["-x", "thin.a"],
        &["-d", "thin.a", "a.txt"],
        &["-m", "thin.a", "a.txt"],
        &["-q", "thin.a", "a.txt"],
        &["-r", "thin.a", "a.txt"],
        &["-ts", "thin.a"],
    ] {
        let out = ar_in(dir.path(), args);
        assert_eq!(out.status.code(), Some(1), "{args:?}");
        assert_eq!(
            String::from_utf8_lossy(&out.stderr),
            "ar: thin.a: thin archives are not supported\n",
            "{args:?}"
        );
        assert!(out.stdout.is_empty(), "{args:?}");
        assert_eq!(
            fs::read(dir.path().join("thin.a")).unwrap(),
            thin,
            "{args:?}"
        );
    }
}

// A diagnostic about a file names the file and gives the system's reason
// for the failure, as every other utility does. Failures used to be
// reported without the name ("ar: Permission denied (os error 13)") --
// useless after `ar -r lib.a *.o` -- and with Rust's "(os error N)" on the
// end; and a file that is not an archive was reported in a parser's words.
#[cfg(unix)]
#[test]
fn test_ar_diagnostics_name_the_file_and_the_reason() {
    use std::os::unix::fs::PermissionsExt;
    let dir = ar_text_dir();
    let at = |name: &str| dir.path().join(name);
    let stderr_of = |args: &[&str]| {
        let out = ar_in(dir.path(), args);
        assert_eq!(out.status.code(), Some(1), "{args:?}");
        String::from_utf8(out.stderr).unwrap()
    };

    // Not archives.
    fs::write(at("junk.a"), "not an archive\n").unwrap();
    fs::write(at("empty.a"), "").unwrap();
    for name in ["junk.a", "empty.a"] {
        for mode in ["-t", "-q", "-r"] {
            assert_eq!(
                stderr_of(&[mode, name, "a.txt"]),
                format!("ar: {name}: file format not recognized\n"),
                "{mode} {name}"
            );
        }
        assert!(
            fs::read(at(name)).unwrap().len() < 20,
            "{name} was rewritten"
        );
    }
    // An archive cut short in the middle of a member.
    let whole = fs::read(at("base.a")).unwrap();
    fs::write(at("cut.a"), &whole[..whole.len() - 10]).unwrap();
    assert_eq!(
        stderr_of(&["-t", "cut.a"]),
        "ar: cut.a: malformed archive\n"
    );

    // No such archive, for the modes that do not create one; a directory.
    for mode in ["-t", "-p", "-x", "-d", "-m"] {
        assert_eq!(
            stderr_of(&[mode, "nosuch.a"]),
            "ar: nosuch.a: No such file or directory\n",
            "{mode}"
        );
    }
    fs::create_dir(at("dir.a")).unwrap();
    for mode in ["-t", "-q", "-r"] {
        assert_eq!(
            stderr_of(&[mode, "dir.a", "a.txt"]),
            "ar: dir.a: not an ordinary file\n",
            "{mode}"
        );
    }

    // Files the user may not read, and a directory that cannot be written.
    fs::copy(at("base.a"), at("secret.a")).unwrap();
    fs::copy(at("a.txt"), at("secret.o")).unwrap();
    for name in ["secret.a", "secret.o"] {
        fs::set_permissions(at(name), fs::Permissions::from_mode(0o000)).unwrap();
    }
    if fs::read(at("secret.a")).is_ok() {
        // The superuser reads and writes what it likes.
        return;
    }
    for mode in ["-t", "-q", "-r"] {
        assert_eq!(
            stderr_of(&[mode, "secret.a", "a.txt"]),
            "ar: secret.a: Permission denied\n",
            "{mode}"
        );
    }
    for mode in ["-q", "-r"] {
        assert_eq!(
            stderr_of(&[mode, "base.a", "a.txt", "secret.o"]),
            "ar: secret.o: Permission denied\n",
            "{mode}"
        );
    }
    let closed = at("closed");
    fs::create_dir(&closed).unwrap();
    fs::set_permissions(&closed, fs::Permissions::from_mode(0o555)).unwrap();
    let out = ar_in(&closed, &["-x", "../base.a", "a.txt"]);
    assert_eq!(
        String::from_utf8_lossy(&out.stderr),
        "ar: a.txt: Permission denied\n"
    );
    assert_eq!(out.status.code(), Some(1));
    fs::set_permissions(&closed, fs::Permissions::from_mode(0o755)).unwrap();
}

// -C: "Prevent extracted files from replacing like-named files in the file
// system." The name was looked up and the file then created, as two steps:
// a file appearing in between was truncated all the same, and the lookup
// followed links, so that a link to nowhere counted as no file and its
// target was created through it. The file is now created only if the name
// is free, in one step.
#[cfg(unix)]
#[test]
fn test_ar_extract_no_replace_leaves_what_is_there() {
    use std::os::unix::fs::symlink;
    let dir = ar_text_dir();
    let out = dir.path().join("out");
    fs::create_dir(&out).unwrap();
    fs::write(out.join("a.txt"), "mine\n").unwrap();
    symlink("../target", out.join("b.txt")).unwrap();

    assert_eq!(ar_in_ok(&out, &["-x", "-C", "-v", "../base.a"]), b"");
    assert_eq!(fs::read(out.join("a.txt")).unwrap(), b"mine\n");
    assert!(fs::symlink_metadata(out.join("b.txt"))
        .unwrap()
        .file_type()
        .is_symlink());
    assert!(!dir.path().join("target").exists());

    // A name that is free is extracted, and reported.
    fs::remove_file(out.join("a.txt")).unwrap();
    assert_eq!(ar_in_ok(&out, &["-xCv", "../base.a"]), b"x - a.txt\n");
    assert_eq!(fs::read(out.join("a.txt")).unwrap(), b"alpha\n");

    // Without -C the file is replaced.
    fs::write(out.join("a.txt"), "mine\n").unwrap();
    assert_eq!(
        ar_in_ok(&out, &["-xv", "../base.a", "a.txt"]),
        b"x - a.txt\n"
    );
    assert_eq!(fs::read(out.join("a.txt")).unwrap(), b"alpha\n");
}

/// The names in the symbol table of the archive `path`; `None` when it has
/// no table.
fn ar_index_of(path: &std::path::Path) -> Option<Vec<String>> {
    let bytes = fs::read(path).unwrap();
    let archive = object::read::archive::ArchiveFile::parse(&*bytes).unwrap();
    let symbols = archive.symbols().unwrap()?;
    Some(
        symbols
            .map(|s| String::from_utf8_lossy(s.unwrap().name()).into_owned())
            .collect(),
    )
}

// -s: "Force the regeneration of the archive symbol table even if ar is not
// invoked with an option that modifies the archive contents", for an
// archive whose table was stripped or never written. With -p and no file
// operands the archive was printed and the table left as it was: that
// branch returned before reaching the regeneration.
#[test]
fn test_ar_s_regenerates_the_symbol_table() {
    let lib1: &[u8] = include_bytes!("lib1.o");
    let dir = plib::tmp::TempDir::new().unwrap();
    // An archive of an object file with no symbol table, as another tool
    // may leave it.
    let without_table = |name: &str| {
        let path = dir.path().join(name);
        let file = fs::File::create(&path).unwrap();
        let mut builder = ar::Builder::new(file);
        let header = ar::Header::new(b"lib1.o".to_vec(), lib1.len() as u64);
        builder.append(&header, lib1).unwrap();
        path
    };
    let expected = ["factorial", "lib1_init", "print_factorial"];

    for (name, args) in [
        ("p.a", &["-p", "-s", "p.a"][..]),
        ("p1.a", &["-ps", "p1.a", "lib1.o"]),
        ("t.a", &["-ts", "t.a"]),
        ("t1.a", &["-t", "-s", "t1.a", "lib1.o"]),
        ("x.a", &["-xs", "x.a"]),
    ] {
        let path = without_table(name);
        assert_eq!(ar_index_of(&path), None, "{name}");
        let out = ar_in(dir.path(), args);
        assert!(out.status.success(), "{args:?}");
        let mut index = ar_index_of(&path).unwrap_or_else(|| panic!("{args:?}: no table"));
        index.sort();
        assert_eq!(index, expected, "{args:?}");
    }

    // Without -s a mode that only reads leaves the archive alone.
    let path = without_table("plain.a");
    let before = fs::read(&path).unwrap();
    ar_in_ok(dir.path(), &["-t", "plain.a"]);
    assert_eq!(fs::read(&path).unwrap(), before);
}

// A symbol's name is bytes, like a file's, and the symbol table lists it
// whatever they are. One that is not UTF-8 used to be left out of the
// table, so that nothing could be resolved to it through the archive.
#[test]
fn test_ar_indexes_a_symbol_whose_name_is_not_utf8() {
    // lib1.o with one byte of its string table changed. The name
    // "factorial" is stored as the tail of "print_factorial", so the one
    // byte renames both symbols.
    let mut object = include_bytes!("lib1.o").to_vec();
    let at = object
        .windows(10)
        .position(|w| w == b"factorial\0")
        .expect("the symbol's name");
    object[at + 1] = 0xff;
    let renamed: &[u8] = b"f\xffctorial";

    let dir = plib::tmp::TempDir::new().unwrap();
    fs::write(dir.path().join("odd.o"), &object).unwrap();
    ar_in_ok(dir.path(), &["-rc", "odd.a", "odd.o"]);

    let bytes = fs::read(dir.path().join("odd.a")).unwrap();
    let archive = object::read::archive::ArchiveFile::parse(&*bytes).unwrap();
    let mut index: Vec<Vec<u8>> = archive
        .symbols()
        .unwrap()
        .expect("a symbol table")
        .map(|s| s.unwrap().name().to_vec())
        .collect();
    index.sort();
    assert_eq!(index, [renamed, b"lib1_init", b"print_f\xffctorial"]);

    // strip regenerates the table, and keeps it.
    let strip = Command::new(env!("CARGO_BIN_EXE_strip"))
        .arg(dir.path().join("odd.a"))
        .output()
        .expect("run strip");
    assert!(
        strip.status.success(),
        "{}",
        String::from_utf8_lossy(&strip.stderr)
    );
    let bytes = fs::read(dir.path().join("odd.a")).unwrap();
    let archive = object::read::archive::ArchiveFile::parse(&*bytes).unwrap();
    assert!(archive
        .symbols()
        .unwrap()
        .expect("a symbol table")
        .any(|s| s.unwrap().name() == renamed));
}

// A file operand that names no member is reported, and the rest of the
// operands are still dealt with; the exit status says an error occurred.
// -p did that already. -t and -x stopped at the first such operand, leaving
// the members named after it unlisted or unextracted.
#[cfg(unix)]
#[test]
fn test_ar_carries_on_past_an_operand_not_in_the_archive() {
    let dir = ar_text_dir();
    let missing = "ar: nosuch.o: not found in archive\n";
    let run = |cwd: &std::path::Path, args: &[&str]| {
        let out = ar_in(cwd, args);
        assert_eq!(out.status.code(), Some(1), "{args:?}");
        assert_eq!(String::from_utf8_lossy(&out.stderr), missing, "{args:?}");
        out.stdout
    };

    assert_eq!(
        run(dir.path(), &["-t", "base.a", "a.txt", "nosuch.o", "b.txt"]),
        b"a.txt\nb.txt\n"
    );
    assert_eq!(
        run(dir.path(), &["-p", "base.a", "nosuch.o", "b.txt"]),
        b"bravo\n"
    );
    let out_dir = dir.path().join("out");
    fs::create_dir(&out_dir).unwrap();
    assert_eq!(
        run(
            &out_dir,
            &["-xv", "../base.a", "nosuch.o", "a.txt", "b.txt"]
        ),
        b"x - a.txt\nx - b.txt\n"
    );
    assert_eq!(fs::read(out_dir.join("b.txt")).unwrap(), b"bravo\n");

    // -m changes the archive, and changes nothing when an operand is wrong.
    let before = fs::read(dir.path().join("base.a")).unwrap();
    assert_eq!(run(dir.path(), &["-m", "base.a", "a.txt", "nosuch.o"]), b"");
    assert_eq!(fs::read(dir.path().join("base.a")).unwrap(), before);
    let out = ar_in(dir.path(), &["-m", "-a", "nosuch.o", "base.a", "a.txt"]);
    assert_eq!(String::from_utf8_lossy(&out.stderr), missing);
    assert_eq!(fs::read(dir.path().join("base.a")).unwrap(), before);
}

/// A member header: `name` in the 16-byte name field, then the date, user
/// ID, group ID and mode fields as given, and the size of `data`.
fn ar_raw_member(name: &str, fields: [&str; 4], data: &[u8]) -> Vec<u8> {
    let [date, uid, gid, mode] = fields;
    let mut member = format!(
        "{name:<16}{date:<12}{uid:<6}{gid:<6}{mode:<8}{:<10}`\n",
        data.len()
    )
    .into_bytes();
    member.extend(data);
    if data.len() % 2 == 1 {
        member.push(b'\n');
    }
    member
}

// A header's date, owner and mode may be left blank: some archivers write
// them so, and GNU ar reads a blank field as zero. Such an archive used to
// be refused whole as "invalid archive format". A field that holds
// something other than a number is still a malformed archive.
#[test]
fn test_ar_reads_blank_header_fields_as_zero() {
    let dir = plib::tmp::TempDir::new().unwrap();
    let mut blank = b"!<arch>\n".to_vec();
    blank.extend(ar_raw_member("x.txt/", ["", "", "", ""], b"hello\n"));
    blank.extend(ar_raw_member("y.txt/", ["12", "", "34", "644"], b"world\n"));
    fs::write(dir.path().join("blank.a"), &blank).unwrap();

    assert_eq!(ar_in_ok(dir.path(), &["-t", "blank.a"]), b"x.txt\ny.txt\n");
    assert_eq!(ar_in_ok(dir.path(), &["-p", "blank.a"]), b"hello\nworld\n");
    let out = Command::new(env!("CARGO_BIN_EXE_ar"))
        .args(["-tv", "blank.a"])
        .current_dir(dir.path())
        .env("LC_ALL", "C")
        .env("TZ", "UTC0")
        .output()
        .expect("run ar");
    let long = String::from_utf8_lossy(&out.stdout);
    let lines: Vec<&str> = long.lines().collect();
    assert_eq!(lines.len(), 2, "{long}");
    assert!(
        lines[0].starts_with("--------- 0/0 6 ") && lines[0].ends_with(" x.txt"),
        "{long}"
    );
    assert!(
        lines[1].starts_with("rw-r--r-- 0/34 6 ") && lines[1].ends_with(" y.txt"),
        "{long}"
    );
    // The dates, where TZ is known to be honoured: a blank date is the
    // Epoch, and 12 is twelve seconds after it.
    #[cfg(unix)]
    assert_eq!(
        long,
        "--------- 0/0 6 Jan  1 00:00 1970 x.txt\n\
         rw-r--r-- 0/34 6 Jan  1 00:00 1970 y.txt\n"
    );

    // Rewritten, the blanks are zeros.
    ar_in_ok(dir.path(), &["-m", "blank.a", "x.txt"]);
    let rewritten = fs::read(dir.path().join("blank.a")).unwrap();
    let text = String::from_utf8_lossy(&rewritten);
    assert!(text.contains("x.txt/          0           0     0     0       6         `\n"));

    let mut garbage = b"!<arch>\n".to_vec();
    garbage.extend(ar_raw_member("x.txt/", ["0", "zz", "0", "644"], b"hello\n"));
    fs::write(dir.path().join("garbage.a"), &garbage).unwrap();
    let out = ar_in(dir.path(), &["-t", "garbage.a"]);
    assert_eq!(out.status.code(), Some(1));
    assert_eq!(
        String::from_utf8_lossy(&out.stderr),
        "ar: garbage.a: malformed archive\n"
    );
}

// -u: "files in the archive shall be replaced only if the corresponding file
// has a modification time that is at least as new as the modification time
// of the file in the archive." Older is left; as new and newer are
// replaced; a file not in the archive is added whatever its age.
#[test]
fn test_ar_update_replaces_only_what_is_not_older() {
    use std::time::{Duration, SystemTime};
    let dir = plib::tmp::TempDir::new().unwrap();
    let archived = SystemTime::UNIX_EPOCH + Duration::from_secs(1_700_000_000);
    let write = |name: &str, text: &str, mtime: SystemTime| {
        let path = dir.path().join(name);
        fs::write(&path, text).unwrap();
        fs::File::options()
            .write(true)
            .open(&path)
            .unwrap()
            .set_modified(mtime)
            .unwrap();
    };
    write("a.txt", "first\n", archived);
    ar_in_ok(dir.path(), &["-rc", "u.a", "a.txt"]);

    write("a.txt", "older\n", archived - Duration::from_secs(60));
    assert_eq!(
        ar_in_ok(dir.path(), &["-r", "-u", "-v", "u.a", "a.txt"]),
        b""
    );
    assert_eq!(ar_in_ok(dir.path(), &["-p", "u.a"]), b"first\n");

    write("a.txt", "same age\n", archived);
    assert_eq!(
        ar_in_ok(dir.path(), &["-ruv", "u.a", "a.txt"]),
        b"r - a.txt\n"
    );
    assert_eq!(ar_in_ok(dir.path(), &["-p", "u.a"]), b"same age\n");

    write("a.txt", "newer\n", archived + Duration::from_secs(60));
    write("b.txt", "added\n", archived - Duration::from_secs(3600));
    assert_eq!(
        ar_in_ok(dir.path(), &["-ruv", "u.a", "a.txt", "b.txt"]),
        b"r - a.txt\na - b.txt\n"
    );
    assert_eq!(ar_in_ok(dir.path(), &["-p", "u.a"]), b"newer\nadded\n");

    // Without -u the older file replaces the newer member.
    write(
        "a.txt",
        "older still\n",
        archived - Duration::from_secs(120),
    );
    ar_in_ok(dir.path(), &["-r", "u.a", "a.txt"]);
    assert_eq!(
        ar_in_ok(dir.path(), &["-p", "u.a", "a.txt"]),
        b"older still\n"
    );
}

// Members may share a name: -q appends without looking. "Each file and
// posname operand shall match only the first file in the archive having a
// name that is the same as the last component of the operand" (84382-84383).
#[test]
fn test_ar_operand_matches_the_first_member_of_its_name() {
    let dir = plib::tmp::TempDir::new().unwrap();
    let at = |name: &str| dir.path().join(name);
    fs::write(at("a.txt"), "first\n").unwrap();
    fs::write(at("b.txt"), "between\n").unwrap();
    ar_in_ok(dir.path(), &["-qc", "d.a", "a.txt", "b.txt"]);
    fs::write(at("a.txt"), "second\n").unwrap();
    ar_in_ok(dir.path(), &["-q", "d.a", "a.txt"]);

    assert_eq!(
        ar_in_ok(dir.path(), &["-t", "d.a"]),
        b"a.txt\nb.txt\na.txt\n"
    );
    assert_eq!(ar_in_ok(dir.path(), &["-t", "d.a", "a.txt"]), b"a.txt\n");
    assert_eq!(ar_in_ok(dir.path(), &["-p", "d.a", "a.txt"]), b"first\n");

    let out = at("out");
    fs::create_dir(&out).unwrap();
    ar_in_ok(&out, &["-x", "../d.a", "a.txt"]);
    assert_eq!(fs::read(out.join("a.txt")).unwrap(), b"first\n");

    // A posname is the first of its name too: this lands after the first
    // a.txt, ahead of b.txt.
    fs::write(at("c.txt"), "new\n").unwrap();
    ar_in_ok(dir.path(), &["-r", "-a", "a.txt", "d.a", "c.txt"]);
    assert_eq!(
        ar_in_ok(dir.path(), &["-t", "d.a"]),
        b"a.txt\nc.txt\nb.txt\na.txt\n"
    );

    // -d takes the first and leaves the second.
    ar_in_ok(dir.path(), &["-d", "d.a", "a.txt"]);
    assert_eq!(
        ar_in_ok(dir.path(), &["-t", "d.a"]),
        b"c.txt\nb.txt\na.txt\n"
    );
    assert_eq!(ar_in_ok(dir.path(), &["-p", "d.a", "a.txt"]), b"second\n");
}
