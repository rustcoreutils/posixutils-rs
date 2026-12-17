//
// Copyright (c) 2024-2026 Jeff Garzik
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//

mod bytes;
mod debhelper;
mod debian_perl;
mod newermt;
mod quit;
mod race;

use std::fs::{remove_file, File};
use std::io::Write;
use std::process::{Command, Stdio};

use plib::testing::{get_binary_path, run_test, run_test_with_checker, TestPlan};
use plib::tmp::{tempdir, TempDir};

fn run_test_find(
    args: &[&str],
    expected_output: &str,
    expected_error: &str,
    expected_exit_code: i32,
) {
    let str_args: Vec<String> = args.iter().map(|s| String::from(*s)).collect();

    run_test(TestPlan {
        cmd: String::from("find"),
        args: str_args,
        stdin_data: String::new(),
        expected_out: String::from(expected_output),
        expected_err: String::from(expected_error),
        expected_exit_code,
    });
}

/// Run find and compare outputs after sorting lines (for order-independent comparison)
fn run_test_find_sorted(
    args: &[&str],
    expected_lines: &[&str],
    expected_error: &str,
    expected_exit_code: i32,
) {
    run_test_find_sorted_env(
        args,
        &[],
        expected_lines,
        expected_error,
        expected_exit_code,
    );
}

/// Like [`run_test_find_sorted`] but with extra environment variables for the
/// child process. Used to pin `LC_ALL=C` for tests whose `-name` bracket ranges
/// (`[a-z]`) are otherwise `LC_COLLATE`-sensitive: `find` matches via libc
/// `fnmatch(3)`, and a UTF-8 locale on some libc implementations (notably the
/// BSD libc on macOS) collates uppercase letters into the `a`–`z` range. Pinning
/// the C locale gives the deterministic, portable ASCII semantics these tests
/// document.
fn run_test_find_sorted_env(
    args: &[&str],
    env: &[(&str, &str)],
    expected_lines: &[&str],
    expected_error: &str,
    expected_exit_code: i32,
) {
    let find_path = get_binary_path("find");

    let mut command = Command::new(&find_path);
    command.args(args).stdin(Stdio::null());
    for (key, value) in env {
        command.env(key, value);
    }
    let output = command.output().expect("failed to execute find");

    let actual_stdout = String::from_utf8_lossy(&output.stdout);
    let actual_stderr = String::from_utf8_lossy(&output.stderr);
    let actual_exit_code = output.status.code().unwrap_or(-1);

    // Sort actual output lines
    let mut actual_lines: Vec<&str> = actual_stdout.lines().collect();
    actual_lines.sort();

    // Sort expected lines
    let mut expected_sorted: Vec<&str> = expected_lines.to_vec();
    expected_sorted.sort();

    assert_eq!(
        actual_lines, expected_sorted,
        "stdout mismatch (sorted comparison)"
    );
    assert_eq!(actual_stderr, expected_error, "stderr mismatch");
    assert_eq!(actual_exit_code, expected_exit_code, "exit code mismatch");
}

#[test]
fn find_size_test() {
    let project_root = env!("CARGO_MANIFEST_DIR");
    let test_dir = format!("{}/tests/find/other", project_root);
    let args = [&test_dir, "-size", "+4"];

    // The different result of the command is due to a feature of the linux and macos operating systems,
    // namely the use of different file systems (ext4 on linux and APFS on macos).
    // Therefore, the size of folders differs depending on the operating system.
    #[cfg(not(target_os = "macos"))]
    let expected_output = format!("{}\n{}/file1.txt\n", test_dir, test_dir);

    #[cfg(target_os = "macos")]
    let expected_output = format!("{}/file1.txt\n", test_dir);

    run_test_find(&args, &expected_output, "", 0)
}

#[test]
fn find_name_test() {
    let project_root = env!("CARGO_MANIFEST_DIR");
    let test_dir = format!("{}/tests/find/other", project_root);
    let args = [&test_dir, "-name", "empty_file.txt"];

    let expected_output = format!("{}/empty_file.txt\n", test_dir);

    run_test_find(&args, &expected_output, "", 0)
}

#[test]
fn find_type_test() {
    let project_root = env!("CARGO_MANIFEST_DIR");
    let test_dir = format!("{}/tests/find/other", project_root);
    let args: [&str; 3] = [&test_dir, "-type", "f"];

    let file1 = format!("{}/empty_file.txt", test_dir);
    let file2 = format!("{}/file with space.txt", test_dir);
    let file3 = format!("{}/file1.txt", test_dir);
    let file4 = format!("{}/rust_file.rs", test_dir);

    run_test_find_sorted(&args, &[&file1, &file2, &file3, &file4], "", 0)
}

// `-mtime n` is true when "the file modification time subtracted from the
// initialization time, divided by 86 400 (with any remainder discarded), is n"
// (POSIX find, OPERANDS, -mtime) -- truncation, not the round-up that `-size`
// uses. `n`, `+n` and `-n` mean exactly, more than, and less than (OPERANDS).
//
// The fixtures under tests/find/other cannot test any of that: they are
// checked in, so their mtime is checkout time and their age is whatever today
// happens to be. Stamp our own instead.
#[test]
fn find_mtime_exact_newer_and_older() {
    let tmp = scratch_dir();
    let dir = tmp.path();

    // An extra hour past each day boundary, so the spawn latency between
    // SystemTime::now() here and find's own initialization time cannot drift a
    // file into the neighbouring bucket.
    let now = std::time::SystemTime::now();
    let mut paths = Vec::new();
    for days in [0_u64, 1, 3, 10] {
        let f = dir.join(format!("d{}", days));
        File::create(&f).unwrap();
        let age = std::time::Duration::from_secs(days * 86400 + 3600);
        if !filetime_set(&f, now - age) {
            eprintln!("skipping: could not set an mtime on this host");
            return;
        }
        paths.push(f.to_string_lossy().into_owned());
    }
    let (d0, d1, d3, d10) = (&paths[0], &paths[1], &paths[2], &paths[3]);
    let ds = dir.to_str().unwrap();

    // Exactly n: each file lands in its own 86400-second bucket, which is what
    // the discarded remainder buys.
    run_test_find_sorted(&[ds, "-type", "f", "-mtime", "0"], &[d0], "", 0);
    run_test_find_sorted(&[ds, "-type", "f", "-mtime", "1"], &[d1], "", 0);
    run_test_find_sorted(&[ds, "-type", "f", "-mtime", "3"], &[d3], "", 0);
    run_test_find_sorted(&[ds, "-type", "f", "-mtime", "10"], &[d10], "", 0);
    // Nothing is 2 days old; an off-by-one in the bucket arithmetic shows here.
    run_test_find_sorted(&[ds, "-type", "f", "-mtime", "2"], &[], "", 0);

    // More than n excludes n itself.
    run_test_find_sorted(&[ds, "-type", "f", "-mtime", "+3"], &[d10], "", 0);
    // Less than n, the comparison no test exercised for any numeric primary.
    run_test_find_sorted(&[ds, "-type", "f", "-mtime", "-3"], &[d0, d1], "", 0);

    // The boundary pair POSIX find's EXAMPLES call out: the day
    // boundary and the local timezone play no part, only the 24-hour count.
    run_test_find_sorted(&[ds, "-type", "f", "-mtime", "+0"], &[d1, d3, d10], "", 0);
    run_test_find_sorted(&[ds, "-type", "f", "-mtime", "-1"], &[d0], "", 0);
}

#[test]
fn find_combination_test() {
    let project_root = env!("CARGO_MANIFEST_DIR");
    let test_dir = format!("{}/tests/find/other", project_root);
    let args = [&test_dir, "-size", "+4", "-print", "-size", "+2", "-print"];

    // The different result of the command is due to a feature of the linux and macos operating systems,
    // namely the use of different file systems (ext4 on linux and APFS on macos).
    // Therefore, the size of folders differs depending on the operating system.
    #[cfg(not(target_os = "macos"))]
    let expected_output = format!(
        "{}\n{}\n{}/file1.txt\n{}/file1.txt\n",
        test_dir, test_dir, test_dir, test_dir
    );

    #[cfg(target_os = "macos")]
    let expected_output = format!("{}/file1.txt\n{}/file1.txt\n", test_dir, test_dir);

    run_test_find(&args, &expected_output, "", 0)
}

#[test]
fn find_not_test() {
    let project_root = env!("CARGO_MANIFEST_DIR");
    let test_dir = format!("{}/tests/find/other", project_root);
    let args: [&str; 4] = [&test_dir, "!", "-path", "*.txt"];

    let dir = test_dir.clone();
    let file = format!("{}/rust_file.rs", test_dir);

    run_test_find_sorted(&args, &[&dir, &file], "", 0)
}

#[test]
fn find_or_test() {
    let project_root = env!("CARGO_MANIFEST_DIR");
    let test_dir = format!("{}/tests/find/other", project_root);
    let args: [&str; 6] = [&test_dir, "-path", "*.rs", "-o", "-path", "*.txt"];

    let file1 = format!("{}/empty_file.txt", test_dir);
    let file2 = format!("{}/file with space.txt", test_dir);
    let file3 = format!("{}/file1.txt", test_dir);
    let file4 = format!("{}/rust_file.rs", test_dir);

    run_test_find_sorted(&args, &[&file1, &file2, &file3, &file4], "", 0)
}

#[test]
fn find_and_test() {
    let project_root = env!("CARGO_MANIFEST_DIR");
    let test_dir = format!("{}/tests/find/other", project_root);
    let args = [&test_dir, "-path", "*.txt", "-a", "-size", "+2"];

    let expected_output = format!("{}/file1.txt\n", test_dir);

    run_test_find(&args, &expected_output, "", 0)
}

#[test]
fn find_space_argument_test() {
    let project_root = env!("CARGO_MANIFEST_DIR");
    let test_dir = format!("{}/tests/find/other", project_root);
    let args = [&test_dir, "-name", "file with space.txt"];

    let expected_output = format!("{}/file with space.txt\n", test_dir);

    run_test_find(&args, &expected_output, "", 0)
}

#[test]
fn find_no_user_test() {
    let project_root = env!("CARGO_MANIFEST_DIR");
    let test_dir = format!("{}/tests/find/other", project_root);
    let args = [&test_dir, "-nouser"];

    run_test_find(&args, "", "", 0)
}

#[test]
fn find_no_group_test() {
    let project_root = env!("CARGO_MANIFEST_DIR");
    let test_dir = format!("{}/tests/find/other", project_root);
    let args = [&test_dir, "-nogroup"];

    run_test_find(&args, "", "", 0)
}

#[test]
fn find_x_dev_test() {
    let project_root = env!("CARGO_MANIFEST_DIR");
    let test_dir = format!("{}/tests/find/other", project_root);
    let args: [&str; 2] = [&test_dir, "-xdev"];

    let dir = test_dir.clone();
    let file1 = format!("{}/empty_file.txt", test_dir);
    let file2 = format!("{}/file with space.txt", test_dir);
    let file3 = format!("{}/file1.txt", test_dir);
    let file4 = format!("{}/rust_file.rs", test_dir);

    run_test_find_sorted(&args, &[&dir, &file1, &file2, &file3, &file4], "", 0)
}

#[test]
fn find_perm_test() {
    let project_root = env!("CARGO_MANIFEST_DIR");
    let test_dir = format!("{}/tests/find/other", project_root);
    let args = [&test_dir, "-perm", "777"];

    run_test_find(&args, "", "", 0)
}

#[test]
fn find_links_test() {
    let project_root = env!("CARGO_MANIFEST_DIR");
    let test_dir = format!("{}/tests/find/other", project_root);
    let args: [&str; 3] = [&test_dir, "-links", "1"];

    let file1 = format!("{}/empty_file.txt", test_dir);
    let file2 = format!("{}/file with space.txt", test_dir);
    let file3 = format!("{}/file1.txt", test_dir);
    let file4 = format!("{}/rust_file.rs", test_dir);

    run_test_find_sorted(&args, &[&file1, &file2, &file3, &file4], "", 0)
}

#[test]
fn find_group_test() {
    let project_root = env!("CARGO_MANIFEST_DIR");
    let test_dir = format!("{}/tests/find/other", project_root);
    let args = [&test_dir, "-group", "name"];

    run_test_find(&args, "", "", 0)
}

#[test]
fn find_newer_test() {
    let project_root = env!("CARGO_MANIFEST_DIR");
    let test_dir = format!("{}/tests/find/newer", project_root);
    let path_to_test_file = format!("{}/qwe.txt", test_dir);
    let mut file = File::create(&path_to_test_file).unwrap();
    writeln!(file, "File content").unwrap();
    let args = [&test_dir, "-newer", &path_to_test_file];

    run_test_find(&args, "", "", 0);

    remove_file(&path_to_test_file).unwrap();
}

/// Run find and compare null-delimited output (for -print0 testing)
fn run_test_find_print0_sorted(args: &[&str], expected_paths: &[&str], expected_exit_code: i32) {
    let find_path = get_binary_path("find");

    let output = Command::new(&find_path)
        .args(args)
        .stdin(Stdio::null())
        .output()
        .expect("failed to execute find");

    let actual_exit_code = output.status.code().unwrap_or(-1);

    // Split output on null bytes and filter empty entries
    let mut actual_paths: Vec<&str> = output
        .stdout
        .split(|&b| b == 0)
        .filter_map(|bytes| std::str::from_utf8(bytes).ok())
        .filter(|s| !s.is_empty())
        .collect();
    actual_paths.sort();

    let mut expected_sorted: Vec<&str> = expected_paths.to_vec();
    expected_sorted.sort();

    assert_eq!(
        actual_paths, expected_sorted,
        "stdout mismatch (null-delimited sorted comparison)"
    );
    assert!(
        output.stderr.is_empty(),
        "stderr should be empty: {:?}",
        String::from_utf8_lossy(&output.stderr)
    );
    assert_eq!(actual_exit_code, expected_exit_code, "exit code mismatch");
}

#[test]
fn find_print0_test() {
    let project_root = env!("CARGO_MANIFEST_DIR");
    let test_dir = format!("{}/tests/find/other", project_root);
    let args: [&str; 4] = [&test_dir, "-type", "f", "-print0"];

    let file1 = format!("{}/empty_file.txt", test_dir);
    let file2 = format!("{}/file with space.txt", test_dir);
    let file3 = format!("{}/file1.txt", test_dir);
    let file4 = format!("{}/rust_file.rs", test_dir);

    run_test_find_print0_sorted(&args, &[&file1, &file2, &file3, &file4], 0)
}

#[test]
fn find_print0_with_name_filter() {
    let project_root = env!("CARGO_MANIFEST_DIR");
    let test_dir = format!("{}/tests/find/other", project_root);
    let args = [&test_dir, "-name", "*.txt", "-print0"];

    let file1 = format!("{}/empty_file.txt", test_dir);
    let file2 = format!("{}/file with space.txt", test_dir);
    let file3 = format!("{}/file1.txt", test_dir);

    run_test_find_print0_sorted(&args, &[&file1, &file2, &file3], 0)
}

/// An empty scratch directory of our own, removed with its contents when the
/// returned guard drops -- on a panic too.
///
/// Tests that need one assert over the whole directory, so anything else
/// writing into it breaks them. `mkdtemp` makes a new directory for every
/// call, so neither parallel tests nor concurrent runs can meet in it.
fn scratch_dir() -> TempDir {
    tempdir().expect("create scratch dir")
}

// --- fnmatch / -iname (find-A) ---

/// Create a fresh temp dir with the given files.
fn make_fnmatch_dir(files: &[&str]) -> TempDir {
    let dir = scratch_dir();
    for f in files {
        File::create(dir.path().join(f)).unwrap();
    }
    dir
}

#[test]
fn find_name_bracket_range() {
    // POSIX bracket expression [a-z] must match a single lowercase letter. The
    // range is LC_COLLATE-sensitive, so pin the C locale for portable ASCII
    // semantics (see run_test_find_sorted_env).
    let tmp = make_fnmatch_dir(&["m", "Q", "9", "abc"]);
    let dir = tmp.path();
    let ds = dir.to_str().unwrap();
    let expect = format!("{ds}/m");
    run_test_find_sorted_env(
        &[ds, "-name", "[a-z]"],
        &[("LC_ALL", "C")],
        &[&expect],
        "",
        0,
    );
}

#[test]
fn find_name_bracket_negation() {
    let tmp = make_fnmatch_dir(&["m", "Q", "9"]);
    let dir = tmp.path();
    let ds = dir.to_str().unwrap();
    let e1 = format!("{ds}/Q");
    let e2 = format!("{ds}/9");
    // [!a-z] is the complement of the same LC_COLLATE-sensitive range; pin C.
    run_test_find_sorted_env(
        &[ds, "-name", "[!a-z]"],
        &[("LC_ALL", "C")],
        &[&e1, &e2],
        "",
        0,
    );
}

#[test]
fn find_iname_case_insensitive() {
    let tmp = make_fnmatch_dir(&["README.md", "other.txt"]);
    let dir = tmp.path();
    let ds = dir.to_str().unwrap();
    let expect = format!("{ds}/README.md");
    run_test_find_sorted(&[ds, "-iname", "readme.md"], &[&expect], "", 0);
}

#[test]
fn find_name_question_mark() {
    let tmp = make_fnmatch_dir(&["ab", "abc", "a"]);
    let dir = tmp.path();
    let ds = dir.to_str().unwrap();
    let expect = format!("{ds}/ab");
    run_test_find_sorted(&[ds, "-name", "a?"], &[&expect], "", 0);
}

// FIND-5: -ok prompts and only runs the utility on an affirmative answer.
fn run_ok_test(answer: &str, expect_stdout_nonempty: bool) {
    let project_root = env!("CARGO_MANIFEST_DIR");
    let target = format!("{}/tests/find/other/empty_file.txt", project_root);
    run_test_with_checker(
        TestPlan {
            cmd: String::from("find"),
            args: vec![
                target.clone(),
                String::from("-ok"),
                String::from("echo"),
                String::from("{}"),
                String::from(";"),
            ],
            stdin_data: String::from(answer),
            expected_out: String::new(),
            expected_err: String::new(),
            expected_exit_code: 0,
        },
        |_, output| {
            let stdout = String::from_utf8_lossy(&output.stdout);
            assert_eq!(stdout.contains(&target), expect_stdout_nonempty);
        },
    );
}

#[test]
fn find_ok_accepted() {
    run_ok_test("y\n", true);
}

#[test]
fn find_ok_declined() {
    run_ok_test("n\n", false);
}

// --- -exec ... {} + aggregation (find-B) ---
//
// POSIX (find, OPERANDS, -exec): pathnames "shall be aggregated into sets" and
// the utility "invoked once for each set" -- the sets belong to the *primary*.
// The order of invocations *between* different primaries is explicitly
// unspecified, so these tests compare sorted output and never pin it.

#[test]
fn find_exec_plus_primaries_do_not_collide() {
    // Two independent `-exec ... {} +` primaries must each receive only the
    // pathnames their own branch matched.
    let tmp = make_fnmatch_dir(&["aaa", "bbb"]);
    let dir = tmp.path();
    let ds = dir.to_str().unwrap();
    let a = format!("A {ds}/aaa");
    let b = format!("B {ds}/bbb");
    run_test_find_sorted(
        &[
            ds, "-name", "aaa", "-exec", "echo", "A", "{}", "+", "-o", "-name", "bbb", "-exec",
            "echo", "B", "{}", "+",
        ],
        &[&a, &b],
        "",
        0,
    );
}

#[test]
fn find_exec_plus_identical_utilities_stay_separate() {
    // Two *textually identical* primaries are still two primaries: two sets,
    // two invocations. Keying batches by (utility, args_before) would merge
    // them and fail this test.
    let tmp = make_fnmatch_dir(&["aaa", "bbb"]);
    let dir = tmp.path();
    let ds = dir.to_str().unwrap();
    let a = format!("{ds}/aaa");
    let b = format!("{ds}/bbb");
    run_test_find_sorted(
        &[
            ds, "-name", "aaa", "-exec", "echo", "{}", "+", "-o", "-name", "bbb", "-exec", "echo",
            "{}", "+",
        ],
        &[&a, &b],
        "",
        0,
    );
}

#[test]
fn find_exec_plus_single_primary_aggregates() {
    // One primary still gathers every match into a single invocation. Counts
    // arguments rather than printing them, so it is independent of readdir
    // order.
    let tmp = make_fnmatch_dir(&["f1", "f2", "f3"]);
    let dir = tmp.path();
    let ds = dir.to_str().unwrap();
    run_test_find(
        &[
            ds, "-type", "f", "-exec", "sh", "-c", "echo $#", "sh", "{}", "+",
        ],
        "3\n",
        "",
        0,
    );
}

#[test]
fn find_exec_plus_empty_batch_not_invoked() {
    // A primary that never matches must not be invoked with an empty set.
    let tmp = make_fnmatch_dir(&["aaa"]);
    let dir = tmp.path();
    let ds = dir.to_str().unwrap();
    run_test_find(
        &[ds, "-name", "no_such_name", "-exec", "echo", "X", "{}", "+"],
        "",
        "",
        0,
    );
}

#[test]
fn find_exec_plus_exit_status() {
    // POSIX find, EXIT STATUS: a non-zero exit from a `+`-punctuated -exec
    // makes find exit non-zero.
    let tmp = make_fnmatch_dir(&["aaa"]);
    let dir = tmp.path();
    let ds = dir.to_str().unwrap();
    run_test_find(
        &[ds, "-name", "aaa", "-exec", "false", "{}", "+"],
        "",
        "",
        1,
    );
}

// --- coverage gaps closed in the file-crate audit sweep ---

/// Find a child of `root` that sits on a different device, i.e. a mount point.
/// Returns `None` when the host has none under that root, in which case the
/// caller self-skips (containers and macOS runners vary widely here).
fn find_mount_point_under(root: &str) -> Option<String> {
    use std::os::unix::fs::MetadataExt;
    let root_dev = std::fs::metadata(root).ok()?.dev();
    for entry in std::fs::read_dir(root).ok()?.flatten() {
        let md = match entry.metadata() {
            Ok(m) => m,
            Err(_) => continue,
        };
        if md.is_dir() && md.dev() != root_dev {
            return Some(entry.path().to_string_lossy().into_owned());
        }
    }
    None
}

// FIND-3: -mount excludes the directory that crosses the device boundary,
// whereas -xdev reports it but does not descend into it. The two differ by
// exactly that one entry, which is what this pins.
#[test]
fn find_mount_excludes_crossing_directory() {
    let Some(mp) = find_mount_point_under("/dev") else {
        eprintln!("skipping: no mount point found under /dev on this host");
        return;
    };
    let name = std::path::Path::new(&mp)
        .file_name()
        .unwrap()
        .to_string_lossy()
        .into_owned();

    // -xdev reports the mount point itself.
    run_test_find_sorted(&["/dev", "-xdev", "-name", &name], &[&mp], "", 0);
    // -mount does not.
    run_test_find_sorted(&["/dev", "-mount", "-name", &name], &[], "", 0);
}

// FIND-4: a file list too large for a single argv must be split across several
// invocations, with every pathname passed exactly once. The counts per
// invocation are implementation-defined (they depend on ARG_MAX and the
// inherited environment), so assert only that the work was split and that
// nothing was lost or duplicated.
#[test]
fn find_exec_plus_splits_over_arg_max() {
    let tmp = scratch_dir();
    let dir = tmp.path();

    // The file count has to be derived from the host's ARG_MAX, not fixed: a
    // count tuned to one machine's margin silently stops splitting on a host
    // with a larger limit or a smaller environment, and the test then passes
    // while proving nothing.
    //
    // find budgets `ARG_MAX - environment - fixed overhead`, which is always
    // strictly less than ARG_MAX, so exceeding ARG_MAX itself is sufficient.
    // Aim for 1.5x it.
    let arg_max = match unsafe { libc::sysconf(libc::_SC_ARG_MAX) } {
        n if n > 0 => n as usize,
        _ => 1 << 17,
    };
    if arg_max > 64 << 20 {
        eprintln!("skipping: ARG_MAX of {arg_max} would need an unreasonable number of files");
        return;
    }

    const NAME_PAD: usize = 200;
    // Mirrors find's own per-path accounting: the path, its NUL, and a pointer.
    let per_file =
        dir.to_string_lossy().len() + 1 + NAME_PAD + 6 + 1 + std::mem::size_of::<usize>();
    let count = arg_max * 3 / 2 / per_file + 1;

    let pad = "n".repeat(NAME_PAD);
    for i in 0..count {
        File::create(dir.join(format!("{pad}{i:06}"))).unwrap();
    }

    let ds = dir.to_str().unwrap().to_string();
    let find_path = get_binary_path("find");
    let output = Command::new(&find_path)
        .args([
            &ds, "-type", "f", "-exec", "sh", "-c", "echo $#", "sh", "{}", "+",
        ])
        .stdin(Stdio::null())
        .output()
        .expect("failed to execute find");

    let stdout = String::from_utf8_lossy(&output.stdout);
    let counts: Vec<usize> = stdout
        .lines()
        .map(|l| l.trim().parse::<usize>().expect("invocation count"))
        .collect();

    assert!(
        counts.len() > 1,
        "expected {count} files (~{} bytes of argv, ARG_MAX {arg_max}) to be split \
         across several invocations, got {counts:?}",
        count * per_file
    );
    assert_eq!(
        counts.iter().sum::<usize>(),
        count,
        "every pathname must be passed exactly once across all invocations"
    );
    assert_eq!(output.status.code(), Some(0));
}

// FIND-7: -mtime rounds toward zero on a 24-hour granularity, so a file with a
// timestamp in the future has a negative age and must not match `-mtime +N`
// (nor `-mtime N` for any non-negative N).
#[test]
fn find_mtime_future_dated_file() {
    let tmp = scratch_dir();
    let dir = tmp.path();
    let f = dir.join("future");
    File::create(&f).unwrap();

    // Stamp the file a week into the future.
    let week = std::time::Duration::from_secs(7 * 24 * 60 * 60);
    let future = std::time::SystemTime::now() + week;
    let ft = filetime_set(&f, future);
    if !ft {
        eprintln!("skipping: could not set a future mtime on this host");
        return;
    }

    let ds = dir.to_str().unwrap();
    let fs_str = f.to_string_lossy().into_owned();
    // A future file is not "more than 0 days old".
    run_test_find_sorted(&[ds, "-type", "f", "-mtime", "+0"], &[], "", 0);
    // Nor exactly 0 days old.
    run_test_find_sorted(&[ds, "-type", "f", "-mtime", "0"], &[], "", 0);
    // It is, however, newer than a file created now.
    let now_file = dir.join("now");
    File::create(&now_file).unwrap();
    run_test_find_sorted(
        &[ds, "-type", "f", "-newer", now_file.to_str().unwrap()],
        &[&fs_str],
        "",
        0,
    );
}

/// Set both atime and mtime of `path` via `utimensat`. Returns false on failure.
fn filetime_set(path: &std::path::Path, t: std::time::SystemTime) -> bool {
    use std::ffi::CString;
    use std::os::unix::ffi::OsStrExt;
    let secs = match t.duration_since(std::time::UNIX_EPOCH) {
        Ok(d) => d.as_secs() as libc::time_t,
        Err(_) => return false,
    };
    let c = match CString::new(path.as_os_str().as_bytes()) {
        Ok(c) => c,
        Err(_) => return false,
    };
    let ts = [
        libc::timespec {
            tv_sec: secs,
            tv_nsec: 0,
        },
        libc::timespec {
            tv_sec: secs,
            tv_nsec: 0,
        },
    ];
    unsafe { libc::utimensat(libc::AT_FDCWD, c.as_ptr(), ts.as_ptr(), 0) == 0 }
}

/// Answer `-ok` with `answer` under `locale`; returns whether the utility ran.
fn ok_answer_under_locale(locale: &str, answer: &str) -> bool {
    let project_root = env!("CARGO_MANIFEST_DIR");
    let target = format!("{}/tests/find/other/empty_file.txt", project_root);
    let find_path = get_binary_path("find");

    let mut child = Command::new(&find_path)
        .args([&target, "-ok", "echo", "{}", ";"])
        .env("LC_ALL", locale)
        .stdin(Stdio::piped())
        .stdout(Stdio::piped())
        .stderr(Stdio::piped())
        .spawn()
        .expect("failed to spawn find");
    child
        .stdin
        .as_mut()
        .unwrap()
        .write_all(answer.as_bytes())
        .unwrap();
    let out = child.wait_with_output().unwrap();
    String::from_utf8_lossy(&out.stdout).contains(&target)
}

// FIND-5: the answers -ok accepts come from the locale's YESEXPR, not from a
// hardcoded English `y`. The C-locale half runs everywhere; the non-English
// half self-skips unless such a locale is installed.
#[test]
fn find_ok_honors_locale_yesexpr() {
    // Under C, YESEXPR is ^[yY]: `y` is affirmative and `o` is not.
    assert!(ok_answer_under_locale("C", "y\n"));
    assert!(!ok_answer_under_locale("C", "o\n"));

    let Some(loc) =
        plib::testing::locale_matching(&["fr_FR.UTF-8", "fr_FR.utf8", "de_DE.UTF-8", "de_DE.utf8"])
    else {
        eprintln!("skipping non-English half: no French or German locale installed");
        return;
    };

    // French YESEXPR accepts a leading `o` (oui), German a leading `j` (ja) --
    // neither of which the C locale accepts, so this is the assertion that a
    // hardcoded `^[yY]` would fail.
    let answer = if loc.starts_with("fr") { "o\n" } else { "j\n" };
    assert!(
        ok_answer_under_locale(&loc, answer),
        "locale {loc}: affirmative {answer:?} should have run the utility"
    );
}

/// POSIX -H/-L: the file type evaluated for a symbolic link that is followed
/// is that of the file it references, so `-type l` is true only for a link
/// that cannot be followed (dangling, or a loop). It used to be true for
/// every symbolic link, followed or not.
#[test]
fn find_type_l_under_follow() {
    let tmp = scratch_dir();
    let dir = tmp.path();
    std::fs::create_dir(dir.join("d")).unwrap();
    File::create(dir.join("d/f")).unwrap();
    std::os::unix::fs::symlink("f", dir.join("d/to_file")).unwrap();
    std::os::unix::fs::symlink("nowhere", dir.join("d/dangling")).unwrap();
    std::os::unix::fs::symlink("d", dir.join("to_dir")).unwrap();
    let p = |s: &str| dir.join(s).to_string_lossy().into_owned();
    let (d, to_dir) = (p("d"), p("to_dir"));

    run_test_find_sorted(&["-L", &d, "-type", "l"], &[&p("d/dangling")], "", 0);
    run_test_find_sorted(
        &["-L", &d, "-type", "f"],
        &[&p("d/f"), &p("d/to_file")],
        "",
        0,
    );
    // -H follows the operand only: it is a directory, its links are links.
    run_test_find_sorted(
        &["-H", &to_dir, "-type", "l"],
        &[&p("to_dir/dangling"), &p("to_dir/to_file")],
        "",
        0,
    );
    run_test_find_sorted(
        &["-H", &to_dir, "-maxdepth", "0", "-type", "d"],
        &[&to_dir],
        "",
        0,
    );
    // -P: every symbolic link is one.
    run_test_find_sorted(
        &[&d, "-type", "l"],
        &[&p("d/dangling"), &p("d/to_file")],
        "",
        0,
    );
}

/// The descriptors `find ARGS -name f -exec` hands its child, one `NUM TARGET` line each, as the
/// child lists them from `/proc`.  With `nofile`, find runs with that `RLIMIT_NOFILE`, which puts
/// a deep walk in its descriptor-conserving mode: there the walk holds descriptors it opened
/// without a directory stream, which glibc's `fdopendir` would otherwise mark close-on-exec.
#[cfg(target_os = "linux")]
fn exec_child_descriptors(nofile: Option<u32>, args: &[&std::ffi::OsStr]) -> Vec<(String, String)> {
    let list = r#"for f in /proc/$$/fd/*; do printf '%s %s\n' "${f##*/}" "$(readlink "$f")"; done"#;
    let limit = nofile.map_or(String::new(), |n| format!("ulimit -n {n}; "));
    let out = Command::new("/bin/sh")
        .args(["-c", &format!("{limit}exec \"$@\""), "sh"])
        .arg(get_binary_path("find"))
        .args(args)
        .args([
            "-name", "f", "-exec", "/bin/sh", "-c", list, "sh", "{}", ";",
        ])
        .stdin(Stdio::null())
        .output()
        .expect("failed to execute find");
    assert_eq!(String::from_utf8_lossy(&out.stderr), "");
    assert_eq!(out.status.code(), Some(0));
    String::from_utf8_lossy(&out.stdout)
        .lines()
        .map(|line| {
            let (fd, target) = line.split_once(' ').unwrap_or((line, ""));
            (fd.to_string(), target.to_string())
        })
        .collect()
}

/// The directories a walk holds open are close-on-exec: a command run by -exec inherits none,
/// in a walk that holds a stream per level and in one deep enough to conserve descriptors.
/// What the child may inherit from find's own parent (a test harness's jobserver pipes) is
/// taken from a baseline: the same -exec on a file operand, which walks nothing.
#[cfg(target_os = "linux")]
#[test]
fn find_exec_child_inherits_no_walk_descriptors() {
    let tmp = scratch_dir();
    let dir = tmp.path();
    let deep = dir.join("1/2/3/4/5/6/7/8/9/10/11/12");
    std::fs::create_dir_all(&deep).unwrap();
    let file = deep.join("f");
    File::create(&file).unwrap();
    let tree = dir.to_str().unwrap();

    let fds = |found: &[(String, String)]| -> Vec<String> {
        found.iter().map(|(fd, _)| fd.clone()).collect()
    };
    for nofile in [None, Some(24)] {
        let baseline = exec_child_descriptors(nofile, &[file.as_os_str()]);
        for walk in [
            &[dir.as_os_str()][..],
            &[dir.as_os_str(), "-depth".as_ref()],
        ] {
            let walked = exec_child_descriptors(nofile, walk);
            for (fd, target) in &walked {
                assert!(
                    !target.starts_with(tree),
                    "fd {fd} -> {target}, nofile {nofile:?}, {walk:?}"
                );
            }
            assert_eq!(fds(&walked), fds(&baseline), "nofile {nofile:?}, {walk:?}");
        }
    }
}

/// A trailing slash on a symlink operand follows the link and names a directory (POSIX pathname
/// resolution), with or without -H/-L: `to_dir/` is walked, under the operand as written, and
/// `to_file/` is "Not a directory".
#[test]
fn find_trailing_slash_follows_operand_symlink() {
    let tmp = scratch_dir();
    let dir = tmp.path();
    std::fs::create_dir(dir.join("d")).unwrap();
    File::create(dir.join("d/f")).unwrap();
    File::create(dir.join("file")).unwrap();
    std::os::unix::fs::symlink("d", dir.join("to_dir")).unwrap();
    std::os::unix::fs::symlink("file", dir.join("to_file")).unwrap();
    let p = |s: &str| dir.join(s).to_string_lossy().into_owned();

    run_test_find_sorted(&[&p("to_dir/")], &[&p("to_dir/"), &p("to_dir/f")], "", 0);
    run_test_find_sorted(&[&p("to_dir/"), "-type", "d"], &[&p("to_dir/")], "", 0);
    run_test_find(
        &[&p("to_file/")],
        "",
        &format!("find: '{}': Not a directory\n", p("to_file/")),
        1,
    );
    // -delete refuses such a starting point before descending, as rm -r does, rather than
    // deleting through the link: no removal can take away the directory by that name.
    run_test_find(
        &[&p("to_dir/"), "-delete"],
        "",
        &format!("find: cannot delete '{}': Not a directory\n", p("to_dir/")),
        1,
    );
    assert!(dir.join("to_dir").is_symlink());
    assert!(dir.join("d/f").is_file());

    // A dangling link names no directory: reported by name, with or without -delete.
    std::os::unix::fs::symlink("nowhere", dir.join("dangling")).unwrap();
    for extra in [&[][..], &["-delete"][..]] {
        let mut args = vec![p("dangling/")];
        args.extend(extra.iter().map(|s| s.to_string()));
        let args: Vec<&str> = args.iter().map(|s| s.as_str()).collect();
        run_test_find(
            &args,
            "",
            &format!("find: '{}': No such file or directory\n", p("dangling/")),
            1,
        );
    }
    assert!(dir.join("dangling").is_symlink());
}

#[test]
fn test_find_operator_without_operand() {
    // An operator with nothing after it is a syntax error, in GNU find's
    // words; a trailing `-a` used to be accepted silently.
    let cases: [(&[&str], &str); 8] = [
        (&["-name", "x", "-a"], "expected an expression after '-a'"),
        (
            &["-name", "x", "-and"],
            "expected an expression after '-and'",
        ),
        (&["-name", "x", "-o"], "expected an expression after '-o'"),
        (&["-name", "x", "-or"], "expected an expression after '-or'"),
        (&["-name", "x", "!"], "expected an expression after '!'"),
        (
            &["(", "-name", "x", "-a", ")"],
            "expected an expression between '-a' and ')'",
        ),
        (
            &["(", "-name", "x", "!", ")"],
            "expected an expression between '!' and ')'",
        ),
        (
            &["-name", "x", "-a", "-o", "-name", "y"],
            "invalid expression; you have used a binary operator '-o' with nothing before it.",
        ),
    ];
    for (expr, message) in cases {
        let mut args = vec!["tests/find/other"];
        args.extend_from_slice(expr);
        run_test_find(&args, "", &format!("find: {message}\n"), 1);
    }
}

// A failed write of a pathname is an error: find discarded it and exited 0.
// -print0 output ends without a <newline>, so it is still buffered at exit.
#[test]
fn find_reports_write_error() {
    let dir = tempdir().unwrap();
    let path = dir.path().to_str().unwrap();
    plib::testing::assert_write_error_on_full_device("find", &[path], b"", 1);
    plib::testing::assert_write_error_on_full_device("find", &[path, "-print0"], b"", 1);
}

// A starting point, and a file name handed to -exec, are passed through byte
// for byte; a non-UTF-8 starting point made find panic, and {} was replaced
// by a lossy copy of the name, which named a different file.
#[test]
fn find_non_utf8_path_and_exec() {
    use plib::testing::{create_non_utf8, os_bytes};
    let dir = tempdir().unwrap();
    let Some(top) = create_non_utf8(dir.path(), b"top\xff", |p| std::fs::create_dir(p)) else {
        return;
    };
    File::create(top.join(os_bytes(b"f\xfe"))).unwrap();

    let output = Command::new(get_binary_path("find"))
        .arg(&top)
        .args([
            "-type",
            "f",
            "-exec",
            "sh",
            "-c",
            "printf '%s\\n' \"${1##*/}\"",
            "sh",
            "{}",
            ";",
        ])
        .output()
        .unwrap();
    assert!(output.status.success(), "{output:?}");
    assert_eq!(output.stdout, b"f\xfe\n");

    let output = Command::new(get_binary_path("find"))
        .arg(&top)
        .args(["-type", "f", "-exec", "ls", "{}", "+"])
        .output()
        .unwrap();
    assert!(output.status.success(), "{output:?}");
    let mut expected = top
        .join(os_bytes(b"f\xfe"))
        .into_os_string()
        .into_encoded_bytes();
    expected.push(b'\n');
    assert_eq!(output.stdout, expected);
}

// An operand read as text (here a user name) that is not valid UTF-8 is
// reported as an error, not a panic.  Pattern operands are byte strings and
// are accepted (see bytes.rs).
#[test]
fn find_non_utf8_expression_operand_is_an_error() {
    use plib::testing::os_bytes;
    let dir = tempdir().unwrap();
    let output = Command::new(get_binary_path("find"))
        .arg(dir.path())
        .arg("-user")
        .arg(os_bytes(b"x\xff"))
        .output()
        .unwrap();
    assert_eq!(output.status.code(), Some(1), "{output:?}");
    assert!(output.stderr.starts_with(b"find: "), "{output:?}");
}
