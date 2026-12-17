//
// Copyright (c) 2024-2026 Hemi Labs, Inc.
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//

use std::sync::Mutex;

static TEST_MUTEX: Mutex<()> = Mutex::new(());

use std::{fs, path::Path};

use plib::testing::{run_test, TestPlan};
use plib::tmp::{tempdir, TempDir};

fn setup_test_env() -> (TempDir, String) {
    let temp_dir = tempdir().expect("Unable to create temporary directory");
    let dir_path = temp_dir.path().join("testdir");
    (temp_dir, dir_path.to_str().unwrap().to_string())
}

fn run_test_at(
    args: &[&str],
    expected_output: &str,
    expected_error: &str,
    expected_exit_code: i32,
) {
    // Pin the timezone and locale so the `-l` listing (formatted via libc
    // strftime in the user's timezone) is deterministic regardless of the host.
    std::env::set_var("TZ", "UTC");
    std::env::set_var("LC_ALL", "C");
    // Make the allow/deny gate permit the test user regardless of the host's
    // /etc/at.{allow,deny}: no allow file, an empty deny file (/dev/null).
    std::env::set_var("AT_ALLOW", "/nonexistent/posixutils/at.allow");
    std::env::set_var("AT_DENY", "/dev/null");

    let str_args: Vec<String> = args.iter().map(|s| String::from(*s)).collect();

    run_test(TestPlan {
        cmd: String::from("at"),
        args: str_args,
        stdin_data: String::new(),
        expected_out: String::from(expected_output),
        expected_err: String::from(expected_error),
        expected_exit_code,
    });
}

#[test]
fn test1() {
    let _lock = TEST_MUTEX.lock().unwrap_or_else(|e| e.into_inner());

    let (_temp_dir, dir_path) = setup_test_env();

    fs::create_dir(&dir_path).expect("Unable to create test directory");

    std::env::set_var("AT_JOB_DIR", &dir_path);

    let file = "test_files/at/cmd_for_job.txt".to_string();
    let args = ["05:53amNOV4,2100", "-f", &file];

    // The submission notice goes to standard error.
    let expected_error = "job 1 at Thu Nov  4 05:53:00 2100\n";

    run_test_at(&args, "", expected_error, 0);

    let res_file = Path::new(&dir_path).join("a00001041a0e81");
    assert!(res_file.exists());

    fs::remove_file(res_file).expect("Unable to remove test file");
}

#[test]
fn test2() {
    let _lock = TEST_MUTEX.lock().unwrap_or_else(|e| e.into_inner());

    let (_temp_dir, dir_path) = setup_test_env();

    fs::create_dir(&dir_path).expect("Unable to create test directory");

    std::env::set_var("AT_JOB_DIR", &dir_path);

    let file = "test_files/at/cmd_for_job.txt".to_string();

    let args = ["05:53amNOV4,2100+30minutes", "-f", &file];

    let expected_error = "job 1 at Thu Nov  4 06:23:00 2100\n";

    run_test_at(&args, "", expected_error, 0);

    let res_file = Path::new(&dir_path).join("a00001041a0e9f");
    assert!(res_file.exists());

    fs::remove_file(res_file).expect("Unable to remove test file");
}

#[test]
fn test3() {
    let _lock = TEST_MUTEX.lock().unwrap_or_else(|e| e.into_inner());
    let (_temp_dir, dir_path) = setup_test_env();
    fs::create_dir(&dir_path).expect("Unable to create test directory");

    std::env::set_var("AT_JOB_DIR", &dir_path);

    let file = "test_files/at/cmd_for_job.txt".to_string();

    let args = ["05:53amNOV4,2100+1day", "-f", &file];

    let expected_error = "job 1 at Fri Nov  5 05:53:00 2100\n";

    run_test_at(&args, "", expected_error, 0);

    let res_file = Path::new(&dir_path).join("a00001041a1421");
    assert!(res_file.exists());

    fs::remove_file(res_file).expect("Unable to remove test file");
}

#[test]
fn test4() {
    let _lock = TEST_MUTEX.lock().unwrap_or_else(|e| e.into_inner());
    let (_temp_dir, dir_path) = setup_test_env();
    fs::create_dir(&dir_path).expect("Unable to create test directory");

    std::env::set_var("AT_JOB_DIR", &dir_path);

    let file = "test_files/at/cmd_for_job.txt".to_string();

    let args = ["midnightNOV4,2100", "-f", &file];

    let expected_error = "job 1 at Thu Nov  4 00:00:00 2100\n";

    run_test_at(&args, "", expected_error, 0);

    let res_file = Path::new(&dir_path).join("a00001041a0d20");
    assert!(res_file.exists());

    fs::remove_file(res_file).expect("Unable to remove test file");
}

#[test]
fn test5() {
    let _lock = TEST_MUTEX.lock().unwrap_or_else(|e| e.into_inner());
    let (_temp_dir, dir_path) = setup_test_env();
    fs::create_dir(&dir_path).expect("Unable to create test directory");

    std::env::set_var("AT_JOB_DIR", &dir_path);

    let file = "test_files/at/cmd_for_job.txt".to_string();

    let args = ["05:53pmNOV4,2100+1day", "-f", &file];

    let expected_error = "job 1 at Fri Nov  5 17:53:00 2100\n";

    run_test_at(&args, "", expected_error, 0);

    let res_file = Path::new(&dir_path).join("a00001041a16f1");
    assert!(res_file.exists());

    fs::remove_file(res_file).expect("Unable to remove test file");
}

#[test]
fn test6() {
    let _lock = TEST_MUTEX.lock().unwrap_or_else(|e| e.into_inner());
    let (_temp_dir, dir_path) = setup_test_env();
    fs::create_dir(&dir_path).expect("Unable to create test directory");

    std::env::set_var("AT_JOB_DIR", &dir_path);

    let file = "test_files/at/cmd_for_job.txt".to_string();

    let args = ["15:53NOV4,2100+1day", "-f", &file];

    let expected_error = "job 1 at Fri Nov  5 15:53:00 2100\n";

    run_test_at(&args, "", expected_error, 0);

    let res_file = Path::new(&dir_path).join("a00001041a1679");
    assert!(res_file.exists());

    fs::remove_file(res_file).expect("Unable to remove test file");
}

#[test]
fn test7() {
    let _lock = TEST_MUTEX.lock().unwrap_or_else(|e| e.into_inner());
    let (_temp_dir, dir_path) = setup_test_env();
    fs::create_dir(&dir_path).expect("Unable to create test directory");

    std::env::set_var("AT_JOB_DIR", &dir_path);

    let file = "test_files/at/cmd_for_job.txt".to_string();

    let args = ["midnightNOV4,2100", "-f", &file, "-q", "b"];

    let expected_error = "job 1 at Thu Nov  4 00:00:00 2100\n";

    run_test_at(&args, "", expected_error, 0);

    let res_file = Path::new(&dir_path).join("b00001041a0d20");
    assert!(res_file.exists());

    fs::remove_file(res_file).expect("Unable to remove test file");
}

#[test]
fn test8() {
    let _lock = TEST_MUTEX.lock().unwrap_or_else(|e| e.into_inner());
    let (_temp_dir, dir_path) = setup_test_env();
    fs::create_dir(&dir_path).expect("Unable to create test directory");

    std::env::set_var("AT_JOB_DIR", &dir_path);

    let file = "test_files/at/cmd_for_job.txt".to_string();

    let args = ["-t", "210012131200", "-f", &file];

    let expected_error = "job 1 at Mon Dec 13 12:00:00 2100\n";

    run_test_at(&args, "", expected_error, 0);

    let res_file = Path::new(&dir_path).join("a00001041aeb50");
    assert!(res_file.exists());

    fs::remove_file(res_file).expect("Unable to remove test file");
}

#[test]
fn test9() {
    let _lock = TEST_MUTEX.lock().unwrap_or_else(|e| e.into_inner());
    let (_temp_dir, dir_path) = setup_test_env();
    fs::create_dir(&dir_path).expect("Unable to create test directory");

    std::env::set_var("AT_JOB_DIR", &dir_path);

    let file = "test_files/at/cmd_for_job.txt".to_string();

    let args = ["midnightNOV4,2100", "-f", &file, "-q", "b"];

    let expected_error = "job 1 at Thu Nov  4 00:00:00 2100\n";

    run_test_at(&args, "", expected_error, 0);

    // Remove the job by id; nothing on stdout/stderr.
    let args2 = ["-r", "1"];
    run_test_at(&args2, "", "", 0);
}

#[test]
fn test10() {
    let _lock = TEST_MUTEX.lock().unwrap_or_else(|e| e.into_inner());
    let (_temp_dir, dir_path) = setup_test_env();
    fs::create_dir(&dir_path).expect("Unable to create test directory");

    std::env::set_var("AT_JOB_DIR", &dir_path);

    let file = "test_files/at/cmd_for_job.txt".to_string();

    let args = ["midnightNOV4,2100", "-f", &file, "-q", "b"];
    run_test_at(&args, "", "job 1 at Thu Nov  4 00:00:00 2100\n", 0);

    let args2 = ["midnightNOV4,2099", "-f", &file];
    run_test_at(&args2, "", "job 2 at Wed Nov  4 00:00:00 2099\n", 0);

    // POSIX -l format: "%s\t%s\n", at_job_id, <date>.
    let args3 = ["-l", "-q", "b"];
    let expected_output3 = "1\tThu Nov  4 00:00:00 2100\n";
    run_test_at(&args3, expected_output3, "", 0);
}

#[test]
fn test11() {
    let _lock = TEST_MUTEX.lock().unwrap_or_else(|e| e.into_inner());
    let (_temp_dir, dir_path) = setup_test_env();
    fs::create_dir(&dir_path).expect("Unable to create test directory");

    std::env::set_var("AT_JOB_DIR", &dir_path);

    let file = "test_files/at/cmd_for_job.txt".to_string();

    let args = ["midnightNOV4,2100", "-f", &file, "-q", "b"];
    run_test_at(&args, "", "job 1 at Thu Nov  4 00:00:00 2100\n", 0);

    let args2 = ["midnightNOV4,2099", "-f", &file];
    run_test_at(&args2, "", "job 2 at Wed Nov  4 00:00:00 2099\n", 0);

    let args3 = ["-l"];
    let expected_output3 = "1\tThu Nov  4 00:00:00 2100\n2\tWed Nov  4 00:00:00 2099\n";
    run_test_at(&args3, expected_output3, "", 0);
}

#[test]
fn test12() {
    let _lock = TEST_MUTEX.lock().unwrap_or_else(|e| e.into_inner());
    let (_temp_dir, dir_path) = setup_test_env();
    fs::create_dir(&dir_path).expect("Unable to create test directory");

    std::env::set_var("AT_JOB_DIR", &dir_path);

    let file = "test_files/at/cmd_for_job.txt".to_string();

    let args = ["midnightNOV4,2100", "-f", &file, "-q", "b"];
    run_test_at(&args, "", "job 1 at Thu Nov  4 00:00:00 2100\n", 0);

    let args2 = ["midnightNOV4,2099", "-f", &file];
    run_test_at(&args2, "", "job 2 at Wed Nov  4 00:00:00 2099\n", 0);

    let args3 = ["-l", "2"];
    let expected_output3 = "2\tWed Nov  4 00:00:00 2099\n";
    run_test_at(&args3, expected_output3, "", 0);
}

// `at -r` requires at least one at_job_id operand; with none it is a usage
// error (POSIX synopsis `at -r at_job_id...`).
#[test]
fn remove_requires_operand() {
    let _lock = TEST_MUTEX.lock().unwrap_or_else(|e| e.into_inner());
    let (_temp_dir, dir_path) = setup_test_env();
    fs::create_dir(&dir_path).expect("Unable to create test directory");
    std::env::set_var("AT_JOB_DIR", &dir_path);

    let out = plib::testing::run_test_base("at", &["-r".to_string()], b"");
    assert_eq!(out.status.code(), Some(1));
}

// A timespec spread across multiple operands is concatenated and parsed as one,
// per the grammar where white space merely delimits tokens. This is
// equivalent to test1's single-operand "05:53amNOV4,2100".
#[test]
fn test_multi_operand_timespec() {
    let _lock = TEST_MUTEX.lock().unwrap_or_else(|e| e.into_inner());
    let (_temp_dir, dir_path) = setup_test_env();
    fs::create_dir(&dir_path).expect("Unable to create test directory");

    std::env::set_var("AT_JOB_DIR", &dir_path);

    let file = "test_files/at/cmd_for_job.txt".to_string();

    let args = ["05:53am", "NOV4,2100", "-f", &file];
    run_test_at(&args, "", "job 1 at Thu Nov  4 05:53:00 2100\n", 0);

    let res_file = Path::new(&dir_path).join("a00001041a0e81");
    assert!(res_file.exists());

    fs::remove_file(res_file).expect("Unable to remove test file");
}

// ============================================================================
// SHELL / TZ environment semantics
// ============================================================================

/// Submit one job with the given env and return the generated script plus the
/// spool filename.
fn submit_and_read_script(env: &[(&str, &str)], args: &[&str]) -> (String, String) {
    let _guard = TEST_MUTEX.lock().unwrap_or_else(|e| e.into_inner());
    let dir = tempdir().expect("tempdir");
    let spool = dir.path().join("spool");
    fs::create_dir_all(&spool).unwrap();
    let allow = dir.path().join("at.allow");
    fs::write(&allow, format!("{}\n", whoami())).unwrap();

    let mut cmd = std::process::Command::new(plib::testing::get_binary_path("at"));
    cmd.args(args)
        .env("AT_JOB_DIR", &spool)
        .env("AT_ALLOW", &allow)
        .env_remove("AT_DENY")
        .stdin(std::process::Stdio::piped())
        .stdout(std::process::Stdio::piped())
        .stderr(std::process::Stdio::piped());
    for (k, v) in env {
        cmd.env(k, v);
    }
    let mut child = cmd.spawn().expect("spawn at");
    use std::io::Write;
    child.stdin.as_mut().unwrap().write_all(b"true\n").unwrap();
    let out = child.wait_with_output().unwrap();
    assert!(
        out.status.success(),
        "at failed: {}",
        String::from_utf8_lossy(&out.stderr)
    );

    let job = only_job_file(&spool);
    let name = job.file_name().unwrap().to_string_lossy().to_string();
    let body = fs::read_to_string(&job).unwrap();
    (body, name)
}

/// The path of the one job file in `spool`.  The job-number sequence file,
/// `.SEQ`, lives there too and is not a job; taking the first directory
/// entry found it about as often as the job.
fn only_job_file(spool: &Path) -> std::path::PathBuf {
    let jobs: Vec<_> = fs::read_dir(spool)
        .unwrap()
        .map(|e| e.unwrap().path())
        .filter(|p| !p.file_name().unwrap().to_string_lossy().starts_with('.'))
        .collect();
    assert_eq!(jobs.len(), 1, "expected exactly one job file: {jobs:?}");
    jobs.into_iter().next().unwrap()
}

fn whoami() -> String {
    // Same identity `at` itself resolves: getpwuid(getuid()).
    plib::user::get_by_uid(unsafe { libc::getuid() })
        .expect("no passwd entry for the test user")
        .name
        .to_string_lossy()
        .into_owned()
}

/// An at-job is run by sh whatever SHELL says -- one of the choices the
/// SHELL entry of ENVIRONMENT VARIABLES allows -- so the script names no
/// interpreter.  It used to begin `#!$SHELL`, a line crond never read, since
/// it feeds every job to /bin/sh.  SHELL itself is kept in the job's
/// environment like any other variable.
#[test]
fn test_at_job_script_is_for_sh_and_keeps_shell_in_its_environment() {
    let (script, _) =
        submit_and_read_script(&[("SHELL", "/bin/zsh")], &["-m", "now", "+", "1", "hour"]);
    assert!(
        script.starts_with("# atrun uid="),
        "the script must not name an interpreter: {script:?}"
    );
    assert!(
        script.contains("\nSHELL='/bin/zsh'; export SHELL\n"),
        "SHELL must be carried in the environment: {script:?}"
    );
}

#[test]
fn test_at_tz_determines_the_absolute_execution_time() {
    // (POSIX at, ENVIRONMENT VARIABLES, TZ): the same wall-clock timespec
    // submitted under different TZ values must resolve to different absolute
    // instants. The spool filename encodes the execution minute, so it is the
    // only observable that distinguishes them -- the submission notice is
    // printed in local time and reads identically in every zone.
    fn minute_of(tz: &str) -> u64 {
        let (_, name) = submit_and_read_script(&[("TZ", tz)], &["-t", "210001011200.00"]);
        u64::from_str_radix(&name[6..14], 16).expect("filename encodes the minute in hex")
    }

    let utc = minute_of("UTC");
    let ny = minute_of("America/New_York");
    let tokyo = minute_of("Asia/Tokyo");

    // January: New York is UTC-5, so noon there is 5 hours later in absolute
    // terms; Tokyo is UTC+9, so noon there is 9 hours earlier.
    assert_eq!(
        ny - utc,
        5 * 60,
        "America/New_York must be UTC-5 in January"
    );
    assert_eq!(utc - tokyo, 9 * 60, "Asia/Tokyo must be UTC+9");
}

// ============================================================================
// Diagnostic surface and exit status
// ============================================================================

/// Run `at` with a private spool and a permissive allow-list, returning the
/// raw `Output` so a test can assert on a *failure* -- which is what
/// `submit_and_read_script` cannot do, since it asserts success.
fn at_command(args: &[&str], stdin_data: &str) -> std::process::Output {
    use std::io::Write;
    let _guard = TEST_MUTEX.lock().unwrap_or_else(|e| e.into_inner());
    let dir = tempdir().expect("tempdir");
    let spool = dir.path().join("spool");
    fs::create_dir_all(&spool).unwrap();
    let allow = dir.path().join("at.allow");
    fs::write(&allow, format!("{}\n", whoami())).unwrap();

    let mut child = std::process::Command::new(plib::testing::get_binary_path("at"))
        .args(args)
        .env("AT_JOB_DIR", &spool)
        .env("AT_ALLOW", &allow)
        .env("TZ", "UTC")
        .env("LC_ALL", "C")
        .env_remove("AT_DENY")
        .stdin(std::process::Stdio::piped())
        .stdout(std::process::Stdio::piped())
        .stderr(std::process::Stdio::piped())
        .spawn()
        .expect("spawn at");
    // `at` validates the timespec before reading stdin, so for the failure
    // cases here the child may already be gone: EPIPE is expected, not a bug.
    let _ = child
        .stdin
        .as_mut()
        .unwrap()
        .write_all(stdin_data.as_bytes());
    child.wait_with_output().unwrap()
}

/// A failure must read as one `at: <message>` line.
///
/// `main` returned `Result<(), Box<dyn Error>>`, so Rust's `Termination` impl
/// printed the `Debug` of the boxed error: `Error: TimespecPatternNotFound
/// ("not-a-time")` -- Rust struct syntax, an internal variant name, and no
/// utility prefix. The same shape was fixed in `split` first.
#[test]
fn test_at_bad_timespec_diagnostic_is_not_a_debug_dump() {
    let output = at_command(&["not-a-time"], "echo hi\n");
    let stderr = String::from_utf8_lossy(&output.stderr).to_string();

    assert!(
        !stderr.contains("TimespecPatternNotFound"),
        "the diagnostic must not leak a Rust enum variant name: {stderr:?}"
    );
    assert!(
        !stderr.starts_with("Error: "),
        "the diagnostic must not be Rust's Debug form: {stderr:?}"
    );
    assert!(
        stderr.starts_with("at: "),
        "every diagnostic must name the utility: {stderr:?}"
    );
    assert_eq!(output.status.code(), Some(1), "a rejected timespec exits 1");
}

/// `TimespecParsingError`'s `Display` printed "Failed to parse token in str"
/// for *every* variant, which is why the `Debug` form was the informative one.
/// Two differently-malformed timespecs must not report the same sentence.
#[test]
fn test_at_timespec_diagnostics_distinguish_their_causes() {
    let gibberish = at_command(&["not-a-time"], "echo hi\n");
    let bad_increment = at_command(&["now", "+", "3", "fortnights"], "echo hi\n");

    let a = String::from_utf8_lossy(&gibberish.stderr).to_string();
    let b = String::from_utf8_lossy(&bad_increment.stderr).to_string();

    for text in [&a, &b] {
        assert!(
            !text.contains("Failed to parse token in str"),
            "the placeholder Display text must be gone: {text:?}"
        );
        assert!(
            text.starts_with("at: "),
            "every diagnostic must name the utility: {text:?}"
        );
    }
    assert_ne!(
        a, b,
        "a bad timespec and a bad increment must not report the same sentence"
    );
}

/// An unreadable `-f` command file must name the file and carry no Rust
/// artifacts -- neither the `Debug` quoting of a boxed `String` nor the
/// `(os error N)` that `io::Error`'s `Display` appends.
#[test]
fn test_at_missing_command_file_names_it_without_rust_artifacts() {
    let output = at_command(&["-f", "/nonexistent_at_probe_zz", "noon"], "");
    let stderr = String::from_utf8_lossy(&output.stderr).to_string();

    assert!(
        stderr.starts_with("at: "),
        "every diagnostic must name the utility: {stderr:?}"
    );
    assert!(
        stderr.contains("/nonexistent_at_probe_zz"),
        "the diagnostic must name the file it could not open: {stderr:?}"
    );
    assert!(
        !stderr.contains("(os error"),
        "Rust's errno parenthetical must not reach the user: {stderr:?}"
    );
    assert!(
        !stderr.contains('"'),
        "the Debug quoting of a boxed String must not reach the user: {stderr:?}"
    );
    assert_eq!(output.status.code(), Some(1));
}

/// `at -l at_job_id` must say so when the id is not in the spool, and must
/// not exit 0 after saying it.
///
/// Two bugs stacked here. `main` returned `Ok(())` without consulting
/// `plib::diag::exit_status()`, so the "no such job" diagnostic did not reach
/// the status -- and an `if list.is_empty() { return Ok(()) }` fired *before*
/// the id was ever looked up, so against an empty spool there was no
/// diagnostic at all: silence and exit 0.
#[test]
fn test_at_list_reports_a_job_id_that_is_not_there() {
    // Empty spool: the early return used to swallow the lookup entirely.
    let empty = at_command(&["-l", "99999"], "");
    let stderr = String::from_utf8_lossy(&empty.stderr).to_string();
    assert!(
        stderr.contains("99999"),
        "an absent job id must be reported even when the spool is empty: {stderr:?}"
    );
    assert!(
        stderr.starts_with("at: "),
        "every diagnostic must name the utility: {stderr:?}"
    );
    assert_ne!(
        empty.status.code(),
        Some(0),
        "at must not exit 0 after diagnosing an absent job id"
    );
    assert_eq!(
        String::from_utf8_lossy(&empty.stdout),
        "",
        "nothing is listed when nothing matched"
    );
}

/// The same, with a real job in the spool -- so the failure cannot be blamed
/// on the spool being empty, and so the listing of a *present* id is shown
/// still to work alongside it.
#[test]
fn test_at_list_mixes_a_present_and_an_absent_job_id() {
    let _guard = TEST_MUTEX.lock().unwrap_or_else(|e| e.into_inner());
    let dir = tempdir().expect("tempdir");
    let spool = dir.path().join("spool");
    fs::create_dir_all(&spool).unwrap();
    let allow = dir.path().join("at.allow");
    fs::write(&allow, format!("{}\n", whoami())).unwrap();

    let at = |args: &[&str], stdin: &str| -> std::process::Output {
        use std::io::Write;
        let mut child = std::process::Command::new(plib::testing::get_binary_path("at"))
            .args(args)
            .env("AT_JOB_DIR", &spool)
            .env("AT_ALLOW", &allow)
            .env("TZ", "UTC")
            .env("LC_ALL", "C")
            .env_remove("AT_DENY")
            .stdin(std::process::Stdio::piped())
            .stdout(std::process::Stdio::piped())
            .stderr(std::process::Stdio::piped())
            .spawn()
            .expect("spawn at");
        child
            .stdin
            .as_mut()
            .unwrap()
            .write_all(stdin.as_bytes())
            .unwrap();
        child.wait_with_output().unwrap()
    };

    let submitted = at(&["-t", "210001011200.00"], "true\n");
    assert!(
        submitted.status.success(),
        "submission must succeed: {}",
        String::from_utf8_lossy(&submitted.stderr)
    );

    // Job 1 exists; 99999 does not. The present one is listed, the absent one
    // is diagnosed, and the status reflects the diagnostic.
    let out = at(&["-l", "1", "99999"], "");
    let stdout = String::from_utf8_lossy(&out.stdout).to_string();
    let stderr = String::from_utf8_lossy(&out.stderr).to_string();

    assert!(
        stdout.contains('1'),
        "the job that is present must still be listed: {stdout:?}"
    );
    assert!(
        stderr.contains("99999"),
        "the job that is absent must be diagnosed: {stderr:?}"
    );
    assert_ne!(
        out.status.code(),
        Some(0),
        "at must not exit 0 after diagnosing an absent job id"
    );
}

// XBD 12.2, Guideline 7: an option-argument may begin with '-'. Each option
// below used to have the word after it refused as an unknown option.
#[test]
fn option_argument_may_begin_with_hyphen() {
    for opt in ["-f", "-q", "-t"] {
        plib::testing::assert_hyphen_option_argument("at", &[opt, "-zq", "--help"]);
    }
}

// The job script carries the environment and the working directory byte for
// byte: an entry that is not valid UTF-8 made at panic, and a directory name
// that is not valid UTF-8 was mangled so the job could not `cd` back to it.
// An inherited name that is not a shell name cannot be assigned in the
// script and is left out rather than written as a broken command.
#[test]
fn test_at_non_utf8_environment_and_directory() {
    use plib::testing::os_bytes;
    use std::io::Write;

    let _guard = TEST_MUTEX.lock().unwrap_or_else(|e| e.into_inner());
    let dir = tempdir().expect("tempdir");
    let spool = dir.path().join("spool");
    fs::create_dir_all(&spool).unwrap();
    let allow = dir.path().join("at.allow");
    fs::write(&allow, format!("{}\n", whoami())).unwrap();
    // Where the filesystem refuses a name that is not UTF-8 (macOS APFS), the
    // directory falls back to a plain name and only the environment is
    // non-UTF-8.
    let cwd = plib::testing::create_non_utf8(dir.path(), b"cwd\xff", |p| fs::create_dir(p))
        .unwrap_or_else(|| {
            let cwd = dir.path().join("cwd");
            fs::create_dir(&cwd).unwrap();
            cwd
        });

    let mut child = std::process::Command::new(plib::testing::get_binary_path("at"))
        .args(["-m", "now", "+", "1", "hour"])
        .current_dir(&cwd)
        .env("AT_JOB_DIR", &spool)
        .env("AT_ALLOW", &allow)
        .env_remove("AT_DENY")
        .env("POSIXUTILS_K", os_bytes(b"eh zero \xa0"))
        .env(os_bytes(b"POSIXUTILS_\xff"), "v")
        .stdin(std::process::Stdio::piped())
        .stdout(std::process::Stdio::piped())
        .stderr(std::process::Stdio::piped())
        .spawn()
        .expect("spawn at");
    child
        .stdin
        .as_mut()
        .unwrap()
        .write_all(b"printf '%s|' \"$POSIXUTILS_K\"; pwd\n")
        .unwrap();
    let out = child.wait_with_output().unwrap();
    assert!(out.status.success(), "at failed: {out:?}");

    let job = only_job_file(&spool);
    let run = std::process::Command::new("/bin/sh")
        .arg(&job)
        .env_clear()
        .current_dir("/")
        .output()
        .unwrap();
    assert!(run.stderr.is_empty(), "job stderr: {run:?}");
    let mut expected = b"eh zero \xa0|".to_vec();
    expected.extend_from_slice(cwd.canonicalize().unwrap().as_os_str().as_encoded_bytes());
    expected.push(b'\n');
    assert_eq!(run.stdout, expected);
}

// A failed write of the help text is a write error, not a silent success.
#[cfg(target_os = "linux")]
#[test]
fn help_write_error_on_full_device() {
    plib::testing::assert_write_error_message_on_full_device("at", &["--help"], b"", 1);
}

// ============================================================================
// timespec grammar
// ============================================================================

/// Submit `/dev/null` as a job at `timespec` and return the submission notice
/// (or the diagnostic) and the exit status.
fn submit_at(timespec: &[&str]) -> (String, Option<i32>) {
    let mut args = vec!["-f", "/dev/null"];
    args.extend_from_slice(timespec);
    let out = at_command(&args, "");
    (
        String::from_utf8_lossy(&out.stderr).into_owned(),
        out.status.code(),
    )
}

/// A wallclock time with no `:` used to swallow everything after it, so the
/// job was scheduled today and the date silently ignored.
#[test]
fn test_at_wallclock_time_keeps_its_date() {
    assert_eq!(
        submit_at(&["5pm", "JAN1,2100"]),
        ("job 1 at Fri Jan  1 17:00:00 2100\n".to_string(), Some(0))
    );
    assert_eq!(
        submit_at(&["0815am", "jan", "1,", "2100"]),
        ("job 1 at Fri Jan  1 08:15:00 2100\n".to_string(), Some(0))
    );
}

/// 12am is midnight and 12pm noon; a wallclock hour above 12 is refused.
#[test]
fn test_at_twelve_am_and_pm() {
    assert_eq!(
        submit_at(&["12am", "JAN1,2100"]),
        ("job 1 at Fri Jan  1 00:00:00 2100\n".to_string(), Some(0))
    );
    assert_eq!(
        submit_at(&["12:30pm", "JAN1,2100"]),
        ("job 1 at Fri Jan  1 12:30:00 2100\n".to_string(), Some(0))
    );
    let (stderr, status) = submit_at(&["13am", "JAN1,2100"]);
    assert!(stderr.starts_with("at: invalid hour"), "{stderr:?}");
    assert_eq!(status, Some(1));
}

/// A time of digits alone followed by a date -- the shape of the standard's
/// `at -m 0730 tomorrow` -- used to panic.
#[test]
fn test_at_digit_time_followed_by_a_date() {
    assert_eq!(
        submit_at(&["0730", "JAN1,2100"]),
        ("job 1 at Fri Jan  1 07:30:00 2100\n".to_string(), Some(0))
    );
    assert_eq!(
        submit_at(&["9", "jan", "1,2100"]),
        ("job 1 at Fri Jan  1 09:00:00 2100\n".to_string(), Some(0))
    );
}

/// Keywords are matched without regard to case, full names are accepted, and
/// tokens may run together, as in the standard's `8 :15amjan24`.
#[test]
fn test_at_keywords_ignore_case_and_may_run_together() {
    assert_eq!(
        submit_at(&["8", ":15amjan24,2100"]),
        ("job 1 at Sun Jan 24 08:15:00 2100\n".to_string(), Some(0))
    );
    assert_eq!(
        submit_at(&["NOON", "January", "24,", "2100"]),
        ("job 1 at Sun Jan 24 12:00:00 2100\n".to_string(), Some(0))
    );
    assert_eq!(
        submit_at(&["17", "UTC", "jan24,2100", "+", "30minutes"]),
        ("job 1 at Sun Jan 24 17:30:00 2100\n".to_string(), Some(0))
    );
}

/// `time increment` with no date is part of the grammar.
#[test]
fn test_at_time_with_increment_and_no_date() {
    let (stderr, status) = submit_at(&["noon", "+", "1", "day"]);
    assert!(stderr.starts_with("job 1 at "), "{stderr:?}");
    assert_eq!(status, Some(0));
}

/// Input that used to slice a string out of bounds, or inside a character,
/// is diagnosed rather than crashing.
#[test]
fn test_at_malformed_timespec_is_diagnosed_not_a_panic() {
    for timespec in [
        &["5x"][..],
        &["5:30x"],
        &["é"],
        &["noon€"],
        &["1453", "tomorrowé"],
    ] {
        let (stderr, status) = submit_at(timespec);
        assert!(stderr.starts_with("at: "), "{timespec:?}: {stderr:?}");
        assert!(!stderr.contains("panicked"), "{timespec:?}: {stderr:?}");
        assert_eq!(status, Some(1), "{timespec:?}");
    }
}

/// A time that has already passed is refused, not moved a year on: the old
/// code scheduled `noon JAN1,2020` for 2021, which was still past, so the job
/// ran at once.
#[test]
fn test_at_past_time_is_too_late() {
    for timespec in [&["noon", "JAN1,2020"][..], &["-t", "202001010000"]] {
        let (stderr, status) = submit_at(timespec);
        assert_eq!(
            stderr, "at: too late: that time has already passed\n",
            "{timespec:?}"
        );
        assert_eq!(status, Some(1), "{timespec:?}");
    }
}

/// A month or a year is a calendar step: it used to be a fixed 30.4 or
/// 365.25 days, so `noon + 1 year` ran at 18:00.
#[test]
fn test_at_calendar_increments_keep_the_time_of_day() {
    assert_eq!(
        submit_at(&["noon", "JAN1,2100", "+", "1", "year"]),
        ("job 1 at Sat Jan  1 12:00:00 2101\n".to_string(), Some(0))
    );
    assert_eq!(
        submit_at(&["noon", "JAN1,2100", "next", "month"]),
        ("job 1 at Mon Feb  1 12:00:00 2100\n".to_string(), Some(0))
    );
}

// ============================================================================
// Spool handling
// ============================================================================

/// The job-number sequence file lives in the spool even when `AT_JOB_DIR`
/// has no trailing slash; it used to be created beside it, as `<dir>.SEQ`.
#[test]
fn test_at_sequence_file_is_inside_the_spool() {
    let _guard = TEST_MUTEX.lock().unwrap_or_else(|e| e.into_inner());
    let dir = tempdir().expect("tempdir");
    let spool = dir.path().join("spool");
    fs::create_dir_all(&spool).unwrap();

    let out = std::process::Command::new(plib::testing::get_binary_path("at"))
        .args(["-f", "/dev/null", "noon", "JAN1,2100"])
        .env("AT_JOB_DIR", &spool)
        .env("AT_ALLOW", "/nonexistent/posixutils/at.allow")
        .env("AT_DENY", "/dev/null")
        .output()
        .expect("spawn at");
    assert!(out.status.success(), "{out:?}");

    assert!(
        spool.join(".SEQ").is_file(),
        "the sequence file must be in the spool"
    );
    assert!(
        !dir.path().join("spool.SEQ").exists(),
        "nothing may be written beside the spool"
    );
}

/// A user `at.allow` does not name is refused before anything touches the
/// spool: not even the job-number sequence file may be created.
#[test]
fn test_at_denied_user_leaves_the_spool_untouched() {
    let _guard = TEST_MUTEX.lock().unwrap_or_else(|e| e.into_inner());
    let dir = tempdir().expect("tempdir");
    let spool = dir.path().join("spool");
    fs::create_dir_all(&spool).unwrap();
    let allow = dir.path().join("at.allow");
    fs::write(&allow, "definitely-not-this-user\n").unwrap();

    let out = std::process::Command::new(plib::testing::get_binary_path("at"))
        .args(["-f", "/dev/null", "noon", "JAN1,2100"])
        .env("AT_JOB_DIR", &spool)
        .env("AT_ALLOW", &allow)
        .env_remove("AT_DENY")
        .output()
        .expect("spawn at");
    assert_eq!(out.status.code(), Some(1), "{out:?}");
    let left: Vec<_> = fs::read_dir(&spool).unwrap().collect();
    assert!(left.is_empty(), "the spool must be untouched: {left:?}");
}

/// A job that cannot be written in full is not scheduled at all
/// (CONSEQUENCES OF ERRORS).  The job file used to be created under its final
/// name and then written, so a failed write left a truncated script behind
/// that crond would run.  The file-size limit stands in for a full disk.
#[test]
fn test_at_failed_write_leaves_no_job() {
    let _guard = TEST_MUTEX.lock().unwrap_or_else(|e| e.into_inner());
    let dir = tempdir().expect("tempdir");
    let spool = dir.path().join("spool");
    fs::create_dir_all(&spool).unwrap();
    let big = dir.path().join("big");
    fs::write(&big, "echo line of a long job\n".repeat(10_000)).unwrap();

    // SIGXFSZ is ignored so the write fails with EFBIG instead of killing at;
    // a disposition of "ignore" survives exec.
    let out = std::process::Command::new("/bin/sh")
        .arg("-c")
        .arg("trap '' XFSZ; ulimit -f 64; exec \"$0\" -f \"$1\" noon JAN1,2100")
        .arg(plib::testing::get_binary_path("at"))
        .arg(&big)
        .env("AT_JOB_DIR", &spool)
        .env("AT_ALLOW", "/nonexistent/posixutils/at.allow")
        .env("AT_DENY", "/dev/null")
        .output()
        .expect("spawn sh");
    let stderr = String::from_utf8_lossy(&out.stderr);
    assert_eq!(out.status.code(), Some(1), "{stderr}");
    assert!(stderr.starts_with("at: "), "{stderr:?}");

    let left: Vec<String> = fs::read_dir(&spool)
        .unwrap()
        .map(|e| e.unwrap().file_name().to_string_lossy().into_owned())
        .filter(|name| name != ".SEQ")
        .collect();
    assert!(left.is_empty(), "nothing but .SEQ may remain: {left:?}");
}

/// A spool entry with a job-like name that is not one -- here a multibyte
/// character across the boundary of the job-number field -- is passed over;
/// it used to make `at -l` panic.
#[test]
fn test_at_list_skips_a_malformed_spool_name() {
    let _guard = TEST_MUTEX.lock().unwrap_or_else(|e| e.into_inner());
    let dir = tempdir().expect("tempdir");
    let spool = dir.path().join("spool");
    fs::create_dir_all(&spool).unwrap();
    fs::write(spool.join("a0000\u{e9}0000000"), "").unwrap();
    fs::write(spool.join("a+0001041a0e81"), "").unwrap();
    fs::write(spool.join("a00002041a0e81"), "").unwrap();

    let out = std::process::Command::new(plib::testing::get_binary_path("at"))
        .arg("-l")
        .env("AT_JOB_DIR", &spool)
        .env("TZ", "UTC")
        .env("LC_ALL", "C")
        .output()
        .expect("spawn at");
    assert_eq!(out.status.code(), Some(0), "{out:?}");
    assert_eq!(
        String::from_utf8_lossy(&out.stdout),
        "2\tThu Nov  4 05:53:00 2100\n"
    );
}

/// `-r` with an operand that names no job still removes the others: XCU 1.4
/// has a utility diagnose the operand and go on to the next.  It used to stop
/// at the first failure, leaving later jobs queued.
#[test]
fn test_at_remove_continues_past_a_missing_job() {
    let _guard = TEST_MUTEX.lock().unwrap_or_else(|e| e.into_inner());
    let dir = tempdir().expect("tempdir");
    let spool = dir.path().join("spool");
    fs::create_dir_all(&spool).unwrap();
    let at = |args: &[&str]| {
        std::process::Command::new(plib::testing::get_binary_path("at"))
            .args(args)
            .env("AT_JOB_DIR", &spool)
            .env("AT_ALLOW", "/nonexistent/posixutils/at.allow")
            .env("AT_DENY", "/dev/null")
            .env("TZ", "UTC")
            .output()
            .expect("spawn at")
    };
    assert!(at(&["-f", "/dev/null", "noon", "JAN1,2100"])
        .status
        .success());
    assert!(at(&["-f", "/dev/null", "noon", "JAN2,2100"])
        .status
        .success());

    let out = at(&["-r", "1", "99", "2"]);
    assert_eq!(
        String::from_utf8_lossy(&out.stderr),
        "at: no such job: 99\n"
    );
    assert_eq!(out.status.code(), Some(1));
    let left: Vec<String> = fs::read_dir(&spool)
        .unwrap()
        .map(|e| e.unwrap().file_name().to_string_lossy().into_owned())
        .filter(|name| name != ".SEQ")
        .collect();
    assert!(left.is_empty(), "jobs 1 and 2 must both be gone: {left:?}");
}

/// Job numbers run from 1 to 0xfffff and then wrap, and a number a queued
/// job still holds is never handed out again.  It used to be: the counter
/// wrapped to 0 without looking at the spool, so two jobs could share a
/// number and `-l`, keyed by number, showed only one of them.
#[test]
fn test_at_job_numbers_wrap_and_skip_queued_jobs() {
    let _guard = TEST_MUTEX.lock().unwrap_or_else(|e| e.into_inner());
    let dir = tempdir().expect("tempdir");
    let spool = dir.path().join("spool");
    fs::create_dir_all(&spool).unwrap();
    fs::write(spool.join(".SEQ"), "ffffe").unwrap();
    fs::write(spool.join("a00001041a0e81"), "").unwrap();
    fs::write(spool.join("b00002041a0e81"), "").unwrap();

    let submit = || {
        let out = std::process::Command::new(plib::testing::get_binary_path("at"))
            .args(["-f", "/dev/null", "noon", "JAN1,2100"])
            .env("AT_JOB_DIR", &spool)
            .env("AT_ALLOW", "/nonexistent/posixutils/at.allow")
            .env("AT_DENY", "/dev/null")
            .env("TZ", "UTC")
            .env("LC_ALL", "C")
            .output()
            .expect("spawn at");
        String::from_utf8_lossy(&out.stderr).into_owned()
    };
    assert_eq!(submit(), "job 1048575 at Fri Jan  1 12:00:00 2100\n");
    assert_eq!(submit(), "job 3 at Fri Jan  1 12:00:00 2100\n");
}

/// Commands that are not valid UTF-8 -- from standard input or from `-f` --
/// go into the job byte for byte.  Both used to be refused with "stream did
/// not contain valid UTF-8".
#[test]
fn test_at_non_utf8_commands_are_kept() {
    use std::io::Write;

    let _guard = TEST_MUTEX.lock().unwrap_or_else(|e| e.into_inner());
    let dir = tempdir().expect("tempdir");
    let commands = b"echo caf\xe9\n";
    let script = dir.path().join("script");
    fs::write(&script, commands).unwrap();

    for from_file in [false, true] {
        let spool = dir.path().join(format!("spool-{from_file}"));
        fs::create_dir_all(&spool).unwrap();
        let mut cmd = std::process::Command::new(plib::testing::get_binary_path("at"));
        if from_file {
            cmd.arg("-f").arg(&script);
        }
        let mut child = cmd
            .args(["noon", "JAN1,2100"])
            .env("AT_JOB_DIR", &spool)
            .env("AT_ALLOW", "/nonexistent/posixutils/at.allow")
            .env("AT_DENY", "/dev/null")
            .stdin(std::process::Stdio::piped())
            .stderr(std::process::Stdio::piped())
            .spawn()
            .expect("spawn at");
        let mut stdin = child.stdin.take().unwrap();
        if !from_file {
            stdin.write_all(commands).unwrap();
        }
        drop(stdin);
        let out = child.wait_with_output().unwrap();
        assert!(out.status.success(), "from_file={from_file}: {out:?}");

        let job = fs::read(only_job_file(&spool)).unwrap();
        assert!(
            job.ends_with(commands),
            "from_file={from_file}: the job must end with the commands verbatim"
        );
    }
}

/// `-t` takes the `touch -t` form, through the parser `touch` uses: a
/// leap second of 60 is accepted (as 59), and a malformed one refused.
#[test]
fn test_at_t_accepts_a_leap_second() {
    assert_eq!(
        submit_at(&["-t", "210001011200.60"]),
        ("job 1 at Fri Jan  1 12:00:59 2100\n".to_string(), Some(0))
    );
    let (stderr, status) = submit_at(&["-t", "210001011200.6"]);
    assert_eq!(stderr, "at: invalid time format: '210001011200.6'\n");
    assert_eq!(status, Some(1));
}

/// A time past early 2106 -- where seconds since the epoch leave 32 bits --
/// is scheduled; the spool name counts minutes.  It used to be refused at
/// submission after the timespec had been accepted.
#[test]
fn test_at_schedules_past_2106() {
    assert_eq!(
        submit_at(&["noon", "jan", "1,", "2200"]),
        ("job 1 at Wed Jan  1 12:00:00 2200\n".to_string(), Some(0))
    );
    assert_eq!(
        submit_at(&["-t", "999912312359"]),
        ("job 1 at Fri Dec 31 23:59:00 9999\n".to_string(), Some(0))
    );
}

/// `now` followed by a date, as in the standard's `at now tomorrow <
/// my.daily` (EXAMPLES item 4), schedules the current time of day on that
/// date.
#[test]
fn test_at_now_tomorrow() {
    let (stderr, status) = submit_at(&["now", "tomorrow"]);
    assert!(stderr.starts_with("job 1 at "), "{stderr:?}");
    assert_eq!(status, Some(0));
}

// LC_TIME names are written in the locale's own encoding: under a Latin-1
// locale the submission notice and the -l listing of a February job show
// f\xe9vr., not an English or "Invalid time" date.
#[test]
fn test_at_latin1_month_name() {
    let _lock = TEST_MUTEX.lock().unwrap_or_else(|e| e.into_inner());
    let Some(locale) = plib::testing::latin1_french_locale() else {
        return;
    };
    let (_temp_dir, dir_path) = setup_test_env();
    fs::create_dir(&dir_path).expect("Unable to create test directory");

    let mut env: Vec<(&str, &str)> = vec![
        ("AT_JOB_DIR", &dir_path),
        ("TZ", "UTC"),
        ("AT_ALLOW", "/nonexistent/posixutils/at.allow"),
        ("AT_DENY", "/dev/null"),
    ];
    env.extend(locale.iter().map(|(k, v)| (k.as_str(), v.as_str())));
    let has_fevr = |bytes: &[u8]| bytes.windows(4).any(|w| w == b"f\xe9vr");

    let submit = plib::testing::run_test_base_with_env(
        "at",
        &["-t".to_string(), "210002151200".to_string()],
        b"true\n",
        &env,
    );
    assert!(submit.status.success(), "{submit:?}");
    assert!(has_fevr(&submit.stderr), "{submit:?}");

    let list = plib::testing::run_test_base_with_env("at", &["-l".to_string()], b"", &env);
    assert!(list.status.success(), "{list:?}");
    assert!(has_fevr(&list.stdout), "{list:?}");
}
