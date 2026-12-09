//
// Copyright (c) 2026 Jeff Garzik
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//

//! Integration tests for `batch`.
//!
//! `batch` had no tests at all, which is how #B9 (command duplication) and the
//! ungated prompts survived. Every test here drives the real binary with the
//! spool and allow-file redirected via `AT_JOB_DIR` / `AT_ALLOW`, so nothing
//! needs root or a writable `/var/spool`.

use plib::tmp::{tempdir, TempDir};
use std::fs;
use std::io::Write;
use std::process::{Command, Stdio};

/// The identity `batch` itself resolves: `getpwuid(getuid())`.
fn whoami() -> String {
    plib::user::get_by_uid(unsafe { libc::getuid() })
        .expect("no passwd entry for the test user")
        .name
        .to_string_lossy()
        .into_owned()
}

struct Run {
    code: i32,
    stdout: String,
    stderr: String,
    dir: TempDir,
}

impl Run {
    /// The single job file written into the spool.  The job-number sequence
    /// file, `.SEQ`, lives there too and is not a job.
    fn job_name(&self) -> String {
        let mut names: Vec<String> = fs::read_dir(self.dir.path().join("spool"))
            .unwrap()
            .map(|e| e.unwrap().file_name().to_string_lossy().to_string())
            .filter(|name| !name.starts_with('.'))
            .collect();
        assert_eq!(names.len(), 1, "expected exactly one job file: {:?}", names);
        names.pop().unwrap()
    }

    fn job_body(&self) -> String {
        let name = self.job_name();
        fs::read_to_string(self.dir.path().join("spool").join(name)).unwrap()
    }
}

/// Feed `data` to `child`'s stdin and close the pipe, ignoring `BrokenPipe`
/// when the child exits before reading stdin (e.g. invalid arguments, `--help`,
/// or access denied).
fn write_stdin(child: &mut std::process::Child, data: &[u8]) {
    if let Some(mut stdin) = child.stdin.take() {
        if let Err(e) = stdin.write_all(data) {
            assert_eq!(
                e.kind(),
                std::io::ErrorKind::BrokenPipe,
                "unexpected stdin write error: {e}"
            );
        }
    }
}

/// Run `bin` with `stdin_data`, spool redirected into a fresh tempdir.
fn run(bin: &str, args: &[&str], stdin_data: &str) -> Run {
    let dir = tempdir().unwrap();
    let spool = dir.path().join("spool");
    fs::create_dir_all(&spool).unwrap();
    let allow = dir.path().join("at.allow");
    fs::write(&allow, format!("{}\n", whoami())).unwrap();

    let mut child = Command::new(plib::testing::get_binary_path(bin))
        .args(args)
        .env("AT_JOB_DIR", &spool)
        .env("AT_ALLOW", &allow)
        .env_remove("AT_DENY")
        .env("TZ", "UTC")
        .env("LC_ALL", "C")
        .env("SHELL", "/bin/sh")
        .stdin(Stdio::piped())
        .stdout(Stdio::piped())
        .stderr(Stdio::piped())
        .spawn()
        .expect("spawn");
    write_stdin(&mut child, stdin_data.as_bytes());
    let out = child.wait_with_output().unwrap();
    Run {
        code: out.status.code().unwrap_or(-1),
        stdout: String::from_utf8_lossy(&out.stdout).to_string(),
        stderr: String::from_utf8_lossy(&out.stderr).to_string(),
        dir,
    }
}

#[test]
fn test_batch_does_not_duplicate_commands() {
    // #B9: batch read stdin into a buffer it never cleared, so `read_line`
    // appended and every earlier line was pushed again on each iteration --
    // a three-line job executed its first two lines twice. Silent, and
    // destructive for any non-idempotent command.
    let r = run("batch", &[], "echo one\necho two\necho three\n");
    assert_eq!(r.code, 0, "batch failed: {}", r.stderr);

    let body = r.job_body();
    for cmd in ["echo one", "echo two", "echo three"] {
        assert_eq!(
            body.matches(cmd).count(),
            1,
            "{:?} must appear exactly once in the job script:\n{}",
            cmd,
            body
        );
    }
}

#[test]
fn test_batch_uses_queue_b() {
    // POSIX: batch is `at -q b`. The queue letter is the first character of
    // the spool filename.
    let r = run("batch", &[], "true\n");
    assert_eq!(r.code, 0, "batch failed: {}", r.stderr);
    let name = r.job_name();
    assert!(
        name.starts_with('b'),
        "batch jobs belong in queue b, got {:?}",
        name
    );
}

#[test]
fn test_batch_submission_notice_goes_to_stderr() {
    // POSIX at STDERR (85018): "job %s at %s\n". stdout is reserved for the
    // -l listing, so nothing belongs there on submission.
    let r = run("batch", &[], "true\n");
    assert_eq!(r.code, 0, "batch failed: {}", r.stderr);
    assert!(
        r.stderr.starts_with("job "),
        "submission notice must be on stderr, got {:?}",
        r.stderr
    );
    assert_eq!(
        r.stdout, "",
        "nothing may be written to stdout on submission, got {:?}",
        r.stdout
    );
}

#[test]
fn test_batch_does_not_prompt_when_stdin_is_not_a_terminal() {
    // batch wrote the banner and an `at> ` prompt per line unconditionally,
    // so a pipeline got prompt noise interleaved into stdout -- and the banner
    // announced the wrong utility (#B8).
    let r = run("batch", &[], "echo one\necho two\n");
    assert!(!r.stdout.contains("at>"), "no prompts: {:?}", r.stdout);
    assert!(!r.stdout.contains("batch>"), "no prompts: {:?}", r.stdout);
    assert!(!r.stdout.contains("<EOT>"), "no EOT marker: {:?}", r.stdout);
}

#[test]
fn test_batch_equivalent_to_at_q_b() {
    // #B7 made batch a thin `at -q b -m now` wrapper. Nothing pinned that
    // equivalence, so a drift would have been silent.
    let via_batch = run("batch", &[], "echo hello\n");
    let via_at = run("at", &["-q", "b", "-m", "now"], "echo hello\n");
    assert_eq!(via_batch.code, 0, "batch: {}", via_batch.stderr);
    assert_eq!(via_at.code, 0, "at: {}", via_at.stderr);

    assert_eq!(
        via_batch.job_name().chars().next(),
        via_at.job_name().chars().next(),
        "both must land in the same queue"
    );

    // Compare the structural parts of the script only.
    //
    // The job embeds the submitter's entire environment, per POSIX, so the two
    // runs' env blocks differ by this run's tempdir -- and, because sibling
    // tests mutate process-global env via set_var, can differ under
    // parallelism for reasons that have nothing to do with batch. Dropping the
    // `NAME='value'; export NAME` lines and the atrun uid/gid banner leaves
    // exactly what this test is about: interpreter, umask, mail flag, working
    // directory and the command itself.
    let is_env_export = |l: &str| {
        l.split_once('=').is_some_and(|(name, _)| {
            !name.is_empty() && name.chars().all(|c| c.is_ascii_alphanumeric() || c == '_')
        }) && l.ends_with(|c: char| c.is_ascii_alphanumeric() || c == '_')
            && l.contains("; export ")
    };
    let strip = |s: String| {
        s.lines()
            .filter(|l| !l.starts_with("# atrun") && !is_env_export(l))
            .collect::<Vec<_>>()
            .join("\n")
    };
    assert_eq!(
        strip(via_batch.job_body()),
        strip(via_at.job_body()),
        "batch must generate the same script as `at -q b -m now`"
    );
}

#[test]
fn test_batch_respects_the_allow_file() {
    // A user absent from at.allow must be refused, and no job filed.
    let dir = tempdir().unwrap();
    let spool = dir.path().join("spool");
    fs::create_dir_all(&spool).unwrap();
    let allow = dir.path().join("at.allow");
    fs::write(&allow, "definitely-not-this-user\n").unwrap();

    let mut child = Command::new(plib::testing::get_binary_path("batch"))
        .env("AT_JOB_DIR", &spool)
        .env("AT_ALLOW", &allow)
        .env_remove("AT_DENY")
        .stdin(Stdio::piped())
        .stdout(Stdio::piped())
        .stderr(Stdio::piped())
        .spawn()
        .expect("spawn batch");
    write_stdin(&mut child, b"true\n");
    let out = child.wait_with_output().unwrap();

    assert_ne!(out.status.code(), Some(0), "a denied user must fail");
    assert_eq!(
        fs::read_dir(&spool).unwrap().count(),
        0,
        "no job may be filed for a denied user"
    );
}

/// A spool `batch` cannot write must be reported as one `batch: <path>:
/// <message>` line.
///
/// The message came from `NextJobError`'s Display, which carried no path,
/// rendered the `io::Error` with `{err}` so Rust's " (os error 13)" reached
/// the user, and used `writeln!` inside `Display` -- so the caller's own
/// newline produced a stray blank line. `print_err_and_exit` then wrote it
/// with no utility prefix at all.
#[test]
fn test_batch_unwritable_spool_names_utility_path_and_reason() {
    use std::os::unix::fs::PermissionsExt;

    let dir = plib::tmp::tempdir().expect("tempdir");
    let spool = dir.path().join("spool");
    std::fs::create_dir_all(&spool).unwrap();
    let allow = dir.path().join("at.allow");
    std::fs::write(&allow, format!("{}\n", whoami())).unwrap();
    // Read+execute but not write: the job-id sequence file cannot be created.
    std::fs::set_permissions(&spool, std::fs::Permissions::from_mode(0o500)).unwrap();

    let out = {
        let mut child = std::process::Command::new(plib::testing::get_binary_path("batch"))
            .env("AT_JOB_DIR", &spool)
            .env("AT_ALLOW", &allow)
            .env("LC_ALL", "C")
            .env_remove("AT_DENY")
            .stdin(std::process::Stdio::piped())
            .stdout(std::process::Stdio::piped())
            .stderr(std::process::Stdio::piped())
            .spawn()
            .expect("spawn batch");
        write_stdin(&mut child, b"true\n");
        child.wait_with_output().unwrap()
    };

    // Restore write permission so the tempdir can be cleaned up.
    let _ = std::fs::set_permissions(&spool, std::fs::Permissions::from_mode(0o700));

    let stderr = String::from_utf8_lossy(&out.stderr).to_string();

    assert!(
        stderr.starts_with("batch: "),
        "every diagnostic must name the utility: {stderr:?}"
    );
    assert!(
        stderr.contains(spool.to_str().unwrap()),
        "the diagnostic must name the file it could not create: {stderr:?}"
    );
    assert!(
        !stderr.contains("(os error"),
        "Rust's errno parenthetical must not reach the user: {stderr:?}"
    );
    assert_eq!(
        stderr.lines().filter(|l| l.trim().is_empty()).count(),
        0,
        "a Display impl that ends the line makes the caller emit a blank one: {stderr:?}"
    );
    assert_ne!(out.status.code(), Some(0));
}

#[test]
fn test_batch_rejects_options_and_operands() {
    // POSIX batch specifies OPTIONS: None and OPERANDS: None.
    // Unknown flags and unexpected operands must fail without queuing a job.
    for args in [&["-z"][..], &["now"], &["--", "extra"]] {
        let r = run("batch", args, "true\n");
        assert_ne!(
            r.code, 0,
            "expected failure for batch {args:?}, got stdout={:?} stderr={:?}",
            r.stdout, r.stderr
        );
        assert!(
            !r.stderr.is_empty(),
            "expected diagnostic on stderr for batch {args:?}"
        );
        assert_eq!(
            fs::read_dir(r.dir.path().join("spool")).unwrap().count(),
            0,
            "no job may be filed for invalid args {args:?}"
        );
    }
}

#[test]
fn test_batch_accepts_double_dash_and_help_version() {
    // POSIX XBD 12.2 Guideline 10: `--` with no operands must succeed.
    let r = run("batch", &["--"], "true\n");
    assert_eq!(r.code, 0, "batch -- failed: {}", r.stderr);
    assert!(r.job_name().starts_with('b'));

    // Project-wide convention (NONPOSIX.md): -h/--help and -V/--version print
    // to stdout, exit 0, and do not read stdin or file a job.
    for flag in ["-h", "--help", "-V", "--version"] {
        let r = run("batch", &[flag], "true\n");
        assert_eq!(r.code, 0, "batch {flag} failed: {}", r.stderr);
        assert!(!r.stdout.is_empty(), "batch {flag} produced empty stdout");
        assert_eq!(
            fs::read_dir(r.dir.path().join("spool")).unwrap().count(),
            0,
            "batch {flag} must not queue a job"
        );
    }
}

#[test]
fn test_batch_denied_user_fails_before_reading_stdin() {
    // A denied user must be rejected immediately without blocking on stdin
    // or prompting for commands. Keep stdin open and verify batch exits fast.
    let dir = tempdir().unwrap();
    let spool = dir.path().join("spool");
    fs::create_dir_all(&spool).unwrap();
    let allow = dir.path().join("at.allow");
    fs::write(&allow, "definitely-not-this-user\n").unwrap();

    let mut child = Command::new(plib::testing::get_binary_path("batch"))
        .env("AT_JOB_DIR", &spool)
        .env("AT_ALLOW", &allow)
        .env_remove("AT_DENY")
        .stdin(Stdio::piped())
        .stdout(Stdio::piped())
        .stderr(Stdio::piped())
        .spawn()
        .expect("spawn batch");

    let _keep_stdin_open = child.stdin.take();
    let deadline = std::time::Instant::now() + std::time::Duration::from_secs(2);
    let status = loop {
        if let Some(status) = child.try_wait().unwrap() {
            break Some(status);
        }
        if std::time::Instant::now() >= deadline {
            let _ = child.kill();
            let _ = child.wait();
            break None;
        }
        std::thread::sleep(std::time::Duration::from_millis(20));
    };

    let status = status.expect("batch blocked reading stdin instead of denying access upfront");
    assert_ne!(status.code(), Some(0));
    assert_eq!(fs::read_dir(&spool).unwrap().count(), 0);
}

#[test]
fn test_batch_at_deny_and_missing_access_files() {
    let dir = tempdir().unwrap();
    let spool = dir.path().join("spool");
    fs::create_dir_all(&spool).unwrap();
    let missing_allow = dir.path().join("no-such-at.allow");
    let deny = dir.path().join("at.deny");

    // Listed in at.deny (no at.allow): refused.
    fs::write(&deny, format!("{}\n", whoami())).unwrap();
    let mut child = Command::new(plib::testing::get_binary_path("batch"))
        .env("AT_JOB_DIR", &spool)
        .env("AT_ALLOW", &missing_allow)
        .env("AT_DENY", &deny)
        .stdin(Stdio::piped())
        .stdout(Stdio::piped())
        .stderr(Stdio::piped())
        .spawn()
        .unwrap();
    write_stdin(&mut child, b"true\n");
    let out = child.wait_with_output().unwrap();
    assert_ne!(out.status.code(), Some(0));
    assert_eq!(fs::read_dir(&spool).unwrap().count(), 0);

    // Neither file exists: non-root users are refused (POSIX XSI).
    if unsafe { libc::getuid() } != 0 {
        let missing_deny = dir.path().join("no-such-at.deny");
        let mut child = Command::new(plib::testing::get_binary_path("batch"))
            .env("AT_JOB_DIR", &spool)
            .env("AT_ALLOW", &missing_allow)
            .env("AT_DENY", &missing_deny)
            .stdin(Stdio::piped())
            .stdout(Stdio::piped())
            .stderr(Stdio::piped())
            .spawn()
            .unwrap();
        write_stdin(&mut child, b"true\n");
        let out = child.wait_with_output().unwrap();
        assert_ne!(out.status.code(), Some(0));
        assert_eq!(fs::read_dir(&spool).unwrap().count(), 0);
    }

    // Empty at.deny (no at.allow): global usage permitted (POSIX XSI).
    fs::write(&deny, "").unwrap();
    let mut child = Command::new(plib::testing::get_binary_path("batch"))
        .env("AT_JOB_DIR", &spool)
        .env("AT_ALLOW", &missing_allow)
        .env("AT_DENY", &deny)
        .env("TZ", "UTC")
        .env("LC_ALL", "C")
        .stdin(Stdio::piped())
        .stdout(Stdio::piped())
        .stderr(Stdio::piped())
        .spawn()
        .unwrap();
    write_stdin(&mut child, b"true\n");
    let out = child.wait_with_output().unwrap();
    assert_eq!(
        out.status.code(),
        Some(0),
        "empty at.deny must allow submission: {}",
        String::from_utf8_lossy(&out.stderr)
    );
}

#[test]
fn test_batch_mail_flag_non_utf8_commands_and_tz() {
    let dir = tempdir().unwrap();
    let spool = dir.path().join("spool");
    fs::create_dir_all(&spool).unwrap();
    let allow = dir.path().join("at.allow");
    fs::write(&allow, format!("{}\n", whoami())).unwrap();

    let payload = b"echo \xff\xfe\n";
    let mut child = Command::new(plib::testing::get_binary_path("batch"))
        .env("AT_JOB_DIR", &spool)
        .env("AT_ALLOW", &allow)
        .env_remove("AT_DENY")
        .env("TZ", "UTC")
        .env("LC_ALL", "C")
        .stdin(Stdio::piped())
        .stdout(Stdio::piped())
        .stderr(Stdio::piped())
        .spawn()
        .unwrap();
    write_stdin(&mut child, payload);
    let out = child.wait_with_output().unwrap();
    assert_eq!(
        out.status.code(),
        Some(0),
        "stderr={}",
        String::from_utf8_lossy(&out.stderr)
    );
    let stderr = String::from_utf8_lossy(&out.stderr);
    assert!(
        stderr.starts_with("job 1 at ") && stderr.ends_with('\n'),
        "unexpected stderr notice: {stderr:?}"
    );

    let job_file = fs::read_dir(&spool)
        .unwrap()
        .map(|e| e.unwrap().path())
        .find(|p| !p.file_name().unwrap().to_string_lossy().starts_with('.'))
        .expect("job file");
    let raw = fs::read(&job_file).unwrap();
    assert!(
        cron::spool::script_requests_mail(&raw),
        "batch must request mail (-m)"
    );
    assert!(
        raw.ends_with(payload),
        "non-UTF-8 command bytes must be preserved verbatim"
    );
}

#[cfg(target_os = "linux")]
#[test]
fn test_batch_non_utf8_spool_dir() {
    use std::ffi::OsStr;
    use std::os::unix::ffi::OsStrExt;

    let dir = tempdir().unwrap();
    let spool = dir.path().join(OsStr::from_bytes(b"spool_\xff"));
    fs::create_dir_all(&spool).unwrap();
    let allow = dir.path().join("at.allow");
    fs::write(&allow, format!("{}\n", whoami())).unwrap();

    let mut child = Command::new(plib::testing::get_binary_path("batch"))
        .env("AT_JOB_DIR", &spool)
        .env("AT_ALLOW", &allow)
        .env_remove("AT_DENY")
        .env("TZ", "UTC")
        .env("LC_ALL", "C")
        .stdin(Stdio::piped())
        .stdout(Stdio::piped())
        .stderr(Stdio::piped())
        .spawn()
        .unwrap();
    write_stdin(&mut child, b"true\n");
    let out = child.wait_with_output().unwrap();
    assert_eq!(
        out.status.code(),
        Some(0),
        "batch failed with non-UTF-8 AT_JOB_DIR: {}",
        String::from_utf8_lossy(&out.stderr)
    );
    assert!(spool.join(".SEQ").exists());
}
