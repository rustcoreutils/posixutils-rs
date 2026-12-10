//
// Copyright (c) 2024-2026 Jeff Garzik
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//

use std::fs;

use plib::testing::{run_test, run_test_u8, run_test_with_checker, TestPlan, TestPlanU8};
use plib::tmp::tempdir;

fn cat_test(args: &[&str], stdin: &str, expected_out: &str) {
    let str_args: Vec<String> = args.iter().map(|s| s.to_string()).collect();
    run_test(TestPlan {
        cmd: String::from("cat"),
        args: str_args,
        stdin_data: String::from(stdin),
        expected_out: String::from(expected_out),
        expected_err: String::new(),
        expected_exit_code: 0,
    });
}

#[test]
fn cat_no_args_reads_stdin() {
    cat_test(&[], "hello\nworld\n", "hello\nworld\n");
}

#[test]
fn cat_dash_is_stdin() {
    cat_test(&["-"], "abc\n", "abc\n");
}

#[test]
fn cat_u_flag_is_noop() {
    cat_test(&["-u"], "data\n", "data\n");
}

#[test]
fn cat_multiple_dash_reads_stdin_once() {
    // The first '-' consumes all of stdin; the second sees EOF. stdin is not
    // closed/reopened, so the result is the full input followed by nothing.
    cat_test(&["-", "-"], "line\n", "line\n");
}

#[test]
fn cat_file_operand() {
    let dir = tempdir().unwrap();
    let f = dir.path().join("file");
    fs::write(&f, "file contents\n").unwrap();
    cat_test(&[f.to_str().unwrap()], "", "file contents\n");
}

#[test]
fn cat_dash_among_files() {
    let dir = tempdir().unwrap();
    let f = dir.path().join("among");
    fs::write(&f, "A\n").unwrap();
    // file, then stdin (-), in order.
    cat_test(&[f.to_str().unwrap(), "-"], "B\n", "A\nB\n");
}

#[test]
fn cat_missing_file_sets_exit_and_continues() {
    let dir = tempdir().unwrap();
    let good = dir.path().join("good");
    fs::write(&good, "ok\n").unwrap();
    run_test_with_checker(
        TestPlan {
            cmd: String::from("cat"),
            args: vec![
                String::from("/no/such/file/xyz"),
                good.to_str().unwrap().to_string(),
            ],
            stdin_data: String::new(),
            expected_out: String::new(),
            expected_err: String::new(),
            expected_exit_code: 1,
        },
        |_, output| {
            // The good file is still written, and the exit status is non-zero.
            assert_eq!(String::from_utf8_lossy(&output.stdout), "ok\n");
            assert_eq!(output.status.code(), Some(1));
            assert!(String::from_utf8_lossy(&output.stderr).contains("/no/such/file/xyz"));
        },
    );
}

/// `cat` of a large file into a closed pipe must die by SIGPIPE.
/// See `plib::testing::assert_dies_by_sigpipe`.
#[test]
fn test_cat_dies_by_sigpipe_on_a_closed_pipe() {
    let dir = tempdir().unwrap();
    let big = dir.path().join("big");
    let body: String = (0..200_000).map(|n| format!("line {n}\n")).collect();
    std::fs::write(&big, body).unwrap();

    plib::testing::assert_dies_by_sigpipe("cat", &[big.to_str().unwrap()]);
}

/// Started with SIGPIPE ignored, `cat` into a closed pipe reports the write
/// error and exits 1 instead of dying by the signal it was told to ignore.
/// See `plib::testing::assert_epipe_when_sigpipe_ignored`.
#[test]
fn test_cat_reports_epipe_when_sigpipe_is_ignored() {
    let dir = tempdir().unwrap();
    let f = dir.path().join("f");
    std::fs::write(&f, "hello\n").unwrap();

    plib::testing::assert_epipe_when_sigpipe_ignored("cat", &[f.to_str().unwrap()], 1);
}

/// A write error on the last chunk is reported even when that chunk has no
/// <newline>: it sat in the line buffer until exit, where the error was lost
/// and `printf x | cat >/dev/full` exited 0. -u must not buffer it at all.
#[test]
fn test_cat_reports_write_error_on_final_partial_line() {
    plib::testing::assert_write_error_on_full_device("cat", &[], b"x", 1);
    plib::testing::assert_write_error_on_full_device("cat", &["-u"], b"x", 1);
    plib::testing::assert_write_error_on_full_device("cat", &["-v"], b"a\nb", 1);
}

/// Run `cat` with `args` on `stdin`, asserting stdout byte for byte.
fn cat_test_bytes(args: &[&str], stdin: &[u8], expected_out: &[u8]) {
    run_test_u8(TestPlanU8 {
        cmd: String::from("cat"),
        args: args.iter().map(|s| s.to_string()).collect(),
        stdin_data: stdin.to_vec(),
        expected_out: expected_out.to_vec(),
        expected_err: Vec::new(),
        expected_exit_code: 0,
    });
}

/// Every byte value, 0 to 255, in order.
fn all_bytes() -> Vec<u8> {
    (0..=255).collect()
}

/// GNU cat 9.4's `-v` rendering of `all_bytes()`: control characters as
/// `^X`, DEL as `^?`, and bytes above 127 as `M-` and the rendering of the
/// byte 128 below; tab and newline as they are (but `M-^I` and `M-^J`).
const ALL_BYTES_V: &str = "^@^A^B^C^D^E^F^G^H\t\n^K^L^M^N^O^P^Q^R^S^T^U^V^W^X^Y^Z^[^\\^]^^^_ !\"#$%&'()*+,-./0123456789:;<=>?@ABCDEFGHIJKLMNOPQRSTUVWXYZ[\\]^_`abcdefghijklmnopqrstuvwxyz{|}~^?M-^@M-^AM-^BM-^CM-^DM-^EM-^FM-^GM-^HM-^IM-^JM-^KM-^LM-^MM-^NM-^OM-^PM-^QM-^RM-^SM-^TM-^UM-^VM-^WM-^XM-^YM-^ZM-^[M-^\\M-^]M-^^M-^_M- M-!M-\"M-#M-$M-%M-&M-'M-(M-)M-*M-+M-,M--M-.M-/M-0M-1M-2M-3M-4M-5M-6M-7M-8M-9M-:M-;M-<M-=M->M-?M-@M-AM-BM-CM-DM-EM-FM-GM-HM-IM-JM-KM-LM-MM-NM-OM-PM-QM-RM-SM-TM-UM-VM-WM-XM-YM-ZM-[M-\\M-]M-^M-_M-`M-aM-bM-cM-dM-eM-fM-gM-hM-iM-jM-kM-lM-mM-nM-oM-pM-qM-rM-sM-tM-uM-vM-wM-xM-yM-zM-{M-|M-}M-~M-^?";

#[test]
fn cat_v_shows_nonprinting_bytes() {
    cat_test_bytes(&["-v"], &all_bytes(), ALL_BYTES_V.as_bytes());
    cat_test_bytes(&["--show-nonprinting"], b"a\x1b[0m\r\n", b"a^[[0m^M\n");
    cat_test_bytes(&["-v"], b"\xc3\xa9\n", b"M-CM-)\n");
}

/// `-e` is `-v` with a `$` at the end of each line; a final line with no
/// newline gets none.
#[test]
fn cat_e_marks_line_ends() {
    let expected = ALL_BYTES_V.replacen("\t\n", "\t$\n", 1);
    cat_test_bytes(&["-e"], &all_bytes(), expected.as_bytes());
    cat_test_bytes(&["-e"], b"a\tb\n\nc", b"a\tb$\n$\nc");
    // GNU patch's tests run `cat -ve a.rej`.
    cat_test_bytes(&["-ve"], b"x\r\n", b"x^M$\n");
    cat_test_bytes(&["-u", "-e"], b"x\n", b"x$\n");
}

/// The rendering does not depend on where a read happens to end.
#[test]
fn cat_v_across_file_operands() {
    let dir = tempdir().unwrap();
    let (a, b) = (dir.path().join("a"), dir.path().join("b"));
    fs::write(&a, b"one\x7f").unwrap();
    fs::write(&b, b"\ntwo\xff\n").unwrap();
    cat_test_bytes(
        &["-e", a.to_str().unwrap(), b.to_str().unwrap()],
        b"",
        b"one^?$\ntwoM-^?$\n",
    );
}

// A failed write of the help text is a write error, not a silent success.
#[cfg(target_os = "linux")]
#[test]
fn help_write_error_on_full_device() {
    plib::testing::assert_write_error_message_on_full_device("cat", &["--help"], b"", 1);
}

/// A diagnostic names the operand by its bytes: `\xff` is not replaced by
/// U+FFFD, which would name a file that does not exist.
#[cfg(unix)]
#[test]
fn cat_diagnostic_names_a_non_utf8_operand_by_its_bytes() {
    let dir = tempdir().unwrap();
    let mut name = dir.path().as_os_str().as_encoded_bytes().to_vec();
    name.extend_from_slice(b"/\xff");
    let output = plib::testing::run_test_base_os(
        "cat",
        &[plib::testing::os_bytes(&name)],
        b"",
        &[("LC_ALL", "C")],
    );
    assert_eq!(output.status.code(), Some(1), "{output:?}");
    let mut want = b"cat: ".to_vec();
    want.extend_from_slice(&name);
    want.extend_from_slice(b": ");
    assert!(output.stderr.starts_with(&want), "{output:?}");
}

/// Once standard output has failed, cat stops: it neither diagnoses the
/// failure once per remaining operand nor appends later files after a hole.
#[cfg(target_os = "linux")]
#[test]
fn cat_stops_at_the_first_write_error() {
    let dir = tempdir().unwrap();
    let (a, b) = (dir.path().join("a"), dir.path().join("b"));
    fs::write(&a, "one\n").unwrap();
    fs::write(&b, "two\n").unwrap();
    let output = std::process::Command::new(plib::testing::get_binary_path("cat"))
        .args([&a, &b, &a])
        .env("LC_ALL", "C")
        .stdout(fs::File::create("/dev/full").unwrap())
        .output()
        .expect("run cat");
    assert_eq!(output.status.code(), Some(1), "{output:?}");
    let stderr = String::from_utf8_lossy(&output.stderr);
    assert_eq!(stderr.matches("write error").count(), 1, "{stderr}");
}

/// `sh -c SCRIPT FILE OTHER...` with the file size capped and SIGXFSZ
/// ignored, so a cat that copies a file into itself gets EFBIG and stops
/// instead of filling the disk. The cap, 40960 blocks (20 or 40 MiB,
/// depending on the shell's block size), leaves room for a coverage build's
/// profile, which the instrumented cat writes at exit under the same limit.
#[cfg(unix)]
fn cat_in_capped_shell(
    script: &str,
    file: &std::path::Path,
    others: &[&std::path::Path],
) -> std::process::Output {
    std::process::Command::new("sh")
        .args([
            "-c",
            &format!("ulimit -f 40960; trap '' XFSZ; {script}"),
            "sh",
        ])
        .arg(file)
        .args(others)
        .env("CAT", plib::testing::get_binary_path("cat"))
        .env("LC_ALL", "C")
        .output()
        .expect("run sh")
}

/// POSIX STDOUT: if standard output is a regular file that is also an
/// input, "the implementation may treat this as an error". Copying it would
/// append the file to itself until the disk filled.
#[cfg(unix)]
#[test]
fn cat_refuses_an_input_that_is_the_output() {
    let dir = tempdir().unwrap();
    let f = dir.path().join("f");
    for script in [
        r#""$CAT" "$1" >> "$1""#,
        r#""$CAT" < "$1" >> "$1""#,
        r#""$CAT" - < "$1" >> "$1""#,
    ] {
        fs::write(&f, "x\n").unwrap();
        let output = cat_in_capped_shell(script, &f, &[]);
        assert_eq!(output.status.code(), Some(1), "{script}: {output:?}");
        assert!(
            String::from_utf8_lossy(&output.stderr).contains("input file is output file"),
            "{script}: {output:?}"
        );
        assert_eq!(fs::read(&f).unwrap(), b"x\n", "{script}");
    }
}

/// The other operands are still copied, and an input already read to its
/// end (here, emptied by the shell's truncation) is no error: nothing of it
/// remains to be copied onto itself.
#[cfg(unix)]
#[test]
fn cat_same_file_check_spares_other_operands_and_empty_input() {
    let dir = tempdir().unwrap();
    let (f, g) = (dir.path().join("f"), dir.path().join("g"));
    fs::write(&g, "g\n").unwrap();

    fs::write(&f, "x\n").unwrap();
    let output = cat_in_capped_shell(r#""$CAT" "$2" "$1" "$2" >> "$1""#, &f, &[&g]);
    assert_eq!(output.status.code(), Some(1), "{output:?}");
    assert_eq!(fs::read(&f).unwrap(), b"x\ng\ng\n");

    fs::write(&f, "x\n").unwrap();
    let output = cat_in_capped_shell(r#""$CAT" "$1" > "$1""#, &f, &[]);
    assert_eq!(output.status.code(), Some(0), "{output:?}");
    assert_eq!(fs::read(&f).unwrap(), b"");
}

/// A file several buffers long, of every byte value, is copied byte for
/// byte, with and without -u, from a file operand and from standard input.
#[test]
fn cat_copies_a_large_binary_file_exactly() {
    let dir = tempdir().unwrap();
    let f = dir.path().join("big");
    // 3 MiB plus an odd tail, so no read lines up with the end.
    let body: Vec<u8> = (0..(3 << 20) + 12_345u32)
        .map(|n| (n.wrapping_mul(2_654_435_761) >> 13) as u8)
        .collect();
    fs::write(&f, &body).unwrap();
    let path = f.to_str().unwrap();
    cat_test_bytes(&[path], b"", &body);
    cat_test_bytes(&["-u", path], b"", &body);
    // Standard input arrives a KiB at a time with a pause between, so a
    // smaller piece of it keeps the test fast; it still outgrows a pipe.
    let piece = &body[..200 * 1024];
    cat_test_bytes(&[], piece, piece);
    cat_test_bytes(&["-u", "-"], piece, piece);
}

/// Into a regular file, opened to truncate or to append (where Linux
/// refuses sendfile and the read/write loop takes over), the copy is exact,
/// and operands follow one another in order.
#[cfg(unix)]
#[test]
fn cat_into_a_regular_file_truncating_or_appending() {
    let dir = tempdir().unwrap();
    let (a, b, out) = (
        dir.path().join("a"),
        dir.path().join("b"),
        dir.path().join("out"),
    );
    let body: Vec<u8> = (0..300_000u32).map(|n| (n % 251) as u8).collect();
    fs::write(&a, &body).unwrap();
    fs::write(&b, b"tail\n").unwrap();
    let run = |script: &str| {
        let status = std::process::Command::new("sh")
            .args(["-c", script, "sh"])
            .args([&a, &b, &out])
            .env("CAT", plib::testing::get_binary_path("cat"))
            .status()
            .expect("run sh");
        assert!(status.success(), "{script}");
    };

    run(r#""$CAT" "$1" "$2" > "$3""#);
    let mut want = body.clone();
    want.extend_from_slice(b"tail\n");
    assert_eq!(fs::read(&out).unwrap(), want);

    run(r#""$CAT" "$2" "$1" >> "$3""#);
    want.extend_from_slice(b"tail\n");
    want.extend_from_slice(&body);
    assert_eq!(fs::read(&out).unwrap(), want);

    // Standard input that is a regular file, after a file operand.
    run(r#""$CAT" "$2" - < "$1" > "$3""#);
    let mut want = b"tail\n".to_vec();
    want.extend_from_slice(&body);
    assert_eq!(fs::read(&out).unwrap(), want);
}

/// Near the descriptor limit the same-file check still runs: identifying
/// the files takes no spare descriptor, which a check built on a duplicate
/// would lack, and then skip itself and copy without end. Spawned directly,
/// not through sh: a shell may hold descriptors of its own above the limit.
#[cfg(target_os = "linux")]
#[test]
fn cat_same_file_check_needs_no_spare_descriptor() {
    use std::os::unix::process::CommandExt;

    let dir = tempdir().unwrap();
    let f = dir.path().join("f");
    fs::write(&f, "x\n").unwrap();
    let append = fs::OpenOptions::new().append(true).open(&f).unwrap();
    let mut command = std::process::Command::new(plib::testing::get_binary_path("cat"));
    command.arg(&f).env("LC_ALL", "C").stdout(append);
    // SAFETY: only async-signal-safe calls between fork and exec.
    unsafe {
        command.pre_exec(|| {
            // Standard input, output and error, and one more for the operand.
            let files = libc::rlimit {
                rlim_cur: 4,
                rlim_max: 4,
            };
            // A cap, so a runaway copy stops with EFBIG instead of filling
            // the disk.
            let size = libc::rlimit {
                rlim_cur: 20 << 20,
                rlim_max: 20 << 20,
            };
            if libc::setrlimit(libc::RLIMIT_NOFILE, &files) != 0
                || libc::setrlimit(libc::RLIMIT_FSIZE, &size) != 0
            {
                return Err(std::io::Error::last_os_error());
            }
            libc::signal(libc::SIGXFSZ, libc::SIG_IGN);
            Ok(())
        });
    }
    let output = command.output().expect("run cat");
    assert_eq!(output.status.code(), Some(1), "{output:?}");
    assert!(
        String::from_utf8_lossy(&output.stderr).contains("input file is output file"),
        "{output:?}"
    );
    assert_eq!(fs::read(&f).unwrap(), b"x\n");
}
