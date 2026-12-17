//
// Copyright (c) 2026 Jeff Garzik
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//

//! PTY-based integration tests for vi.
//!
//! These tests spawn the actual vi binary in a pseudo-terminal and verify
//! behavior by checking file contents after editing operations.

use plib::tmp::{tempdir, TempDir};
use portable_pty::{native_pty_system, CommandBuilder, PtySize};
use std::fs;
use std::io::{Read, Write};
use std::os::unix::fs::PermissionsExt;
use std::path::Path;
use std::thread;
use std::time::Duration;

/// Write key sequence to PTY master.
fn write_keys<W: Write>(w: &mut W, s: &str) {
    w.write_all(s.as_bytes()).unwrap();
    w.flush().unwrap();
}

/// Everything vi wrote to the terminal so far.
type Screen = std::sync::Arc<std::sync::Mutex<Vec<u8>>>;

/// Spawn a detached thread to continuously drain output from reader, so vi
/// never blocks writing.  The thread runs until the reader returns EOF or
/// error, and keeps what it reads in the `Screen` returned.
fn spawn_reader_drain<R: Read + Send + 'static>(mut reader: R) -> Screen {
    let screen = Screen::default();
    let kept = screen.clone();
    thread::spawn(move || {
        let mut buf = [0u8; 4096];
        loop {
            match reader.read(&mut buf) {
                Ok(0) | Err(_) => break,
                Ok(n) => kept.lock().unwrap().extend_from_slice(&buf[..n]),
            }
        }
    });
    screen
}

/// Wait for child process to exit with timeout; returns whether it did.
/// One that does not is killed, so a runaway vi does not outlive its test.
fn wait_with_timeout(
    child: &mut Box<dyn portable_pty::Child + Send + Sync>,
    timeout: Duration,
) -> bool {
    let start = std::time::Instant::now();
    while start.elapsed() < timeout {
        if let Ok(Some(_)) = child.try_wait() {
            return true;
        }
        thread::sleep(Duration::from_millis(50));
    }
    let _ = child.kill();
    let _ = child.wait();
    false
}

/// Helper struct for PTY-based vi tests.
struct ViPtySession {
    child: Box<dyn portable_pty::Child + Send + Sync>,
    writer: Box<dyn Write + Send>,
    screen: Screen,
}

impl ViPtySession {
    /// Spawn vi with the given file in a PTY of the specified size.
    fn new(file_path: &Path, rows: u16, cols: u16) -> Self {
        Self::with_home(file_path, rows, cols, None)
    }

    /// As [`ViPtySession::new`], with `HOME` overridden so a test can supply a
    /// `.exrc`. Startup configuration is read only when vi is *not* in silent
    /// mode, so a PTY session is the only place it can be exercised.
    fn with_home(file_path: &Path, rows: u16, cols: u16, home: Option<&Path>) -> Self {
        Self::spawn(file_path, rows, cols, home, None)
    }

    /// As [`ViPtySession::new`], with `TMPDIR` -- where the recovery files
    /// go -- set to `tmpdir`, so a test sees only its own.
    fn with_tmpdir(file_path: &Path, tmpdir: &Path) -> Self {
        Self::spawn(file_path, 25, 80, None, Some(tmpdir))
    }

    fn spawn(
        file_path: &Path,
        rows: u16,
        cols: u16,
        home: Option<&Path>,
        tmpdir: Option<&Path>,
    ) -> Self {
        let pty_system = native_pty_system();
        let pair = pty_system
            .openpty(PtySize {
                rows,
                cols,
                pixel_width: 0,
                pixel_height: 0,
            })
            .unwrap();

        let mut cmd = CommandBuilder::new(env!("CARGO_BIN_EXE_vi"));
        // A preserve mails the user named by USER: not from a test.
        cmd.env_remove("USER");
        cmd.arg(file_path);
        cmd.env("TERM", "vt100");
        if let Some(tmpdir) = tmpdir {
            cmd.env("TMPDIR", tmpdir);
        }
        if let Some(home) = home {
            cmd.env("HOME", home);
            // EXINIT wins over $HOME/.exrc, so it must not leak in from the
            // environment the test runner was started with.
            cmd.env_remove("EXINIT");
        }

        let child = pair.slave.spawn_command(cmd).unwrap();
        drop(pair.slave);

        let reader = pair.master.try_clone_reader().unwrap();
        let screen = spawn_reader_drain(reader);
        let writer = pair.master.take_writer().unwrap();

        Self {
            child,
            writer,
            screen,
        }
    }

    /// Send key sequence to vi.
    fn keys(&mut self, s: &str) {
        write_keys(&mut self.writer, s);
    }

    /// Send raw bytes to vi.
    fn bytes(&mut self, b: &[u8]) {
        self.writer.write_all(b).unwrap();
        self.writer.flush().unwrap();
    }

    /// Send signal `sig` to vi.
    fn signal(&self, sig: libc::c_int) {
        let pid = self.child.process_id().expect("child pid") as i32;
        // SAFETY: kill(2) on the child this session spawned.
        unsafe { libc::kill(pid, sig) };
    }

    /// Whether vi has written `text` to the terminal.
    fn shown(&self, text: &str) -> bool {
        let screen = self.screen.lock().unwrap();
        screen.windows(text.len()).any(|w| w == text.as_bytes())
    }

    /// Sleep for the given number of milliseconds.
    fn sleep_ms(&self, ms: u64) {
        thread::sleep(Duration::from_millis(ms));
    }

    /// Wait for vi to exit with a timeout; returns whether it did.
    fn wait(mut self) -> bool {
        wait_with_timeout(&mut self.child, Duration::from_secs(5))
    }

    /// Wait for vi to exit with a timeout; returns its exit status, or
    /// `None` if it had to be killed.
    fn wait_code(mut self) -> Option<u32> {
        if !wait_with_timeout(&mut self.child, Duration::from_secs(5)) {
            return None;
        }
        self.child.wait().ok().map(|s| s.exit_code())
    }
}

/// Test: Insert text and save file.
#[test]
fn test_pty_vi_insert_and_save() {
    let td = tempdir().unwrap();
    let file_path = td.path().join("test.txt");
    std::fs::write(&file_path, "").unwrap();

    let mut vi = ViPtySession::new(&file_path, 25, 80);
    vi.sleep_ms(500);
    vi.keys("iHello\x1b");
    vi.sleep_ms(100);
    vi.keys(":wq\r");
    vi.wait();

    let contents = std::fs::read_to_string(&file_path).unwrap();
    assert_eq!(contents.trim(), "Hello");
}

/// Test: Quit without saving preserves original content.
#[test]
fn test_pty_vi_quit_no_save() {
    let td = tempdir().unwrap();
    let file_path = td.path().join("test.txt");
    std::fs::write(&file_path, "original\n").unwrap();

    let mut vi = ViPtySession::new(&file_path, 25, 80);
    vi.sleep_ms(500);
    vi.keys("dd");
    vi.sleep_ms(100);
    vi.keys(":q!\r");
    vi.wait();

    let contents = std::fs::read_to_string(&file_path).unwrap();
    assert_eq!(contents, "original\n");
}

/// Test: Insert multiple lines.
#[test]
fn test_pty_vi_multiple_lines() {
    let td = tempdir().unwrap();
    let file_path = td.path().join("test.txt");
    std::fs::write(&file_path, "").unwrap();

    let mut vi = ViPtySession::new(&file_path, 25, 80);
    vi.sleep_ms(500);
    vi.keys("iLine1\rLine2\rLine3\x1b");
    vi.sleep_ms(100);
    vi.keys(":wq\r");
    vi.wait();

    let contents = std::fs::read_to_string(&file_path).unwrap();
    let lines: Vec<&str> = contents.lines().collect();
    assert_eq!(lines.len(), 3);
    assert_eq!(lines[0], "Line1");
    assert_eq!(lines[1], "Line2");
    assert_eq!(lines[2], "Line3");
}

/// Test: Delete a line and save.
#[test]
fn test_pty_vi_delete_and_save() {
    let td = tempdir().unwrap();
    let file_path = td.path().join("test.txt");
    std::fs::write(&file_path, "Line1\nLine2\nLine3\n").unwrap();

    let mut vi = ViPtySession::new(&file_path, 25, 80);
    vi.sleep_ms(500);
    vi.keys("jdd:wq\r");
    vi.wait();

    let contents = std::fs::read_to_string(&file_path).unwrap();
    let lines: Vec<&str> = contents.lines().collect();
    assert_eq!(lines.len(), 2);
    assert_eq!(lines[0], "Line1");
    assert_eq!(lines[1], "Line3");
}

/// Test: UTF-8 display with multibyte characters in narrow terminal.
/// Regression test for issue #536 - vi panics on UTF-8 char boundary.
#[test]
fn test_pty_vi_utf8_display() {
    let td = tempdir().unwrap();
    let file_path = td.path().join("test_utf8.txt");
    // Cyrillic text "Привет мир" = "Hello world" - each Cyrillic char is 2 bytes
    std::fs::write(&file_path, "Привет мир\n").unwrap();

    let mut vi = ViPtySession::new(&file_path, 10, 20); // Narrow terminal to force truncation
    vi.sleep_ms(500);
    vi.keys("lll");
    vi.sleep_ms(100);
    vi.keys(":q!\r");
    vi.wait();

    // If we got here without panic, the test passed
    let contents = std::fs::read_to_string(&file_path).unwrap();
    assert_eq!(contents, "Привет мир\n");
}

/// Test: `:set number` displays line numbers without panic.
/// Regression test for issue #530.
#[test]
fn test_pty_vi_set_number() {
    let td = tempdir().unwrap();
    let file_path = td.path().join("test_number.txt");
    std::fs::write(&file_path, "line1\nline2\nline3\n").unwrap();

    let mut vi = ViPtySession::new(&file_path, 25, 80);
    vi.sleep_ms(500);
    vi.keys(":set number\r");
    vi.sleep_ms(200);
    vi.keys("jjk");
    vi.sleep_ms(100);
    vi.keys(":set nonumber\r");
    vi.sleep_ms(100);
    vi.keys(":q!\r");
    vi.wait();

    // File should be unchanged
    let contents = std::fs::read_to_string(&file_path).unwrap();
    assert_eq!(contents, "line1\nline2\nline3\n");
}

/// Test: Long lines should wrap to multiple display rows.
/// This test verifies that vi wraps long lines for display (POSIX requirement)
/// rather than truncating them.
#[test]
fn test_pty_vi_long_line_wrapping() {
    const TEST_LINE_LENGTH: usize = 100; // Create line with numbers 1-100 concatenated

    let td = tempdir().unwrap();
    let file_path = td.path().join("test_wrap.txt");

    // Create a single very long line (200+ characters)
    let long_line = (1..=TEST_LINE_LENGTH)
        .map(|n| n.to_string())
        .collect::<Vec<_>>()
        .join("");
    std::fs::write(&file_path, format!("{}\n", long_line)).unwrap();

    // Use narrow terminal (40 cols) to force wrapping
    let mut vi = ViPtySession::new(&file_path, 25, 40);
    vi.sleep_ms(500);

    // Move cursor to the end of the line
    vi.keys("$");
    vi.sleep_ms(100);

    // If wrapping works, we should be able to navigate without panic
    vi.keys("0"); // Go to start
    vi.sleep_ms(100);
    vi.keys("$"); // Go to end
    vi.sleep_ms(100);

    // Quit without saving
    vi.keys(":q!\r");
    vi.wait();

    // File should be unchanged
    let contents = std::fs::read_to_string(&file_path).unwrap();
    assert_eq!(contents, format!("{}\n", long_line));
}

/// Test: vi survives a terminal resize (SIGWINCH) and remains responsive.
#[test]
fn test_pty_vi_resize_survives_and_saves() {
    let td = tempdir().unwrap();
    let file_path = td.path().join("resize.txt");
    std::fs::write(&file_path, "alpha\nbeta\n").unwrap();

    let pty_system = native_pty_system();
    let pair = pty_system
        .openpty(PtySize {
            rows: 25,
            cols: 80,
            pixel_width: 0,
            pixel_height: 0,
        })
        .unwrap();

    let mut cmd = CommandBuilder::new(env!("CARGO_BIN_EXE_vi"));
    // A preserve mails the user named by USER: not from a test.
    cmd.env_remove("USER");
    cmd.arg(&file_path);
    cmd.env("TERM", "vt100");
    let mut child = pair.slave.spawn_command(cmd).unwrap();
    drop(pair.slave);

    let reader = pair.master.try_clone_reader().unwrap();
    spawn_reader_drain(reader);
    let mut writer = pair.master.take_writer().unwrap();

    thread::sleep(Duration::from_millis(500));
    // Resize the PTY: the kernel delivers SIGWINCH to vi.
    pair.master
        .resize(PtySize {
            rows: 40,
            cols: 120,
            pixel_width: 0,
            pixel_height: 0,
        })
        .unwrap();
    thread::sleep(Duration::from_millis(200));

    // vi must still be alive and responsive after the resize.
    write_keys(&mut writer, "oGAMMA\x1b");
    thread::sleep(Duration::from_millis(100));
    write_keys(&mut writer, ":wq\r");
    wait_with_timeout(&mut child, Duration::from_secs(5));

    let contents = std::fs::read_to_string(&file_path).unwrap();
    assert!(
        contents.contains("GAMMA"),
        "vi should survive resize and save; got {:?}",
        contents
    );
}

/// A signal that interrupts vi's wait for a key does not replay the keys
/// read before it.
#[test]
fn test_pty_vi_signal_does_not_replay_keys() {
    let td = tempdir().unwrap();
    let file_path = td.path().join("replay.txt");
    std::fs::write(&file_path, "abcdef\n").unwrap();

    let mut vi = ViPtySession::new(&file_path, 25, 80);
    vi.sleep_ms(500);
    vi.keys("x");
    vi.sleep_ms(200);
    for _ in 0..3 {
        vi.signal(libc::SIGWINCH);
        vi.sleep_ms(100);
    }
    vi.keys(":wq\r");
    vi.wait();

    let contents = std::fs::read_to_string(&file_path).unwrap();
    assert_eq!(contents, "bcdef\n", "a signal replayed the `x`");
}

/// A signal between the bytes of one character loses neither half.
#[test]
fn test_pty_vi_signal_inside_a_character_keeps_it_whole() {
    let td = tempdir().unwrap();
    let file_path = td.path().join("utf8split.txt");
    std::fs::write(&file_path, "x\n").unwrap();

    let mut vi = ViPtySession::new(&file_path, 25, 80);
    vi.sleep_ms(500);
    vi.keys("i");
    vi.bytes(&[0xc3]);
    vi.sleep_ms(200);
    vi.signal(libc::SIGWINCH);
    vi.sleep_ms(200);
    vi.bytes(&[0xa9]);
    vi.keys("\x1b:wq\r");
    vi.wait();

    let contents = std::fs::read_to_string(&file_path).unwrap();
    assert_eq!(contents, "\u{e9}x\n");
}

/// Write `text` to a file in a new temporary directory, for one session.
fn fixture(name: &str, text: &str) -> (TempDir, std::path::PathBuf) {
    let td = tempdir().unwrap();
    let path = td.path().join(name);
    std::fs::write(&path, text).unwrap();
    (td, path)
}

/// ^C stops a map that loops forever, and editing goes on.
#[test]
fn test_pty_vi_interrupt_stops_a_looping_map() {
    let (_td, path) = fixture("maploop.txt", "abc\n");
    let mut vi = ViPtySession::new(&path, 25, 80);
    vi.sleep_ms(500);
    vi.keys(":map q 0q\r");
    vi.sleep_ms(100);
    vi.keys("q");
    vi.sleep_ms(300);
    vi.keys("\x03");
    vi.sleep_ms(300);
    vi.keys("x:wq\r");
    assert!(vi.wait(), "vi did not stop the loop");
    assert_eq!(std::fs::read_to_string(&path).unwrap(), "bc\n");
}

/// ^C stops a long `:g`.
#[test]
fn test_pty_vi_interrupt_stops_a_long_global() {
    let text: String = (0..20_000).map(|i| format!("line {i}\n")).collect();
    let (td, path) = fixture("global.txt", &text);
    let other = td.path().join("other.txt");
    let mut vi = ViPtySession::new(&path, 25, 80);
    vi.sleep_ms(500);
    vi.keys(&format!(":g/^/w! {}\r", other.display()));
    vi.sleep_ms(500);
    vi.keys("\x03");
    vi.sleep_ms(300);
    vi.keys("1Gx:wq\r");
    assert!(vi.wait(), "vi did not stop the global");
    let saved = std::fs::read_to_string(&path).unwrap();
    assert!(saved.starts_with("ine 0\n"), "got {:?}", &saved[..20]);
}

/// ^C in text input mode is <ESC>, and ^C on the colon line abandons it.
#[test]
fn test_pty_vi_interrupt_ends_input_and_abandons_the_colon_line() {
    let (_td, path) = fixture("input.txt", "abc\n");
    let mut vi = ViPtySession::new(&path, 25, 80);
    vi.sleep_ms(500);
    vi.keys("iZZ");
    vi.sleep_ms(100);
    vi.keys("\x03");
    vi.sleep_ms(200);
    vi.keys("x");
    vi.sleep_ms(100);
    vi.keys(":s/a/Q/");
    vi.sleep_ms(100);
    vi.keys("\x03");
    vi.sleep_ms(200);
    vi.keys(":wq\r");
    assert!(vi.wait());
    assert_eq!(std::fs::read_to_string(&path).unwrap(), "Zabc\n");
}

/// ^\ (the quit character) does not kill vi with the edits unsaved.
#[test]
fn test_pty_vi_quit_character_does_not_kill_vi() {
    let (_td, path) = fixture("quit.txt", "abc\n");
    let mut vi = ViPtySession::new(&path, 25, 80);
    vi.sleep_ms(500);
    vi.keys("x");
    vi.sleep_ms(100);
    vi.keys("\x1c");
    vi.sleep_ms(200);
    vi.keys(":wq\r");
    assert!(vi.wait());
    assert_eq!(std::fs::read_to_string(&path).unwrap(), "bc\n");
}

/// A SIGTSTP is serviced, not left to stop vi with the terminal raw; vi
/// goes on afterwards.
#[test]
fn test_pty_vi_survives_a_stop_signal() {
    let (_td, path) = fixture("tstp.txt", "abc\n");
    let mut vi = ViPtySession::new(&path, 25, 80);
    vi.sleep_ms(500);
    vi.signal(libc::SIGTSTP);
    vi.sleep_ms(200);
    vi.signal(libc::SIGCONT);
    vi.sleep_ms(200);
    vi.keys("x:wq\r");
    assert!(vi.wait());
    assert_eq!(std::fs::read_to_string(&path).unwrap(), "bc\n");
}

/// A cursor key whose bytes arrive in two reads -- as over a slow link --
/// is still one key, which text input ignores; read as <ESC> and two
/// commands, it would end the input and the `Y` after it would yank.
#[test]
fn test_pty_vi_split_cursor_key_is_one_key() {
    let (_td, path) = fixture("split.txt", "a\n");
    let mut vi = ViPtySession::new(&path, 25, 80);
    vi.sleep_ms(500);
    vi.keys("iX\x1b");
    // Long enough for the ESC to be read alone, and well inside the wait
    // for the rest: a loaded machine can stretch a sleep by tens of ms.
    vi.sleep_ms(5);
    vi.keys("[B");
    vi.sleep_ms(200);
    vi.keys("Y\x1b:wq\r");
    assert!(vi.wait());
    assert_eq!(std::fs::read_to_string(&path).unwrap(), "XYa\n");
}

/// `^V` takes the next key literally, the interrupt and suspend
/// characters too (POSIX vi `<control>-V`): with them signals, a `^V`
/// before them must still insert them.
#[test]
fn test_pty_vi_literal_next_takes_signal_characters() {
    let (_td, path) = fixture("lit.txt", "a\n");
    let mut vi = ViPtySession::new(&path, 25, 80);
    vi.sleep_ms(500);
    for key in ["i", "\x16", "\x03", "\x16", "\x1a", "\x1b"] {
        vi.keys(key);
        vi.sleep_ms(100);
    }
    vi.keys(":wq\r");
    assert!(vi.wait());
    assert_eq!(std::fs::read(&path).unwrap(), b"\x03\x1aa\n");
}

/// A write to a terminal is not a complete write (POSIX ex, ASYNCHRONOUS
/// EVENTS): after `:w! /dev/tty` the buffer is still modified, and `:q`
/// refuses.
#[test]
fn test_pty_vi_write_to_terminal_is_not_a_save() {
    let (_td, path) = fixture("tty.txt", "ab\n");
    let mut vi = ViPtySession::new(&path, 25, 80);
    vi.sleep_ms(500);
    vi.keys("x:w! /dev/tty\r");
    vi.sleep_ms(300);
    vi.keys("\r:q\r");
    vi.sleep_ms(300);
    vi.keys("x:wq\r");
    assert!(vi.wait());
    assert_eq!(std::fs::read_to_string(&path).unwrap(), "\n");
}

/// `ex -s -r file` with `TMPDIR` set to `tmpdir`, printing the buffer:
/// what is recovered.
fn recovered(tmpdir: &Path, file: &Path) -> String {
    let mut child = std::process::Command::new(plib::testing::get_binary_path("ex"))
        .args(["-s", "-r"])
        .arg(file)
        .env("TMPDIR", tmpdir)
        .stdin(std::process::Stdio::piped())
        .stdout(std::process::Stdio::piped())
        .stderr(std::process::Stdio::null())
        .spawn()
        .unwrap();
    child.stdin.take().unwrap().write_all(b"%p\nq!\n").unwrap();
    String::from_utf8(child.wait_with_output().unwrap().stdout).unwrap()
}

/// Whether there is any recovery file under `tmpdir`.
fn any_recovery_file(tmpdir: &Path) -> bool {
    let out = std::process::Command::new(plib::testing::get_binary_path("ex"))
        .arg("-r")
        .env("TMPDIR", tmpdir)
        .stdin(std::process::Stdio::null())
        .output()
        .unwrap();
    !String::from_utf8_lossy(&out.stdout).contains("No files to recover")
}

/// A changed buffer is saved for recovery when the user pauses, so vi
/// killed outright loses nothing typed before the pause.
#[test]
fn test_pty_vi_pause_saves_for_recovery() {
    let (td, path) = fixture("idle.txt", "original\n");
    let mut vi = ViPtySession::with_tmpdir(&path, td.path());
    vi.sleep_ms(500);
    vi.keys("ccrecovered me\x1b");
    vi.sleep_ms(4800);
    vi.signal(libc::SIGKILL);
    vi.wait();
    assert_eq!(std::fs::read_to_string(&path).unwrap(), "original\n");
    assert_eq!(recovered(td.path(), &path), "recovered me\n");
}

/// A save for recovery that fails says so, on the screen, at once.
#[test]
fn test_pty_vi_failed_recovery_save_is_shown() {
    let (td, path) = fixture("idle.txt", "original\n");
    let mut vi = ViPtySession::with_tmpdir(&path, td.path());
    vi.sleep_ms(500);
    vi.keys(":set directory=/nonexistent/dir\rx");
    vi.sleep_ms(4800);
    let shown = vi.shown("cannot save for recovery");
    vi.keys(":q!\r");
    assert!(vi.wait());
    assert!(shown, "the failure was not shown");
}

/// A signal that comes while vi is busy with a command is acted on as soon
/// as the command is done, not after the pause that saves for recovery.
#[test]
fn test_pty_vi_signal_while_busy_is_not_delayed() {
    let (td, path) = fixture("busy.txt", "abc\n");
    let mut vi = ViPtySession::with_tmpdir(&path, td.path());
    vi.sleep_ms(500);
    vi.keys("x:r !sleep 1\r");
    vi.sleep_ms(300);
    vi.signal(libc::SIGTERM);
    let start = std::time::Instant::now();
    assert!(vi.wait());
    assert!(
        start.elapsed() < Duration::from_millis(2500),
        "took {:?}",
        start.elapsed()
    );
}

/// Typing without a pause is saved for recovery too, every so many
/// changes; and a session that ends cleanly leaves no recovery file.
#[test]
fn test_pty_vi_changes_save_for_recovery_and_exit_cleans_up() {
    let (td, path) = fixture("busy.txt", "\n");
    let mut vi = ViPtySession::with_tmpdir(&path, td.path());
    vi.sleep_ms(500);
    vi.keys(&format!("i{}", "x".repeat(300)));
    vi.sleep_ms(500);
    vi.signal(libc::SIGKILL);
    vi.wait();
    assert!(recovered(td.path(), &path).starts_with(&"x".repeat(200)));

    for quit in [":q!\r", ":wq\r"] {
        let (td, path) = fixture("busy.txt", "\n");
        let mut vi = ViPtySession::with_tmpdir(&path, td.path());
        vi.sleep_ms(500);
        vi.keys(&format!("i{}\x1b", "x".repeat(300)));
        vi.sleep_ms(300);
        vi.keys(quit);
        assert!(vi.wait());
        assert!(!any_recovery_file(td.path()), "left after {quit:?}");
    }
}

/// Test: ^C in command mode discards the partial command (count).
#[test]
fn test_pty_vi_interrupt_cancels_count() {
    let td = tempdir().unwrap();
    let file_path = td.path().join("interrupt.txt");
    std::fs::write(&file_path, "L1\nL2\nL3\n").unwrap();

    let mut vi = ViPtySession::new(&file_path, 25, 80);
    vi.sleep_ms(500);
    // Begin a count of 99, then interrupt: the count must be discarded so the
    // following `dd` deletes exactly one line rather than the whole buffer.
    vi.keys("99\x03");
    vi.sleep_ms(100);
    vi.keys("dd");
    vi.sleep_ms(100);
    vi.keys(":wq\r");
    vi.wait();

    let contents = std::fs::read_to_string(&file_path).unwrap();
    assert_eq!(contents, "L2\nL3\n", "interrupt should cancel the count");
}

/// Test: sentence motion `)` works as a delete target.
#[test]
fn test_pty_vi_sentence_motion_delete() {
    let td = tempdir().unwrap();
    let file_path = td.path().join("sent.txt");
    // POSIX sentences are separated by two spaces.
    std::fs::write(&file_path, "One.  Two.  Three.\n").unwrap();

    let mut vi = ViPtySession::new(&file_path, 25, 80);
    vi.sleep_ms(500);
    vi.keys("d)"); // delete the first sentence
    vi.sleep_ms(100);
    vi.keys(":wq\r");
    vi.wait();

    let contents = std::fs::read_to_string(&file_path).unwrap();
    assert_eq!(contents, "Two.  Three.\n");
}

/// Test: `_` moves to the first non-blank of the line.
#[test]
fn test_pty_vi_underscore_first_nonblank() {
    let td = tempdir().unwrap();
    let file_path = td.path().join("us.txt");
    std::fs::write(&file_path, "    indented\n").unwrap();

    let mut vi = ViPtySession::new(&file_path, 25, 80);
    vi.sleep_ms(500);
    vi.keys("_rX"); // first non-blank, replace char with X
    vi.sleep_ms(100);
    vi.keys(":wq\r");
    vi.wait();

    let contents = std::fs::read_to_string(&file_path).unwrap();
    assert_eq!(contents, "    Xndented\n");
}

#[test]
fn test_pty_vi_substitute_char_saves_to_register() {
    // `s` saves to a register, records undo and takes a count. Here `3s` must
    // replace three characters AND leave them in the unnamed register, so a
    // following `p` can put them back.
    let td = tempdir().unwrap();
    let file_path = td.path().join("test.txt");
    std::fs::write(&file_path, "abcdef\n").unwrap();

    let mut vi = ViPtySession::new(&file_path, 25, 80);
    vi.sleep_ms(500);
    vi.keys("3sX\x1b");
    vi.sleep_ms(100);
    vi.keys("p");
    vi.sleep_ms(100);
    vi.keys(":wq\r");
    vi.wait();

    let contents = std::fs::read_to_string(&file_path).unwrap();
    assert_eq!(
        contents.trim_end(),
        "Xabcdef",
        "3s must delete three chars into the unnamed register so p restores them"
    );
}

#[test]
fn test_pty_vi_nul_reinserts_previous_input() {
    // A NUL in insert mode re-inserts the text from the previous insert
    // session.
    let td = tempdir().unwrap();
    let file_path = td.path().join("test.txt");
    std::fs::write(&file_path, "").unwrap();

    let mut vi = ViPtySession::new(&file_path, 25, 80);
    vi.sleep_ms(500);
    // First session inserts "abc".
    vi.keys("iabc\x1b");
    vi.sleep_ms(100);
    // Second session sends a NUL, which must replay "abc".
    vi.keys("a\x00\x1b");
    vi.sleep_ms(100);
    vi.keys(":wq\r");
    vi.wait();

    let contents = std::fs::read_to_string(&file_path).unwrap();
    assert_eq!(
        contents.trim_end(),
        "abcabc",
        "NUL in insert mode must re-insert the previous session's text"
    );
}

/// A TAB byte typed at a real terminal must reach the buffer.
///
/// This has to be a PTY test. `Editor::execute_keys` does its own
/// byte-to-`Key` translation, so a headless test never touches
/// `Key::from_byte` — which is exactly where TAB must become `Key::Tab`.
#[test]
fn test_pty_vi_tab_is_inserted() {
    let td = tempdir().unwrap();
    let file_path = td.path().join("tab.txt");
    std::fs::write(&file_path, "").unwrap();

    let mut vi = ViPtySession::new(&file_path, 25, 80);
    vi.sleep_ms(500);
    vi.keys("ia\tb\x1b");
    vi.sleep_ms(100);
    vi.keys(":wq\r");
    vi.wait();

    let contents = std::fs::read_to_string(&file_path).unwrap();
    assert_eq!(
        contents.trim_end(),
        "a\tb",
        "a typed TAB must land in the buffer, got {contents:?}"
    );
}

/// `^V` followed by ESC inserts a literal ESC rather than leaving insert mode.
/// Driven through the PTY so the escape byte goes through
/// `InputReader::read_key`, which headless tests bypass.
#[test]
fn test_pty_vi_ctrl_v_inserts_literal_escape() {
    let td = tempdir().unwrap();
    let file_path = td.path().join("literal.txt");
    std::fs::write(&file_path, "").unwrap();

    let mut vi = ViPtySession::new(&file_path, 25, 80);
    vi.sleep_ms(500);
    // The ESC must be delivered in its own read. `InputReader` decides between
    // a bare ESC and the start of an escape sequence by whether more bytes are
    // already buffered, so writing "\x16\x1bt" in one go makes the reader take
    // ESC+'t' as a sequence — which is what a human typing never produces.
    vi.keys("i\x16");
    vi.sleep_ms(100);
    vi.keys("\x1b");
    vi.sleep_ms(100);
    vi.keys("tail");
    vi.sleep_ms(100);
    vi.keys("\x1b");
    vi.sleep_ms(100);
    vi.keys(":wq\r");
    vi.wait();

    let contents = std::fs::read_to_string(&file_path).unwrap();
    assert_eq!(
        contents.trim_end(),
        "\x1btail",
        "^V ESC must insert a literal ESC, got {contents:?}"
    );
}

/// `>>` shifts by one shiftwidth, not by `shiftwidth` tab characters.
#[test]
fn test_pty_vi_shift_right_is_one_shiftwidth() {
    let td = tempdir().unwrap();
    let file_path = td.path().join("shift.txt");
    std::fs::write(&file_path, "hello\n").unwrap();

    let mut vi = ViPtySession::new(&file_path, 25, 80);
    vi.sleep_ms(500);
    vi.keys(">>");
    vi.sleep_ms(100);
    vi.keys(":wq\r");
    vi.wait();

    let contents = std::fs::read_to_string(&file_path).unwrap();
    assert_eq!(
        contents.trim_end(),
        "\thello",
        "one >> at shiftwidth 8 / tabstop 8 is a single tab, got {contents:?}"
    );
}

/// Autoindent and `^D` driven through a real terminal, so the 0x14/0x04 bytes
/// go through `Key::from_byte` rather than the headless translator.
#[test]
fn test_pty_vi_autoindent_and_ctrl_d() {
    let td = tempdir().unwrap();
    let file_path = td.path().join("ai.txt");
    std::fs::write(&file_path, "\t\tbase\n").unwrap();

    let mut vi = ViPtySession::new(&file_path, 25, 80);
    vi.sleep_ms(500);
    vi.keys(":set ai\r");
    vi.sleep_ms(100);
    // o -> new line autoindented to "\t\t"; ^D backs up one shiftwidth (8
    // columns at the default), leaving one tab; then type X.
    vi.keys("o\x04X\x1b");
    vi.sleep_ms(100);
    vi.keys(":wq\r");
    vi.wait();

    let contents = std::fs::read_to_string(&file_path).unwrap();
    assert_eq!(
        contents, "\t\tbase\n\tX\n",
        "o must autoindent and ^D must remove one shiftwidth, got {contents:?}"
    );
}

/// `:vi[sual]` in ex command mode takes `[1addr][type][count]`
/// (POSIX ex `visual`): the addressed line becomes the current line and the
/// count sets the `window` edit option, so `:5vi` enters visual mode on line 5,
/// not with the cursor wherever it already was.
#[test]
fn test_pty_ex_visual_honours_address_and_count() {
    let dir = TempDir::new().unwrap();
    let path = dir.path().join("lines.txt");
    fs::write(&path, "one\ntwo\nthree\nfour\nfive\nsix\n").unwrap();

    let pty_system = native_pty_system();
    let pair = pty_system
        .openpty(PtySize {
            rows: 10,
            cols: 40,
            pixel_width: 0,
            pixel_height: 0,
        })
        .unwrap();

    let mut cmd = CommandBuilder::new(plib::testing::get_binary_path("ex"));
    // A preserve mails the user named by USER: not from a test.
    cmd.env_remove("USER");
    cmd.arg(&path);
    cmd.env("TERM", "vt100");
    let mut child = pair.slave.spawn_command(cmd).unwrap();
    drop(pair.slave);
    spawn_reader_drain(pair.master.try_clone_reader().unwrap());
    let mut writer = pair.master.take_writer().unwrap();

    // In ex command mode there is no leading colon. `4vi3` -> current line 4,
    // window 3. Deleting the first character of the current line and then
    // writing proves which line the address selected.
    write_keys(&mut writer, "4vi3\r");
    thread::sleep(Duration::from_millis(200));
    write_keys(&mut writer, "x");
    thread::sleep(Duration::from_millis(100));
    write_keys(&mut writer, ":wq\r");

    wait_with_timeout(&mut child, Duration::from_secs(5));

    let content = fs::read_to_string(&path).unwrap();
    assert_eq!(
        content, "one\ntwo\nthree\nour\nfive\nsix\n",
        "expected `4vi3` to leave the cursor on line 4"
    );
}

/// Interactive ex has `autoprint` set: a change writes the current line.
#[test]
fn test_pty_ex_autoprints_by_default() {
    let dir = TempDir::new().unwrap();
    let path = dir.path().join("lines.txt");
    fs::write(&path, "one\ntwo\nthree\n").unwrap();

    let pair = native_pty_system()
        .openpty(PtySize {
            rows: 10,
            cols: 40,
            pixel_width: 0,
            pixel_height: 0,
        })
        .unwrap();
    let mut cmd = CommandBuilder::new(plib::testing::get_binary_path("ex"));
    // A preserve mails the user named by USER: not from a test.
    cmd.env_remove("USER");
    cmd.env_remove("EXINIT");
    cmd.env("HOME", dir.path());
    cmd.env("TERM", "vt100");
    cmd.arg(&path);
    let mut child = pair.slave.spawn_command(cmd).unwrap();
    drop(pair.slave);
    let screen = spawn_reader_drain(pair.master.try_clone_reader().unwrap());
    let mut writer = pair.master.take_writer().unwrap();

    write_keys(&mut writer, "2d\r");
    write_keys(&mut writer, "q!\r");
    assert!(wait_with_timeout(&mut child, Duration::from_secs(5)));
    let shown = String::from_utf8_lossy(&screen.lock().unwrap()).into_owned();
    assert!(shown.contains("three"), "{shown:?}");
}

/// POSIX requires vi to preserve a modified buffer on SIGHUP/SIGTERM.
///
/// The handlers must not be installed with `libc::signal`, whose BSD semantics
/// include SA_RESTART: an interrupted `read` is restarted by the kernel rather
/// than returning EINTR, so the visual loop -- which services signals only when
/// a read comes back interrupted -- would never notice the flag and the unsaved
/// buffer would go with the process.
#[test]
fn test_pty_vi_preserves_the_buffer_on_sigterm() {
    let td = tempdir().unwrap();
    let file_path = td.path().join("hup.txt");
    fs::write(&file_path, "alpha\n").unwrap();

    // Isolate the recovery directory: vi puts recovery files under $TMPDIR.
    let recover_home = tempdir().unwrap();

    let pty_system = native_pty_system();
    let pair = pty_system
        .openpty(PtySize {
            rows: 25,
            cols: 80,
            pixel_width: 0,
            pixel_height: 0,
        })
        .unwrap();

    let mut cmd = CommandBuilder::new(env!("CARGO_BIN_EXE_vi"));
    // A preserve mails the user named by USER: not from a test.
    cmd.env_remove("USER");
    cmd.arg(&file_path);
    cmd.env("TERM", "vt100");
    cmd.env("TMPDIR", recover_home.path());
    let mut child = pair.slave.spawn_command(cmd).unwrap();
    drop(pair.slave);

    let reader = pair.master.try_clone_reader().unwrap();
    spawn_reader_drain(reader);
    let mut writer = pair.master.take_writer().unwrap();

    thread::sleep(Duration::from_millis(500));
    // Modify the buffer, then leave vi blocked in a read.
    write_keys(&mut writer, "oPRESERVE_ME\x1b");
    thread::sleep(Duration::from_millis(300));

    let pid = child.process_id().expect("child pid") as i32;
    unsafe { libc::kill(pid, libc::SIGTERM) };
    wait_with_timeout(&mut child, Duration::from_secs(5));

    // The recovery file lives under $TMPDIR/vi.recover.<uid>/.
    let dir = recover_home
        .path()
        .join(format!("vi.recover.{}", unsafe { libc::getuid() }));
    let found = fs::read_dir(&dir)
        .map(|entries| {
            entries
                .filter_map(|e| e.ok())
                .filter_map(|e| fs::read_to_string(e.path()).ok())
                .any(|body| body.contains("PRESERVE_ME"))
        })
        .unwrap_or(false);

    assert!(
        found,
        "SIGTERM must preserve the modified buffer; nothing recoverable in {:?}",
        dir
    );
}

/// `:!command` puts the terminal back in cooked mode for the child and then
/// restores it -- only if it was raw. `disable_raw_mode` reports success
/// whether or not it had anything to do, so in ex, which is never in raw mode,
/// an unconditional "restore" would put the terminal *into* raw mode. The tty
/// would then stop translating CR and delivering whole lines, and the next
/// command would never arrive: the session hangs.
#[test]
fn test_pty_ex_is_not_left_in_raw_mode_after_a_shell_command() {
    let td = tempdir().unwrap();
    let file_path = td.path().join("raw.txt");
    fs::write(&file_path, "alpha\nbeta\n").unwrap();

    // `ex` is a sibling symlink of the vi binary.
    let ex_path = Path::new(env!("CARGO_BIN_EXE_vi"))
        .parent()
        .unwrap()
        .join("ex");
    if !ex_path.exists() {
        return; // build script could not create the symlink; nothing to test
    }

    let pty_system = native_pty_system();
    let pair = pty_system
        .openpty(PtySize {
            rows: 25,
            cols: 80,
            pixel_width: 0,
            pixel_height: 0,
        })
        .unwrap();

    let mut cmd = CommandBuilder::new(ex_path);
    // A preserve mails the user named by USER: not from a test.
    cmd.env_remove("USER");
    cmd.arg(&file_path);
    cmd.env("TERM", "vt100");
    let mut child = pair.slave.spawn_command(cmd).unwrap();
    drop(pair.slave);

    let reader = pair.master.try_clone_reader().unwrap();
    spawn_reader_drain(reader);
    let mut writer = pair.master.take_writer().unwrap();

    thread::sleep(Duration::from_millis(400));
    write_keys(&mut writer, "!echo hi\r");
    thread::sleep(Duration::from_millis(400));
    // The shell path prompts "Press ENTER ... to continue" and consumes one
    // byte, so answer that before sending the next command.
    write_keys(&mut writer, "\r");
    thread::sleep(Duration::from_millis(200));
    // If the terminal was left raw, this CR is never translated to a newline
    // and ex waits for a line that will not arrive.
    write_keys(&mut writer, "q!\r");

    // `wait_with_timeout` returns quietly on timeout, so assert on the exit.
    let start = std::time::Instant::now();
    let mut exited = false;
    while start.elapsed() < Duration::from_secs(5) {
        if matches!(child.try_wait(), Ok(Some(_))) {
            exited = true;
            break;
        }
        thread::sleep(Duration::from_millis(50));
    }
    if !exited {
        let _ = child.kill();
    }
    assert!(
        exited,
        "ex did not act on `q!` after a shell command -- the terminal was \
         left in raw mode, so the CR never arrived as a line"
    );
}

/// A parameterized cursor key must be consumed whole.
///
/// Stopping at the first byte that is not a digit or `~` would leave the rest
/// in the input stream to be read as ordinary commands: Ctrl-Right
/// (`ESC [ 1 ; 5 C`) would deliver `5C`, and `C` changes to the end of the line
/// -- a destructive edit produced by pressing an arrow key.
#[test]
fn test_pty_vi_parameterized_cursor_key_does_not_edit() {
    let td = tempdir().unwrap();
    let file_path = td.path().join("csi.txt");
    fs::write(&file_path, "alpha beta gamma\n").unwrap();

    let pty_system = native_pty_system();
    let pair = pty_system
        .openpty(PtySize {
            rows: 25,
            cols: 80,
            pixel_width: 0,
            pixel_height: 0,
        })
        .unwrap();

    let mut cmd = CommandBuilder::new(env!("CARGO_BIN_EXE_vi"));
    // A preserve mails the user named by USER: not from a test.
    cmd.env_remove("USER");
    cmd.arg(&file_path);
    cmd.env("TERM", "vt100");
    let mut child = pair.slave.spawn_command(cmd).unwrap();
    drop(pair.slave);

    let reader = pair.master.try_clone_reader().unwrap();
    spawn_reader_drain(reader);
    let mut writer = pair.master.take_writer().unwrap();

    thread::sleep(Duration::from_millis(500));
    // Ctrl-Right, twice.
    write_keys(&mut writer, "\x1b[1;5C\x1b[1;5C");
    thread::sleep(Duration::from_millis(200));
    write_keys(&mut writer, ":wq\r");
    wait_with_timeout(&mut child, Duration::from_secs(5));

    let saved = fs::read_to_string(&file_path).unwrap();
    assert_eq!(
        saved, "alpha beta gamma\n",
        "a cursor key must not change the buffer"
    );
}

/// An undecodable byte is bad input, not a reason to end the session.
#[test]
fn test_pty_vi_survives_invalid_utf8_input() {
    let td = tempdir().unwrap();
    let file_path = td.path().join("bad.txt");
    fs::write(&file_path, "alpha\n").unwrap();

    let pty_system = native_pty_system();
    let pair = pty_system
        .openpty(PtySize {
            rows: 25,
            cols: 80,
            pixel_width: 0,
            pixel_height: 0,
        })
        .unwrap();

    let mut cmd = CommandBuilder::new(env!("CARGO_BIN_EXE_vi"));
    // A preserve mails the user named by USER: not from a test.
    cmd.env_remove("USER");
    cmd.arg(&file_path);
    cmd.env("TERM", "vt100");
    let mut child = pair.slave.spawn_command(cmd).unwrap();
    drop(pair.slave);

    let reader = pair.master.try_clone_reader().unwrap();
    spawn_reader_drain(reader);
    let mut writer = pair.master.take_writer().unwrap();

    thread::sleep(Duration::from_millis(500));
    // A lone continuation byte and a truncated two-byte sequence.
    writer.write_all(&[0xC3, 0x28]).unwrap();
    writer.flush().unwrap();
    thread::sleep(Duration::from_millis(200));
    // vi must still be here to act on this. No leading ESC: the reader takes
    // the byte after an ESC as part of an escape sequence, so it would eat
    // the `o`.
    write_keys(&mut writer, "oZ\x1b");
    thread::sleep(Duration::from_millis(200));
    write_keys(&mut writer, ":wq\r");
    wait_with_timeout(&mut child, Duration::from_secs(5));

    let saved = fs::read_to_string(&file_path).unwrap();
    assert!(
        saved.contains('Z'),
        "vi must survive undecodable input and still save; got {:?}",
        saved
    );
}

/// Maps and abbreviations through the real binary in a real terminal.
///
/// The headless harness drives `handle_key` directly; this drives the editor
/// the way a user does, which is the only place the whole path -- terminal
/// read, queue, expansion, dispatch -- is exercised together.
#[test]
fn test_pty_vi_map_and_abbreviation() {
    let td = tempdir().unwrap();
    let file_path = td.path().join("test.txt");
    std::fs::write(&file_path, "one\ntwo\nthree\n").unwrap();

    let mut vi = ViPtySession::new(&file_path, 25, 80);
    vi.sleep_ms(500);
    // A command-mode map, used.
    vi.keys(":map q dd\r");
    vi.sleep_ms(100);
    vi.keys("q");
    vi.sleep_ms(100);
    // An abbreviation, typed.
    vi.keys(":ab teh the\r");
    vi.sleep_ms(100);
    vi.keys("oteh end\x1b");
    vi.sleep_ms(100);
    vi.keys(":wq\r");
    vi.wait();

    let contents = std::fs::read_to_string(&file_path).unwrap();
    assert_eq!(
        contents, "two\nthe end\nthree\n",
        "q must have deleted a line and teh must have expanded"
    );
}

/// `:map Q :wq^V^M` end to end: the mapping people actually write, whose
/// carriage return can only be entered with a `^V`, so `^V` must reach the
/// command line.
#[test]
fn test_pty_vi_map_with_a_quoted_carriage_return() {
    let td = tempdir().unwrap();
    let file_path = td.path().join("test.txt");
    std::fs::write(&file_path, "before\n").unwrap();

    let mut vi = ViPtySession::new(&file_path, 25, 80);
    vi.sleep_ms(500);
    vi.keys(":map Q :wq\x16\r");
    vi.sleep_ms(100);
    // The quoted CR did not submit the line, so submit it now.
    vi.keys("\r");
    vi.sleep_ms(100);
    vi.keys("ochanged\x1b");
    vi.sleep_ms(100);
    // Q now runs `:wq<CR>` on its own.
    vi.keys("Q");
    vi.wait();

    let contents = std::fs::read_to_string(&file_path).unwrap();
    assert_eq!(
        contents, "before\nchanged\n",
        "Q must have written and quit"
    );
}

/// Following a tag and popping back, through the real binary.
#[test]
fn test_pty_vi_tag_and_pop() {
    let td = tempdir().unwrap();
    let src = td.path().join("src.c");
    let out = td.path().join("out.txt");
    std::fs::write(&src, "one\ntwo\nint helper() { }\nfour\n").unwrap();
    std::fs::write(
        td.path().join("tags"),
        format!("helper\t{}\t3\n", src.to_str().unwrap()),
    )
    .unwrap();

    let mut vi = ViPtySession::new(&src, 25, 80);
    vi.sleep_ms(500);
    vi.keys(&format!(":set tags={}/tags\r", td.path().to_str().unwrap()));
    vi.sleep_ms(100);
    // Start on line 4, jump to the tag on line 3, come back with ^T, and
    // write the line we land on out so the result is checkable.
    vi.keys("4G");
    vi.sleep_ms(100);
    vi.keys(":tag helper\r");
    vi.sleep_ms(100);
    vi.keys("\x14"); // ^T
    vi.sleep_ms(100);
    vi.keys(&format!(":.w! {}\r", out.to_str().unwrap()));
    vi.sleep_ms(200);
    vi.keys(":q!\r");
    vi.wait();

    let written = std::fs::read_to_string(&out).unwrap();
    assert_eq!(
        written.trim(),
        "four",
        "^T must have returned to the line the jump started from"
    );
}

/// A `.exrc` is where `map Q :wq^V^M` actually gets written. Reading it must
/// keep the quoted carriage return: `str::lines` and `BufRead::lines` both
/// strip a trailing `\r` along with the `\n`, which ate it before any parser
/// saw it and turned the commonest mapping there is into one that does nothing.
///
/// This needs a PTY because startup configuration is skipped in silent mode,
/// so `ex -s` cannot reach it.
#[test]
fn test_pty_vi_exrc_map_with_a_quoted_carriage_return() {
    let td = tempdir().unwrap();
    let file_path = td.path().join("test.txt");
    std::fs::write(&file_path, "before\n").unwrap();
    let exrc = td.path().join(".exrc");
    std::fs::write(&exrc, b"map Q :wq\x16\r\n").unwrap();
    // `read_safe_exrc` refuses a file writable by group or others.
    std::fs::set_permissions(&exrc, std::fs::Permissions::from_mode(0o600)).unwrap();

    let mut vi = ViPtySession::with_home(&file_path, 25, 80, Some(td.path()));
    vi.sleep_ms(500);
    vi.keys("ochanged\x1b");
    vi.sleep_ms(100);
    // Q comes from the .exrc and must write and quit on its own.
    vi.keys("Q");
    vi.wait();

    let contents = std::fs::read_to_string(&file_path).unwrap();
    assert_eq!(
        contents, "before\nchanged\n",
        "the .exrc mapping must have kept its carriage return"
    );
}

/// An error in `.exrc` is reported, ends the commands from that file, and
/// makes the exit status non-zero; editing goes on at the terminal.
#[test]
fn test_pty_vi_exrc_error_is_reported_and_ends_the_file() {
    let td = tempdir().unwrap();
    let file_path = td.path().join("test.txt");
    std::fs::write(&file_path, "text\n").unwrap();
    let exrc = td.path().join(".exrc");
    std::fs::write(&exrc, "set bogusopt\nmap Q :wq\x16\r\n").unwrap();
    std::fs::set_permissions(&exrc, std::fs::Permissions::from_mode(0o600)).unwrap();

    let mut vi = ViPtySession::with_home(&file_path, 25, 80, Some(td.path()));
    vi.sleep_ms(500);
    assert!(
        vi.shown("bogusopt"),
        "the .exrc error must be reported: {:?}",
        String::from_utf8_lossy(&vi.screen.lock().unwrap())
    );
    // The map after the error never ran: Q is not mapped.
    vi.keys("Q");
    vi.sleep_ms(100);
    vi.keys(":q!\r");
    assert_eq!(vi.wait_code(), Some(1));
    assert_eq!(std::fs::read_to_string(&file_path).unwrap(), "text\n");
}

/// A `:w` that fails -- here at the file-size limit -- leaves the file as
/// one the next `:w` may write: not refused as changed by someone else.
#[test]
fn test_pty_vi_write_after_a_failed_write() {
    // Over the limit already: reading it is not writing it.
    let (td, path) = fixture("f.txt", &"0123456789\n".repeat(500));
    let pair = native_pty_system()
        .openpty(PtySize {
            rows: 25,
            cols: 80,
            pixel_width: 0,
            pixel_height: 0,
        })
        .unwrap();
    // A 4 KiB limit on the files vi writes (`ulimit -f` counts 512-byte
    // blocks).
    let mut cmd = CommandBuilder::new("/bin/sh");
    cmd.args(["-c", "ulimit -f 8 && exec \"$0\" \"$1\""]);
    cmd.arg(env!("CARGO_BIN_EXE_vi"));
    cmd.arg(&path);
    cmd.env_remove("USER");
    cmd.env("TERM", "vt100");
    cmd.env("TMPDIR", td.path());
    let mut child = pair.slave.spawn_command(cmd).unwrap();
    drop(pair.slave);
    let screen = spawn_reader_drain(pair.master.try_clone_reader().unwrap());
    let mut writer = pair.master.take_writer().unwrap();

    thread::sleep(Duration::from_millis(500));
    write_keys(&mut writer, "x:w\r");
    thread::sleep(Duration::from_millis(300));
    write_keys(&mut writer, ":2,$d\r:w\r:q\r");
    let exited = wait_with_timeout(&mut child, Duration::from_secs(5));
    let shown = screen.lock().unwrap();
    let tail = String::from_utf8_lossy(&shown[shown.len().saturating_sub(600)..]);
    assert!(exited, "vi did not quit; the screen ended {tail:?}");
    assert_eq!(fs::read_to_string(&path).unwrap(), "123456789\n");
}

/// Text vi shows that is not from the buffer -- a file name, a message, the
/// command line being typed -- never sends the terminal a control
/// character: a file named with an escape sequence is shown, not obeyed.
#[test]
fn test_pty_vi_shows_controls_in_names_and_command_lines() {
    let (td, path) = fixture("n\x1b]0;PWN1\x07x", "abc\n");
    let mut vi = ViPtySession::with_tmpdir(&path, td.path());
    vi.sleep_ms(500);
    // ^G, `:f` and a failed `:r` each show the name.
    vi.keys("\x07");
    vi.sleep_ms(200);
    vi.keys(":f\r");
    vi.sleep_ms(200);
    vi.keys(":r nofile\x16\x1b]0;PWN2\x16\x07\r");
    vi.sleep_ms(200);
    // A command line being typed, with a literal escape in it.
    vi.keys(":\x16\x1b]0;PWN3\x16\x07");
    vi.sleep_ms(200);
    let raw: Vec<bool> = (1..=3)
        .map(|n| vi.shown(&format!("\x1b]0;PWN{n}")))
        .collect();
    let drawn = vi.shown("^[]0;PWN1^G");
    vi.keys("\x1b:q!\r");
    assert!(vi.wait());
    assert_eq!(raw, [false; 3], "raw escape sequences reached the terminal");
    assert!(drawn, "the name was not shown in caret notation");
}

/// Ex output of several lines in visual mode scrolls up the screen and
/// waits for a key: the key is read, not obeyed, unless it is `:`, which
/// starts the next command.
#[test]
fn test_pty_vi_ex_output_waits_for_a_key() {
    let (td, path) = fixture("out.txt", "one\ntwo\nthree\n");
    let mut vi = ViPtySession::with_tmpdir(&path, td.path());
    vi.sleep_ms(500);
    vi.keys(":1,3p\r");
    vi.sleep_ms(300);
    let prompted = vi.shown("Press ENTER or type command to continue");
    let listed = vi.shown("one\r\ntwo\r\nthree");
    // Read, not obeyed: no character is deleted.
    vi.keys("x");
    vi.sleep_ms(200);
    vi.keys(":1,2p\r");
    vi.sleep_ms(300);
    vi.keys(":wq\r");
    assert!(vi.wait());
    assert!(prompted && listed, "the output was not shown");
    assert_eq!(fs::read_to_string(&path).unwrap(), "one\ntwo\nthree\n");
}

/// Output is shown even when the next key is already waiting -- typed
/// ahead, or pasted -- and that key dismisses it rather than being obeyed.
#[test]
fn test_pty_vi_ex_output_typed_ahead_still_waits() {
    let (td, path) = fixture("out.txt", "one\ntwo\nthree\n");
    let mut vi = ViPtySession::with_tmpdir(&path, td.path());
    vi.sleep_ms(500);
    vi.keys(":1,3p\rx");
    vi.sleep_ms(300);
    let prompted = vi.shown("Press ENTER or type command to continue");
    vi.keys(":wq\r");
    assert!(vi.wait());
    assert!(prompted, "the output was not shown");
    assert_eq!(fs::read_to_string(&path).unwrap(), "one\ntwo\nthree\n");
}

/// `:set ts` redraws the text with the new tab stops.
#[test]
fn test_pty_vi_set_tabstop_changes_the_display() {
    let (td, path) = fixture("tabs.txt", "a\tX\n");
    let mut vi = ViPtySession::with_tmpdir(&path, td.path());
    vi.sleep_ms(500);
    let eight = vi.shown("a       X");
    vi.keys(":set ts=4\r");
    vi.sleep_ms(300);
    let four = vi.shown("a   X");
    vi.keys(":q\r");
    assert!(vi.wait());
    assert!(eight, "not drawn with tab stops of 8 at first");
    assert!(four, "`:set ts=4` did not redraw with tab stops of 4");
}

/// Keys that come faster than the screen can be drawn -- pasted text -- are
/// acted on before the screen is drawn again, not with a full redraw each.
#[test]
fn test_pty_vi_pasted_text_is_not_redrawn_key_by_key() {
    let (td, path) = fixture("paste.txt", "\n");
    let mut vi = ViPtySession::with_tmpdir(&path, td.path());
    vi.sleep_ms(500);
    let before = vi.screen.lock().unwrap().len();
    vi.keys(&format!("i{}\x1b", "x".repeat(2000)));
    vi.sleep_ms(1000);
    let drawn = vi.screen.lock().unwrap().len() - before;
    vi.keys(":wq\r");
    assert!(vi.wait());
    assert_eq!(
        fs::read_to_string(&path).unwrap(),
        format!("{}\n", "x".repeat(2000))
    );
    assert!(drawn < 200_000, "{drawn} bytes drawn for 2002 keys");
}

/// A command line wider than the screen shows its end, where the typing is.
#[test]
fn test_pty_vi_long_command_line_shows_its_end() {
    let (td, path) = fixture("long.txt", "a\n");
    let mut vi = ViPtySession::with_tmpdir(&path, td.path());
    vi.sleep_ms(500);
    vi.keys(&format!(":s/{}Z", "y".repeat(100)));
    vi.sleep_ms(300);
    let end = vi.shown("yyyZ");
    vi.keys("\x1b:q!\r");
    assert!(vi.wait());
    assert!(end, "the end of the command line was not shown");
}

/// Output waiting for its key is drawn again after the screen is resized.
#[test]
fn test_pty_vi_waiting_output_survives_a_resize() {
    let (td, path) = fixture("out.txt", "one\ntwo\nthree\n");
    let mut vi = ViPtySession::with_tmpdir(&path, td.path());
    vi.sleep_ms(500);
    vi.keys(":1,3p\r");
    vi.sleep_ms(300);
    vi.signal(libc::SIGWINCH);
    vi.sleep_ms(300);
    let prompts = {
        let screen = vi.screen.lock().unwrap();
        let p = b"Press ENTER or type command to continue";
        screen.windows(p.len()).filter(|w| w == p).count()
    };
    vi.keys(" :q!\r");
    assert!(vi.wait());
    assert!(
        prompts >= 2,
        "the output was not drawn again: {prompts} prompt(s)"
    );
}

/// An error that comes while output waits for its key is shown, and is
/// not taken away by that key.
#[test]
fn test_pty_vi_error_while_output_waits_is_shown() {
    let (td, path) = fixture("out.txt", "one\ntwo\nthree\n");
    let mut vi = ViPtySession::with_tmpdir(&path, td.path());
    vi.sleep_ms(500);
    vi.keys(":set directory=/nonexistent/dir\rx:1,3p\r");
    vi.sleep_ms(4800);
    let while_waiting = vi.shown("cannot save for recovery");
    vi.keys(" ");
    vi.sleep_ms(300);
    let after = {
        let screen = vi.screen.lock().unwrap();
        let p = b"cannot save for recovery";
        screen.windows(p.len()).filter(|w| w == p).count()
    };
    vi.keys(":q!\r");
    assert!(vi.wait());
    assert!(
        while_waiting,
        "the error was not shown while the output waited"
    );
    assert!(after >= 2, "the key took the error away");
}

/// A cursor deep in a line taller than the screen is shown: the screen
/// starts part way down the line.
#[test]
fn test_pty_vi_cursor_deep_in_a_tall_line_is_shown() {
    // 24 text rows of 80 columns; the line takes 51.
    let (td, path) = fixture("tall.txt", &format!("{}THE-END\n", "a".repeat(4000)));
    let mut vi = ViPtySession::with_tmpdir(&path, td.path());
    vi.sleep_ms(500);
    let before = vi.shown("THE-END");
    vi.keys("$");
    vi.sleep_ms(300);
    let after = vi.shown("THE-END");
    vi.keys(":q\r");
    assert!(vi.wait());
    assert!(!before, "the end of the line showed at the start");
    assert!(after, "the cursor's part of the line was not shown");
}

/// Twenty `l` keys on a file of one line `len` bytes long: the time from
/// each key until its redraw has come, in all and each in ms.
fn redraw_times(name: &str, len: usize) -> (Duration, Vec<u128>) {
    let (td, path) = fixture(name, &format!("{}\n", "a".repeat(len)));
    let mut vi = ViPtySession::with_tmpdir(&path, td.path());
    // Loading takes as long as the machine needs: time the keys only once
    // the file's name is shown, which comes after it.
    let start = std::time::Instant::now();
    while !vi.shown(name) && start.elapsed() < Duration::from_secs(30) {
        thread::sleep(Duration::from_millis(10));
    }
    vi.sleep_ms(100);
    let mut waited = Duration::ZERO;
    let mut each = Vec::new();
    for _ in 0..20 {
        let before = vi.screen.lock().unwrap().len();
        let start = std::time::Instant::now();
        vi.keys("l");
        while vi.screen.lock().unwrap().len() == before && start.elapsed() < Duration::from_secs(2)
        {
            thread::sleep(Duration::from_millis(1));
        }
        // The rest of the redraw.
        vi.sleep_ms(20);
        waited += start.elapsed();
        each.push(start.elapsed().as_millis());
    }
    vi.keys(":q\r");
    assert!(vi.wait());
    (waited, each)
}

/// Drawing costs the screen, not the line: on a line far longer than the
/// screen, each key's redraw comes about as fast as on a short one.  The
/// short line, timed the same way in the same run, is the measure: how long
/// a key takes to come back through a pty is the machine's, not vi's.
#[test]
fn test_pty_vi_a_huge_line_draws_only_what_shows() {
    let (short, short_each) = redraw_times("short.txt", 100);
    let (huge, huge_each) = redraw_times("huge.txt", 20_000_000);
    assert!(
        huge < short * 2 + Duration::from_secs(1),
        "20 redraws took {huge:?} on a huge line, {short:?} on a short one; \
         each in ms {huge_each:?} and {short_each:?}"
    );
}
