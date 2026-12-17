//
// Copyright (c) 2026 Jeff Garzik
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//

//! Asynchronous signal handling for vi/ex.
//!
//! POSIX requires an interactive editor to react to terminal resizes
//! (SIGWINCH) and job-control resume (SIGCONT), and to treat an interrupt
//! (SIGINT) as a command-cancel rather than terminating. Handlers here only
//! set an `AtomicBool` (an async-signal-safe operation) and write a byte to
//! a self-pipe; the editor's input waits on standard input and that pipe
//! together (see [`wait_for_input`]), so a signal ends the wait even when
//! it lands just before the wait begins -- which `EINTR` alone misses.

use std::sync::atomic::{AtomicBool, AtomicI32, Ordering};

/// The self-pipe: its read end, and the write end the handlers write to
/// (-1 until the first handler is installed).
static WAKE_READ: AtomicI32 = AtomicI32::new(-1);
static WAKE_WRITE: AtomicI32 = AtomicI32::new(-1);

/// Note in the self-pipe that a signal came.  Async-signal-safe: `write(2)`
/// on a non-blocking pipe, and a full pipe already says so.
fn wake() {
    let fd = WAKE_WRITE.load(Ordering::SeqCst);
    if fd >= 0 {
        // SAFETY: one byte from a static, to a descriptor this module owns.
        unsafe { libc::write(fd, b"!".as_ptr().cast(), 1) };
    }
}

/// Make the self-pipe, once.
fn make_wake_pipe() {
    if WAKE_READ.load(Ordering::SeqCst) >= 0 {
        return;
    }
    let mut fds = [-1; 2];
    // SAFETY: `fds` has room for the two descriptors pipe(2) returns.
    if unsafe { libc::pipe(fds.as_mut_ptr()) } != 0 {
        return;
    }
    for fd in fds {
        // SAFETY: fcntl on descriptors just made.
        unsafe {
            let flags = libc::fcntl(fd, libc::F_GETFL);
            libc::fcntl(fd, libc::F_SETFL, flags | libc::O_NONBLOCK);
            libc::fcntl(fd, libc::F_SETFD, libc::FD_CLOEXEC);
        }
    }
    WAKE_READ.store(fds[0], Ordering::SeqCst);
    WAKE_WRITE.store(fds[1], Ordering::SeqCst);
}

/// The read end of the pipe a signal handler writes a byte to, so a poll
/// on it wakes; -1 before the handlers are installed.
pub fn wake_fd() -> libc::c_int {
    WAKE_READ.load(Ordering::SeqCst)
}

/// Wait until standard input can be read (`Ok`) or a signal has come since
/// the last wait (`Err` of kind `Interrupted`).
pub fn wait_for_input() -> std::io::Result<()> {
    let wake = WAKE_READ.load(Ordering::SeqCst);
    let mut fds = [
        libc::pollfd {
            fd: libc::STDIN_FILENO,
            events: libc::POLLIN,
            revents: 0,
        },
        libc::pollfd {
            fd: wake,
            events: libc::POLLIN,
            revents: 0,
        },
    ];
    let count = if wake >= 0 { 2 } else { 1 };
    // SAFETY: `fds` holds `count` initialised entries.
    let n = unsafe { libc::poll(fds.as_mut_ptr(), count, -1) };
    let signalled = n < 0 || (count == 2 && fds[1].revents != 0);
    if n < 0 && std::io::Error::last_os_error().kind() != std::io::ErrorKind::Interrupted {
        return Err(std::io::Error::last_os_error());
    }
    if signalled {
        // Drained whether poll saw the byte or a signal cut it short, so a
        // byte left behind cannot report the same signal twice.
        if wake >= 0 {
            let mut drain = [0u8; 64];
            // SAFETY: reading into a local buffer from the non-blocking pipe.
            while unsafe { libc::read(wake, drain.as_mut_ptr().cast(), drain.len()) } > 0 {}
        }
        return Err(std::io::ErrorKind::Interrupted.into());
    }
    Ok(())
}

/// Set when the terminal window size changed (SIGWINCH).
pub static SIGWINCH_RECEIVED: AtomicBool = AtomicBool::new(false);
/// Set when the process resumed from job-control stop (SIGCONT).
pub static SIGCONT_RECEIVED: AtomicBool = AtomicBool::new(false);
/// Set when an interrupt was requested (SIGINT).
pub static SIGINT_RECEIVED: AtomicBool = AtomicBool::new(false);
/// Set on hangup or termination (SIGHUP/SIGTERM): preserve the buffer and exit.
pub static HANGUP_RECEIVED: AtomicBool = AtomicBool::new(false);
/// Set when vi is to stop (SIGTSTP): the terminal is put back first.
pub static SIGTSTP_RECEIVED: AtomicBool = AtomicBool::new(false);

extern "C" fn handle_sigwinch(_: libc::c_int) {
    SIGWINCH_RECEIVED.store(true, Ordering::SeqCst);
    wake();
}

extern "C" fn handle_sigcont(_: libc::c_int) {
    SIGCONT_RECEIVED.store(true, Ordering::SeqCst);
    wake();
}

extern "C" fn handle_sigint(_: libc::c_int) {
    SIGINT_RECEIVED.store(true, Ordering::SeqCst);
    wake();
}

extern "C" fn handle_sigtstp(_: libc::c_int) {
    SIGTSTP_RECEIVED.store(true, Ordering::SeqCst);
    wake();
}

extern "C" fn handle_hangup(_: libc::c_int) {
    HANGUP_RECEIVED.store(true, Ordering::SeqCst);
    wake();
}

/// Install `handler` for `signum` *without* `SA_RESTART`.
///
/// This is the whole point of not using `libc::signal`: on the platforms this
/// targets it has BSD semantics, which include `SA_RESTART`, so the kernel
/// restarts an interrupted `read` instead of returning `EINTR`.  The editor's
/// input loop services signals only when a read comes back interrupted, so with
/// `SA_RESTART` the flags set below are not observed until the user happens to
/// press a key -- and SIGHUP/SIGTERM, which have no key coming, would take the
/// unsaved buffer with them.
fn install(signum: libc::c_int, handler: extern "C" fn(libc::c_int)) {
    make_wake_pipe();
    unsafe {
        let mut action: libc::sigaction = std::mem::zeroed();
        action.sa_sigaction = handler as usize;
        libc::sigemptyset(&mut action.sa_mask);
        action.sa_flags = 0; // deliberately not SA_RESTART
        libc::sigaction(signum, &action, std::ptr::null_mut());
    }
}

/// Install handlers for SIGHUP and SIGTERM (buffer preservation). Idempotent;
/// installed for both visual and ex modes.
pub fn install_hangup_handlers() {
    install(libc::SIGHUP, handle_hangup);
    install(libc::SIGTERM, handle_hangup);
}

extern "C" fn handle_write_failure(_: libc::c_int) {}

/// Make a failed write an error, never the end of the session with the
/// buffer unsaved.  SIGPIPE: a write to a pipe with no reader is then
/// EPIPE -- `:w !cmd`, a `!` filter or `:r !cmd` whose program stops
/// reading, ex printing into a pipeline that has closed.  SIGXFSZ: a write
/// past the file-size limit is EFBIG.  Caught rather than ignored, as a
/// caught signal goes back to the default across `exec`, so the programs
/// vi runs start as they would anywhere.
pub fn survive_write_failures() {
    for signum in [libc::SIGPIPE, libc::SIGXFSZ] {
        // SAFETY: an all-zero sigaction is valid; its handler and mask are
        // then set through the API.
        unsafe {
            let mut action: libc::sigaction = std::mem::zeroed();
            let handler: extern "C" fn(libc::c_int) = handle_write_failure;
            action.sa_sigaction = handler as usize;
            libc::sigemptyset(&mut action.sa_mask);
            action.sa_flags = libc::SA_RESTART;
            libc::sigaction(signum, &action, std::ptr::null_mut());
        }
    }
}

/// Install the ex-mode handler for SIGINT, which ex acts on itself (POSIX ex,
/// ASYNCHRONOUS EVENTS). Idempotent.
pub fn install_ex_handlers() {
    install(libc::SIGINT, handle_sigint);
}

/// Install the visual-mode signal handlers. Idempotent.
pub fn install_visual_handlers() {
    install(libc::SIGWINCH, handle_sigwinch);
    install(libc::SIGCONT, handle_sigcont);
    install(libc::SIGINT, handle_sigint);
}

/// Whether vi catches the stop signal, to put the terminal back before it
/// stops: while the terminal is raw (see `Terminal::enable_raw_mode`), and
/// only then.  With the terminal as the user had it, ex mode and `:!`
/// commands stop by the default action, with nothing to put back.
pub fn catch_stop(on: bool) {
    if on {
        install(libc::SIGTSTP, handle_sigtstp);
    } else {
        // SAFETY: sigaction with a default-action record.
        unsafe {
            let dfl = default_action();
            libc::sigaction(libc::SIGTSTP, &dfl, std::ptr::null_mut());
        }
    }
}

/// A `sigaction` record for the default action.
fn default_action() -> libc::sigaction {
    // SAFETY: an all-zero sigaction is a valid value, and its mask is then
    // set empty through the API.
    unsafe {
        let mut dfl: libc::sigaction = std::mem::zeroed();
        dfl.sa_sigaction = libc::SIG_DFL;
        libc::sigemptyset(&mut dfl.sa_mask);
        dfl
    }
}

/// While one of these lives, the stop signal takes its default action.
///
/// Held while vi waits for a child.  The suspend character stops the whole
/// foreground group, the child too; caught, it would leave vi blocked in
/// `wait` for a child that never ends, and the shell never given the
/// terminal back.  By default, vi stops with the child, and both are
/// continued together.
pub struct StopDefault {
    old: libc::sigaction,
}

impl StopDefault {
    pub fn new() -> Self {
        let dfl = default_action();
        // SAFETY: an all-zero sigaction is a valid value to read into.
        let mut old: libc::sigaction = unsafe { std::mem::zeroed() };
        // SAFETY: sigaction with valid records.
        unsafe { libc::sigaction(libc::SIGTSTP, &dfl, &mut old) };
        Self { old }
    }
}

impl Default for StopDefault {
    fn default() -> Self {
        Self::new()
    }
}

impl Drop for StopDefault {
    fn drop(&mut self) {
        // SAFETY: restores the record read in `new`.
        unsafe { libc::sigaction(libc::SIGTSTP, &self.old, std::ptr::null_mut()) };
    }
}

/// Stop this process's group now, as the suspend character does, and
/// return once it is continued.  The stop signal's own handler, if any, is
/// set aside for the duration, so it stops rather than being caught.
pub fn stop_now() {
    let _stop = StopDefault::new();
    // SAFETY: kill on this process's own group.
    unsafe { libc::kill(0, libc::SIGTSTP) };
}

/// Atomically read and clear a signal flag.
pub fn take(flag: &AtomicBool) -> bool {
    flag.swap(false, Ordering::SeqCst)
}

#[cfg(test)]
mod tests {
    use super::*;

    fn stop_disposition() -> libc::sighandler_t {
        // SAFETY: a query only; `old` is written by the call.
        unsafe {
            let mut old: libc::sigaction = std::mem::zeroed();
            libc::sigaction(libc::SIGTSTP, std::ptr::null(), &mut old);
            old.sa_sigaction
        }
    }

    /// The stop signal is caught only while vi asks (raw mode), and takes
    /// its default action while a `StopDefault` lives, as during a child.
    ///
    /// The disposition is the process's, and the tests running alongside
    /// change it whenever they run a command: the check runs in a process
    /// of its own, this test again with only itself to run.
    #[test]
    fn test_stop_is_caught_only_when_asked() {
        const ALONE: &str = "VI_SIGNALS_TEST_ALONE";
        if std::env::var_os(ALONE).is_some() {
            check_stop_disposition();
            return;
        }
        let status = std::process::Command::new(std::env::current_exe().unwrap())
            .args([
                "--exact",
                "signals::tests::test_stop_is_caught_only_when_asked",
                "--test-threads=1",
                "--quiet",
            ])
            .env(ALONE, "1")
            .status()
            .unwrap();
        assert!(status.success());
    }

    fn check_stop_disposition() {
        let caught = handle_sigtstp as extern "C" fn(libc::c_int) as libc::sighandler_t;
        catch_stop(true);
        assert_eq!(stop_disposition(), caught);
        {
            let _stop = StopDefault::new();
            assert_eq!(stop_disposition(), libc::SIG_DFL);
        }
        assert_eq!(stop_disposition(), caught);
        catch_stop(false);
        assert_eq!(stop_disposition(), libc::SIG_DFL);
    }
}
