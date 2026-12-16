//
// Copyright (c) 2025-2026 Jeff Garzik
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//

//! Terminal abstraction for raw mode and control.

use crate::error::{Result, ViError};
use std::io::{self, Write};
use std::os::unix::io::AsRawFd;
use termios::{
    tcsetattr, Termios, ECHO, ICANON, ICRNL, IEXTEN, ISIG, IXON, OPOST, TCSAFLUSH, TCSANOW, VMIN,
    VQUIT, VTIME,
};

/// Terminal size.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct TerminalSize {
    /// Number of rows.
    pub rows: u16,
    /// Number of columns.
    pub cols: u16,
}

impl Default for TerminalSize {
    fn default() -> Self {
        Self { rows: 24, cols: 80 }
    }
}

/// Terminal abstraction for raw mode and control sequences.
pub struct Terminal {
    /// Original terminal settings.
    original_termios: Option<Termios>,
    /// Current terminal size.
    size: TerminalSize,
    /// Whether raw mode is enabled.
    raw_mode: bool,
    /// Whether, in raw mode, the interrupt and suspend characters are
    /// signals; off for the one key after a `^V`, which takes them
    /// literally.
    signal_keys: bool,
}

impl Terminal {
    /// Create a new terminal instance.
    pub fn new() -> Result<Self> {
        let size = Self::get_size_internal()?;
        Ok(Self {
            original_termios: None,
            size,
            raw_mode: false,
            signal_keys: true,
        })
    }

    /// Create a dummy terminal for headless/testing mode.
    /// This terminal does not interact with any real terminal.
    pub fn new_dummy() -> Self {
        Self {
            original_termios: None,
            size: TerminalSize::default(),
            raw_mode: false,
            signal_keys: true,
        }
    }

    /// The raw-mode settings vi drives the terminal with.
    ///
    /// Split out from [`Self::enable_raw_mode`] so the flag arithmetic can be
    /// asserted without a tty: the `IEXTEN` clearing below only *manifests* on
    /// BSD-derived systems, so a behavioral test for it cannot run on Linux.
    fn raw_termios(original: Termios) -> Termios {
        let mut raw = original;

        // Input flags: disable ICRNL (translate CR to NL), IXON (XON/XOFF flow control)
        raw.c_iflag &= !(ICRNL | IXON);

        // Output flags: disable OPOST (post-processing)
        raw.c_oflag &= !(OPOST);

        // Local flags: disable ECHO, ICANON (canonical mode) and IEXTEN
        // (implementation-defined input processing).
        //
        // IEXTEN matters for `^V`. On BSD-derived systems, including macOS, it
        // enables the line discipline's VLNEXT "literal next" handling even
        // with ICANON off: the driver eats the `^V` and passes the following
        // byte through itself, so vi never sees the `^V` and reads the next
        // byte as an ordinary key, so `^V ESC` would leave insert mode instead
        // of inserting a literal ESC. Linux only applies VLNEXT under ICANON,
        // which is already cleared above.
        raw.c_lflag &= !(ECHO | ICANON | IEXTEN);

        // ISIG stays on, so the interrupt character is SIGINT the moment it
        // is typed, and can stop a command that is running (POSIX ex,
        // ASYNCHRONOUS EVENTS; the ex rationale requires map loops be
        // interruptible).  The suspend character stays a signal too.  Every
        // other signal character is disabled: quit would kill vi with the
        // edits unsaved, and the BSD delayed-suspend and status characters
        // are `^Y` and `^T`, which are vi commands.
        raw.c_lflag |= ISIG;
        raw.c_cc[VQUIT] = libc::_POSIX_VDISABLE;
        #[cfg(any(
            target_vendor = "apple",
            target_os = "freebsd",
            target_os = "netbsd",
            target_os = "openbsd",
            target_os = "dragonfly"
        ))]
        {
            raw.c_cc[libc::VDSUSP] = libc::_POSIX_VDISABLE;
            raw.c_cc[libc::VSTATUS] = libc::_POSIX_VDISABLE;
        }

        // Control characters: read returns after 1 byte, no timeout
        raw.c_cc[VMIN] = 1;
        raw.c_cc[VTIME] = 0;

        raw
    }

    /// Enable raw mode.
    pub fn enable_raw_mode(&mut self) -> Result<()> {
        if self.raw_mode {
            return Ok(());
        }

        let stdin_fd = io::stdin().as_raw_fd();
        let original = Termios::from_fd(stdin_fd).map_err(ViError::Io)?;

        self.original_termios = Some(original);
        self.apply_raw(TCSAFLUSH)?;
        if let Ok(mut saved) = RESTORE_ON_PANIC.lock() {
            *saved = Some(original);
        }

        self.raw_mode = true;
        crate::signals::catch_stop(true);
        Ok(())
    }

    /// Set the terminal to vi's raw settings, as `signal_keys` has them,
    /// `when` as `tcsetattr` takes it.
    fn apply_raw(&self, when: libc::c_int) -> Result<()> {
        let Some(original) = self.original_termios else {
            return Ok(());
        };
        let mut raw = Self::raw_termios(original);
        if !self.signal_keys {
            raw.c_lflag &= !ISIG;
        }
        tcsetattr(io::stdin().as_raw_fd(), when, &raw).map_err(ViError::Io)
    }

    /// Set vi's raw settings again, after a stop: whatever had the terminal
    /// in the meantime may have changed them.
    pub fn reassert_raw_mode(&mut self) -> Result<()> {
        if self.raw_mode {
            self.apply_raw(TCSANOW)?;
            crate::signals::catch_stop(true);
            Ok(())
        } else {
            self.enable_raw_mode()
        }
    }

    /// Whether the interrupt and suspend characters are signals (`on`) or
    /// keys like any other.  Typeahead is kept.
    pub fn set_signal_keys(&mut self, on: bool) -> Result<()> {
        if self.signal_keys == on {
            return Ok(());
        }
        self.signal_keys = on;
        if self.raw_mode {
            self.apply_raw(TCSANOW)?;
        }
        Ok(())
    }

    /// Whether the terminal is currently in raw mode.
    ///
    /// `disable_raw_mode` returns `Ok` whether or not it had anything to do, so
    /// its result cannot tell a caller the previous state; restoring raw mode
    /// on a *cooked* ex terminal would stop it delivering whole lines.
    pub fn is_raw_mode(&self) -> bool {
        self.raw_mode
    }

    /// Disable raw mode and restore original settings.
    pub fn disable_raw_mode(&mut self) -> Result<()> {
        if !self.raw_mode {
            return Ok(());
        }

        if let Some(original) = self.original_termios {
            let stdin_fd = io::stdin().as_raw_fd();
            tcsetattr(stdin_fd, TCSAFLUSH, &original).map_err(ViError::Io)?;
        }

        self.raw_mode = false;
        if let Ok(mut saved) = RESTORE_ON_PANIC.lock() {
            *saved = None;
        }
        crate::signals::catch_stop(false);
        Ok(())
    }

    /// Get terminal size.
    /// The terminal's `stty erase` character, if one is configured.
    ///
    /// Read from the termios captured before raw mode was entered, so it
    /// reflects the user's actual settings rather than a fixed `^H`.
    pub fn erase_char(&self) -> Option<char> {
        self.cc_char(termios::VERASE)
    }

    /// The terminal's `stty kill` character, if one is configured.
    pub fn kill_char(&self) -> Option<char> {
        self.cc_char(termios::VKILL)
    }

    fn cc_char(&self, idx: usize) -> Option<char> {
        let t = self.original_termios.as_ref()?;
        let b = t.c_cc[idx];
        // 0 means "disabled"; _POSIX_VDISABLE is also commonly 0 or 0xff.
        if b == 0 || b == 0xff {
            None
        } else {
            Some(b as char)
        }
    }

    pub fn size(&self) -> TerminalSize {
        self.size
    }

    /// Refresh terminal size.
    pub fn refresh_size(&mut self) -> Result<()> {
        self.size = Self::get_size_internal()?;
        Ok(())
    }

    /// Minimum terminal dimensions (safety bounds).
    const MIN_ROWS: u16 = 2;
    const MIN_COLS: u16 = 10;
    /// Maximum terminal dimensions (safety bounds against malformed values).
    const MAX_ROWS: u16 = 1000;
    const MAX_COLS: u16 = 1000;

    /// Get terminal size using ioctl.
    fn get_size_internal() -> Result<TerminalSize> {
        // POSIX: COLUMNS and LINES override system-selected size
        // Get ioctl values first as fallback
        let (ioctl_rows, ioctl_cols) = unsafe {
            let mut ws: libc::winsize = std::mem::zeroed();
            if libc::ioctl(libc::STDOUT_FILENO, libc::TIOCGWINSZ, &mut ws) == -1 {
                // Fallback to defaults if ioctl fails
                (TerminalSize::default().rows, TerminalSize::default().cols)
            } else if ws.ws_row == 0 || ws.ws_col == 0 {
                // If values are zero or invalid, use defaults
                (TerminalSize::default().rows, TerminalSize::default().cols)
            } else {
                // Clamp values to safe bounds to protect against
                // excessive memory allocation from malformed terminal responses
                let rows = ws.ws_row.clamp(Self::MIN_ROWS, Self::MAX_ROWS);
                let cols = ws.ws_col.clamp(Self::MIN_COLS, Self::MAX_COLS);
                (rows, cols)
            }
        };

        // POSIX: If LINES is set and contains a valid number, use it
        let rows = std::env::var("LINES")
            .ok()
            .and_then(|s| s.parse::<u16>().ok())
            .map(|r| r.clamp(Self::MIN_ROWS, Self::MAX_ROWS))
            .unwrap_or(ioctl_rows);

        // POSIX: If COLUMNS is set and contains a valid number, use it
        let cols = std::env::var("COLUMNS")
            .ok()
            .and_then(|s| s.parse::<u16>().ok())
            .map(|c| c.clamp(Self::MIN_COLS, Self::MAX_COLS))
            .unwrap_or(ioctl_cols);

        Ok(TerminalSize { rows, cols })
    }

    /// Clear the entire screen.
    pub fn clear_screen(&self) -> Result<()> {
        let mut stdout = io::stdout();
        stdout.write_all(b"\x1b[2J")?;
        stdout.flush()?;
        Ok(())
    }

    /// Clear from cursor to end of screen.
    pub fn clear_to_end(&self) -> Result<()> {
        let mut stdout = io::stdout();
        stdout.write_all(b"\x1b[J")?;
        stdout.flush()?;
        Ok(())
    }

    /// Clear from cursor to end of line.
    pub fn clear_line_to_end(&self) -> Result<()> {
        let mut stdout = io::stdout();
        stdout.write_all(b"\x1b[K")?;
        stdout.flush()?;
        Ok(())
    }

    /// Clear entire line.
    pub fn clear_line(&self) -> Result<()> {
        let mut stdout = io::stdout();
        stdout.write_all(b"\x1b[2K")?;
        stdout.flush()?;
        Ok(())
    }

    /// Move cursor to position (1-indexed row and column).
    pub fn move_cursor(&self, row: u16, col: u16) -> Result<()> {
        let mut stdout = io::stdout();
        write!(stdout, "\x1b[{};{}H", row, col)?;
        stdout.flush()?;
        Ok(())
    }

    /// Move cursor to home (top-left).
    pub fn move_cursor_home(&self) -> Result<()> {
        let mut stdout = io::stdout();
        stdout.write_all(b"\x1b[H")?;
        stdout.flush()?;
        Ok(())
    }

    /// Hide cursor.
    pub fn hide_cursor(&self) -> Result<()> {
        let mut stdout = io::stdout();
        stdout.write_all(b"\x1b[?25l")?;
        stdout.flush()?;
        Ok(())
    }

    /// Show cursor.
    pub fn show_cursor(&self) -> Result<()> {
        let mut stdout = io::stdout();
        stdout.write_all(b"\x1b[?25h")?;
        stdout.flush()?;
        Ok(())
    }

    /// Ring the terminal bell.
    pub fn bell(&self) -> Result<()> {
        let mut stdout = io::stdout();
        stdout.write_all(b"\x07")?;
        stdout.flush()?;
        Ok(())
    }

    /// Enter alternate screen buffer.
    pub fn enter_alternate_screen(&self) -> Result<()> {
        let mut stdout = io::stdout();
        stdout.write_all(b"\x1b[?1049h")?;
        stdout.flush()?;
        Ok(())
    }

    /// Leave alternate screen buffer.
    pub fn leave_alternate_screen(&self) -> Result<()> {
        let mut stdout = io::stdout();
        stdout.write_all(b"\x1b[?1049l")?;
        stdout.flush()?;
        Ok(())
    }

    /// Write a string at the current cursor position.
    pub fn write_str(&self, s: &str) -> Result<()> {
        let mut stdout = io::stdout();
        stdout.write_all(s.as_bytes())?;
        stdout.flush()?;
        Ok(())
    }

    /// Write bytes at the current cursor position.
    pub fn write_bytes(&self, bytes: &[u8]) -> Result<()> {
        let mut stdout = io::stdout();
        stdout.write_all(bytes)?;
        stdout.flush()?;
        Ok(())
    }

    /// Flush output.
    pub fn flush(&self) -> Result<()> {
        io::stdout().flush()?;
        Ok(())
    }
}

impl Default for Terminal {
    fn default() -> Self {
        Self::new().unwrap_or_else(|_| Self {
            original_termios: None,
            size: TerminalSize::default(),
            raw_mode: false,
            signal_keys: true,
        })
    }
}

/// The settings to put back should vi panic while it has the terminal raw:
/// the panic hook cannot reach the `Terminal`.
static RESTORE_ON_PANIC: std::sync::Mutex<Option<Termios>> = std::sync::Mutex::new(None);

/// Have a panic give the terminal back -- the settings the user had, the
/// normal screen -- before its message is written, so that the message is
/// seen and the shell is usable.  The editor then saves the buffer for
/// recovery as the panic unwinds (`Editor`'s `Drop`).
pub fn install_panic_hook() {
    let previous = std::panic::take_hook();
    std::panic::set_hook(Box::new(move |info| {
        let saved = RESTORE_ON_PANIC.try_lock().ok().and_then(|mut s| s.take());
        if let Some(original) = saved {
            let _ = tcsetattr(io::stdin().as_raw_fd(), TCSAFLUSH, &original);
            let mut stdout = io::stdout();
            let _ = stdout.write_all(b"\x1b[?1049l\r\n");
            let _ = stdout.flush();
        }
        previous(info);
    }));
}

impl Drop for Terminal {
    fn drop(&mut self) {
        let _ = self.disable_raw_mode();
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::sync::Mutex;
    use termios::{VINTR, VSUSP};

    // Env vars are process-global; serialize tests that modify COLUMNS/LINES
    static ENV_LOCK: Mutex<()> = Mutex::new(());

    #[test]
    fn test_terminal_size_default() {
        let size = TerminalSize::default();
        assert_eq!(size.rows, 24);
        assert_eq!(size.cols, 80);
    }

    #[test]
    fn test_columns_env_override() {
        let _guard = ENV_LOCK.lock().unwrap();
        std::env::set_var("COLUMNS", "60");
        let term = Terminal::new();
        std::env::remove_var("COLUMNS");

        if let Ok(term) = term {
            let size = term.size();
            assert_eq!(size.cols, 60);
        }
    }

    #[test]
    fn test_lines_env_override() {
        let _guard = ENV_LOCK.lock().unwrap();
        std::env::set_var("LINES", "30");
        let term = Terminal::new();
        std::env::remove_var("LINES");

        if let Ok(term) = term {
            let size = term.size();
            assert_eq!(size.rows, 30);
        }
    }

    #[test]
    fn test_both_env_override() {
        let _guard = ENV_LOCK.lock().unwrap();
        std::env::set_var("COLUMNS", "100");
        std::env::set_var("LINES", "40");
        let term = Terminal::new();
        std::env::remove_var("COLUMNS");
        std::env::remove_var("LINES");

        if let Ok(term) = term {
            let size = term.size();
            assert_eq!(size.cols, 100);
            assert_eq!(size.rows, 40);
        }
    }

    #[test]
    fn test_invalid_env_values_fallback() {
        let _guard = ENV_LOCK.lock().unwrap();
        std::env::set_var("COLUMNS", "invalid");
        std::env::set_var("LINES", "not-a-number");
        let term = Terminal::new();
        std::env::remove_var("COLUMNS");
        std::env::remove_var("LINES");

        if let Ok(term) = term {
            let size = term.size();
            assert!(size.cols >= 10);
            assert!(size.rows >= 2);
        }
    }

    /// `^V` (VLNEXT) must reach vi, not be consumed by the line discipline.
    ///
    /// On BSD-derived systems, including macOS, IEXTEN enables the driver's
    /// "literal next" handling even with ICANON off, so a set IEXTEN makes the
    /// tty swallow the `^V` and hand vi the following byte as an ordinary key
    /// -- `^V ESC` leaves insert mode instead of inserting a literal ESC.
    /// Linux only applies VLNEXT under ICANON, so the behavioral PTY test for
    /// this cannot fail here; assert the flag arithmetic directly instead.
    #[test]
    fn test_raw_mode_clears_iexten_and_friends() {
        // Start from a termios with every local flag set, so a flag surviving
        // the mask is unambiguous rather than an artifact of the host default.
        let mut original: Termios = unsafe { std::mem::zeroed() };
        original.c_lflag = !0;
        original.c_iflag = !0;
        original.c_oflag = !0;
        original.c_cc[VINTR] = 3;
        original.c_cc[VQUIT] = 0x1c;
        original.c_cc[VSUSP] = 26;

        let raw = Terminal::raw_termios(original);

        assert_eq!(
            raw.c_lflag & IEXTEN,
            0,
            "IEXTEN must be cleared: ^V has to reach vi"
        );
        assert_eq!(raw.c_lflag & ICANON, 0, "ICANON must be cleared");
        assert_eq!(raw.c_lflag & ECHO, 0, "ECHO must be cleared");
        assert_eq!(raw.c_lflag & ISIG, ISIG, "ISIG must be set: ^C interrupts");
        assert_eq!(raw.c_cc[VQUIT], libc::_POSIX_VDISABLE, "quit must be off");
        assert_eq!(raw.c_cc[VINTR], original.c_cc[VINTR], "interrupt is kept");
        assert_eq!(raw.c_cc[VSUSP], original.c_cc[VSUSP], "suspend is kept");
        assert_eq!(
            raw.c_iflag & (ICRNL | IXON),
            0,
            "ICRNL/IXON must be cleared"
        );
        assert_eq!(raw.c_oflag & OPOST, 0, "OPOST must be cleared");
        assert_eq!(raw.c_cc[VMIN], 1, "read must return after one byte");
        assert_eq!(raw.c_cc[VTIME], 0, "read must not time out");
    }
}
