//
// Copyright (c) 2024-2026 Hemi Labs, Inc.
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//

use std::io::{self, BufRead, Read, Write};
use std::path::{Path, PathBuf};

use clap::Parser;
use gettextrs::gettext;
use plib::io::input_reader;
use plib::locale::{next_char_offset, MAX_CHAR_LEN};

#[derive(Parser)]
#[command(version, about = gettext("asa - interpret carriage-control characters"))]
struct Args {
    #[arg(help = gettext("Files to read as input"))]
    files: Vec<PathBuf>,
}

/// Why a file stopped: reading it, or writing standard output.
#[derive(Debug)]
enum Failure {
    Input(io::Error),
    Output(io::Error),
}

/// Interpret one input stream, writing the result to `out`.
///
/// Each line's first character -- by `LC_CTYPE`, so one byte in the POSIX
/// locale, where every byte is a character -- is its carriage control, and
/// the rest of the line is written after the motion it asks for:
/// - `' '` and any character POSIX does not name: the next line
/// - `'0'`: a blank line, then the next line
/// - `'-'`: two blank lines (a non-POSIX extension)
/// - `'1'`: a new page
/// - `'+'`: back to the start of the current line, to overprint it; as the
///   first character of the input it is a space
///
/// A line's <newline> is held until the next line's control character is
/// known, since `'+'` replaces it with a <carriage-return>.
///
/// Bytes, not text: input need not be valid in any encoding, and what
/// follows the control character is copied unchanged.
fn asa_stream<R: BufRead, W: Write>(input: &mut R, out: &mut W) -> Result<(), Failure> {
    let mut first_line = true;
    let result = asa_lines(input, out, &mut first_line);
    // The last line's <newline>, held for a '+' that never came -- also
    // when a read failed partway, or the next file's first line would be
    // written onto this one.
    if !first_line {
        out.write_all(b"\n").map_err(Failure::Output)?;
    }
    result
}

/// The most of a line held at once. A longer line is copied through a
/// chunk at a time, so it costs no more memory than a short one.
const CHUNK: usize = 64 * 1024;

// The control character is read from a line's first chunk, so that chunk
// must have room for the longest character there is.
const _: () = assert!(CHUNK >= MAX_CHAR_LEN);

/// [`asa_stream`]'s lines, all but the last one's held <newline>, with
/// `first_line` left false once one has been written.
fn asa_lines<R: BufRead, W: Write>(
    input: &mut R,
    out: &mut W,
    first_line: &mut bool,
) -> Result<(), Failure> {
    let mut chunk: Vec<u8> = Vec::new();
    loop {
        let read = read_chunk(input, &mut chunk);
        if chunk.is_empty() {
            // The end of the input, or a read that failed before the line
            // began.
            return read.map(|_| ()).map_err(Failure::Input);
        }
        let end = text_end(&chunk);
        let control_end = next_char_offset(&chunk, 0).expect("a line is never empty");
        // A multibyte control character is none POSIX names.
        let control = if control_end == 1 { chunk[0] } else { b' ' };
        let control = if *first_line && control == b'+' {
            b' '
        } else {
            control
        };

        let separator: &[u8] = match (*first_line, control) {
            (true, _) => b"",
            (false, b'+') => b"\r",
            (false, _) => b"\n",
        };
        let advance: &[u8] = match control {
            b'0' => b"\n",
            b'-' => b"\n\n",
            b'1' => b"\x0c",
            _ => b"",
        };
        let text = &chunk[control_end.min(end)..end];
        for part in [separator, advance, text] {
            out.write_all(part).map_err(Failure::Output)?;
        }
        *first_line = false;
        // What was read of a line whose read then failed has been written.
        read.map_err(Failure::Input)?;

        // A full chunk that did not reach the line's <newline>: the line
        // goes on.
        while chunk.len() == CHUNK && !chunk.ends_with(b"\n") {
            let read = read_chunk(input, &mut chunk);
            out.write_all(&chunk[..text_end(&chunk)])
                .map_err(Failure::Output)?;
            read.map_err(Failure::Input)?;
        }
    }
}

/// Read the next [`CHUNK`] bytes of the current line into `chunk`,
/// replacing what it held: through the line's <newline>, or fewer at the
/// end of the input. When a read fails, what was read before it is in
/// `chunk`.
fn read_chunk<R: BufRead>(input: &mut R, chunk: &mut Vec<u8>) -> io::Result<usize> {
    chunk.clear();
    input.by_ref().take(CHUNK as u64).read_until(b'\n', chunk)
}

/// Where the text of `chunk` ends: before its <newline>, if it has one.
fn text_end(chunk: &[u8]) -> usize {
    chunk.len() - usize::from(chunk.ends_with(b"\n"))
}

/// Interpret the file `pathname` (standard input for `-`).
fn asa_file<W: Write>(pathname: &Path, out: &mut W) -> Result<(), Failure> {
    let mut reader = input_reader(pathname, true).map_err(Failure::Input)?;
    asa_stream(&mut reader, out)
}

fn main() {
    plib::diag::init_locale("asa");

    let mut args = plib::optarg::parse::<Args>();

    // if no files, read from stdin (use "-" to indicate stdin)
    if args.files.is_empty() {
        args.files.push(PathBuf::from("-"));
    }

    // Block-buffered: a write(2) per line made asa thirty times slower than
    // `cat` over the same file.
    let mut out = io::BufWriter::new(io::stdout().lock());
    for filename in &args.files {
        match asa_file(filename, &mut out) {
            Ok(()) => {}
            Err(Failure::Input(e)) => {
                // What came before the failure, before the diagnostic.
                flush_or_exit(&mut out);
                plib::diag::error_path(filename, &plib::diag::io_error_text(&e));
            }
            Err(Failure::Output(e)) => write_error_exit(&e),
        }
    }
    flush_or_exit(&mut out);
    drop(out);
    plib::diag::flush_stdout();

    std::process::exit(plib::diag::exit_status())
}

/// Write out what `out` holds, or report the failure and exit.
fn flush_or_exit<W: Write>(out: &mut W) {
    if let Err(e) = out.flush() {
        write_error_exit(&e);
    }
}

/// Report a failed write to standard output and exit 1: every later file
/// would fail the same way.
fn write_error_exit(e: &io::Error) -> ! {
    plib::diag::write_error(e);
    std::process::exit(1);
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::io::{BufReader, Read};

    /// Yields `data`, then fails every read, as a disk does when it gives
    /// out partway through a file.
    struct FailsAfter(&'static [u8]);

    impl Read for FailsAfter {
        fn read(&mut self, buf: &mut [u8]) -> io::Result<usize> {
            if self.0.is_empty() {
                return Err(io::Error::other("the disk gave out"));
            }
            let n = self.0.len().min(buf.len());
            buf[..n].copy_from_slice(&self.0[..n]);
            self.0 = &self.0[n..];
            Ok(n)
        }
    }

    // A file that fails partway still ends its last line, or the next
    // file's first line would be written onto it.
    #[test]
    fn read_error_ends_the_held_line() {
        let mut out = Vec::new();
        let result = asa_stream(&mut BufReader::new(FailsAfter(b" a\n b\n")), &mut out);
        assert!(matches!(result, Err(Failure::Input(_))), "{result:?}");
        assert_eq!(out, b"a\nb\n");
    }

    // Past the first chunk of a line too: its later chunks are written as
    // they are read, and a failed read still ends the line.
    #[test]
    fn read_error_in_a_later_chunk_writes_what_was_read() {
        let text = "x".repeat(CHUNK + 5);
        let input: &'static [u8] = format!(" a\n {text}").into_bytes().leak();
        let mut out = Vec::new();
        let result = asa_stream(&mut BufReader::new(FailsAfter(input)), &mut out);
        assert!(matches!(result, Err(Failure::Input(_))), "{result:?}");
        assert!(out == format!("a\n{text}\n").as_bytes());
    }

    // A line cut short by a failed read is still written: what was read of
    // it, then its <newline>.
    #[test]
    fn read_error_partway_through_a_line_writes_what_was_read() {
        for (input, expected) in [
            (&b" a\n b"[..], &b"a\nb\n"[..]),
            (b" a\n 0123456789abcdefghij", b"a\n0123456789abcdefghij\n"),
            (b" a\n+b\n c", b"a\rb\nc\n"),
        ] {
            let mut out = Vec::new();
            let result = asa_stream(
                &mut BufReader::with_capacity(4, FailsAfter(input)),
                &mut out,
            );
            assert!(matches!(result, Err(Failure::Input(_))), "{result:?}");
            assert_eq!(out, expected, "{:?}", String::from_utf8_lossy(input));
        }
    }

    /// `input` through asa, read `capacity` bytes at a time.
    fn asa_bytes(input: &[u8], capacity: usize) -> Vec<u8> {
        let mut out = Vec::new();
        let result = asa_stream(&mut BufReader::with_capacity(capacity, input), &mut out);
        assert!(result.is_ok(), "{result:?}");
        out
    }

    // However the reads fall -- one byte, a few, or more than a chunk -- the
    // output is the same: a line's first chunk and the rest of it may each
    // span reads, and a <newline> may fall at any place in a read.
    #[test]
    fn output_does_not_depend_on_how_reads_fall() {
        let long = "x".repeat(2 * CHUNK + 7);
        // A line whose text and <newline> fill a chunk exactly, and one whose
        // text alone does.
        let fills = "y".repeat(CHUNK - 2);
        let fills_but_newline = "y".repeat(CHUNK - 1);
        let short_head = "z".repeat(MAX_CHAR_LEN);
        let cases: Vec<(String, String)> = vec![
            (
                " a\n+b\n0c\n1d\n-e\n".into(),
                "a\rb\n\nc\n\x0cd\n\n\ne\n".into(),
            ),
            ("+first\n\n text\n".into(), "first\n\ntext\n".into()),
            (
                format!(" {short_head}\n+{short_head}"),
                format!("{short_head}\r{short_head}\n"),
            ),
            (format!(" {long}\n+{long}"), format!("{long}\r{long}\n")),
            (format!(" {fills}\n+z\n"), format!("{fills}\rz\n")),
            (
                format!(" {fills_but_newline}\n+z\n"),
                format!("{fills_but_newline}\rz\n"),
            ),
            (
                format!(" {fills_but_newline}"),
                format!("{fills_but_newline}\n"),
            ),
            (" ".into(), "\n".into()),
            ("".into(), "".into()),
        ];
        for (input, expected) in &cases {
            for capacity in [
                1,
                2,
                3,
                MAX_CHAR_LEN - 1,
                MAX_CHAR_LEN,
                MAX_CHAR_LEN + 1,
                8192,
                CHUNK + 1,
            ] {
                assert_eq!(
                    asa_bytes(input.as_bytes(), capacity),
                    expected.as_bytes(),
                    "input {input:?}, capacity {capacity}"
                );
            }
        }
    }

    /// The calling thread's locale set to a UTF-8 one, and back on drop;
    /// other test threads keep theirs.
    #[cfg(any(target_os = "linux", target_os = "macos"))]
    struct ThreadUtf8Locale {
        old: libc::locale_t,
        new: libc::locale_t,
    }

    #[cfg(any(target_os = "linux", target_os = "macos"))]
    impl ThreadUtf8Locale {
        fn new() -> Option<Self> {
            let name = std::ffi::CString::new(plib::testing::utf8_locale()?).ok()?;
            // SAFETY: `name` is a valid C string; a null base asks for a
            // new locale object, which is checked before use.
            let new = unsafe {
                libc::newlocale(libc::LC_CTYPE_MASK, name.as_ptr(), std::ptr::null_mut())
            };
            if new.is_null() {
                return None;
            }
            // SAFETY: `new` is a valid locale object, installed for this
            // thread only; the previous one is restored on drop.
            let old = unsafe { libc::uselocale(new) };
            Some(Self { old, new })
        }
    }

    #[cfg(any(target_os = "linux", target_os = "macos"))]
    impl Drop for ThreadUtf8Locale {
        fn drop(&mut self) {
            // SAFETY: `old` was this thread's locale; once it is back in
            // place nothing uses `new`, which `newlocale` returned.
            unsafe {
                libc::uselocale(self.old);
                libc::freelocale(self.new);
            }
        }
    }

    // A multibyte control character is one character however the reads
    // split it, and goes whole.
    #[cfg(any(target_os = "linux", target_os = "macos"))]
    #[test]
    fn multibyte_control_character_split_across_reads() {
        let Some(_locale) = ThreadUtf8Locale::new() else {
            return;
        };
        let input = " a\n\u{65e5}b\n+\u{e9}c\n".as_bytes();
        for capacity in [1, 2, 3, 8192] {
            assert_eq!(asa_bytes(input, capacity), "a\nb\r\u{e9}c\n".as_bytes());
        }
    }

    #[test]
    fn read_error_before_any_line_writes_nothing() {
        let mut out = Vec::new();
        let result = asa_stream(&mut BufReader::new(FailsAfter(b"")), &mut out);
        assert!(matches!(result, Err(Failure::Input(_))), "{result:?}");
        assert_eq!(out, b"");
    }
}
