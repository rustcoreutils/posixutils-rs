//
// Copyright (c) 2026 Jeff Garzik
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//

//! Text read in -- a file, a command's output -- as lines.

use super::Line;
use std::io::{self, BufRead};

/// The lines of `input`, read a line at a time: each split at its newline
/// (the last line's is optional) and decoded on its own
/// ([`crate::bytes::decode`]), so the text is never held whole.  A newline
/// byte is never part of a multibyte character, so this is the decoding of
/// the whole, split.
///
/// A read error ends the lines; [`LineReader::finish`] reports it.
pub struct LineReader<R> {
    input: R,
    raw: Vec<u8>,
    bytes: u64,
    error: Option<io::Error>,
}

impl<R: BufRead> LineReader<R> {
    pub fn new(input: R) -> Self {
        Self {
            input,
            raw: Vec::new(),
            bytes: 0,
            error: None,
        }
    }

    /// The number of bytes read, or the error that ended the reading.
    pub fn finish(self) -> io::Result<u64> {
        match self.error {
            Some(e) => Err(e),
            None => Ok(self.bytes),
        }
    }
}

impl<R: BufRead> Iterator for LineReader<R> {
    type Item = Line;

    fn next(&mut self) -> Option<Line> {
        if self.error.is_some() {
            return None;
        }
        self.raw.clear();
        match self.input.read_until(b'\n', &mut self.raw) {
            Ok(0) => None,
            Ok(n) => {
                self.bytes += n as u64;
                let text = self.raw.strip_suffix(b"\n").unwrap_or(&self.raw);
                Some(Line::from(crate::bytes::decode(text)))
            }
            Err(e) => {
                self.error = Some(e);
                None
            }
        }
    }
}

/// The lines of text already in memory ([`LineReader`]); reading a slice
/// cannot fail.
pub fn decode_lines(bytes: &[u8]) -> LineReader<&[u8]> {
    LineReader::new(bytes)
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::buffer::split_lines;

    #[test]
    fn test_decode_lines_is_decode_then_split() {
        for bytes in [
            &b""[..],
            b"\n",
            b"a",
            b"a\n\nb\n",
            b"a\r\nb",
            b"\xe2\x82\n\xff\n\xe2\x82\xac",
            b"\xe2\x82",
        ] {
            let whole = crate::bytes::decode(bytes);
            let split: Vec<&str> = split_lines(&whole).collect();
            let mut reader = decode_lines(bytes);
            let lines: Vec<Line> = reader.by_ref().collect();
            let got: Vec<&str> = lines.iter().map(Line::content).collect();
            assert_eq!(got, split, "{bytes:?}");
            assert_eq!(reader.finish().unwrap(), bytes.len() as u64);
        }
    }

    /// A read error ends the lines and is reported, after the lines read.
    #[test]
    fn test_a_read_error_ends_the_lines() {
        struct Failing<'a>(&'a [u8]);
        impl io::Read for Failing<'_> {
            fn read(&mut self, buf: &mut [u8]) -> io::Result<usize> {
                if self.0.is_empty() {
                    return Err(io::Error::other("bad disk"));
                }
                let n = self.0.len().min(buf.len());
                buf[..n].copy_from_slice(&self.0[..n]);
                self.0 = &self.0[n..];
                Ok(n)
            }
        }
        let mut reader = LineReader::new(io::BufReader::new(Failing(b"a\nb\nc")));
        let got: Vec<String> = reader.by_ref().map(|l| l.content().to_string()).collect();
        assert_eq!(got, ["a", "b"]);
        assert!(reader.finish().is_err());
    }
}
