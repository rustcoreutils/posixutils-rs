//
// Copyright (c) 2024-2026 Hemi Labs, Inc.
// Copyright (c) 2026 Jeff Garzik
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//

//! The decoder: [`Decoder`], a [`Read`] adapter.

use std::io::{self, BufReader, Read};

use crate::{BIT_MASK, BLOCK_MODE, CLEAR, FIRST, INIT_BITS, MAGIC, MAX_BITS};

/// Entries in the string table: one for every code of 16 bits.
const TABLE_SIZE: usize = 1 << 16;

/// A format error: the input is not a .Z stream, or is corrupt.
fn invalid(msg: impl Into<String>) -> io::Error {
    io::Error::new(io::ErrorKind::InvalidData, msg.into())
}

/// The codes of a stream, read a group at a time.
///
/// compress(1) writes codes in groups of `n_bits` bytes -- eight codes --
/// and starts a new group when the width changes or the table is cleared,
/// so the rest of a group is skipped then. Every read keeps what it got, so
/// that an error from the inner reader (`WouldBlock`, `Interrupted`) can
/// be retried without losing a byte.
#[derive(Debug)]
struct CodeReader {
    group: [u8; MAX_BITS as usize],
    /// Bytes of `group` read so far.
    len: usize,
    /// Bits of `group` taken as codes.
    pos: usize,
    /// `group` is complete: `n_bits` bytes, or fewer at the end of input.
    complete: bool,
    /// The inner reader has reported its end.
    at_eof: bool,
}

impl CodeReader {
    fn new() -> Self {
        Self {
            group: [0; MAX_BITS as usize],
            len: 0,
            pos: 0,
            complete: false,
            at_eof: false,
        }
    }

    /// The next code of `n_bits` bits, or `None` at the end of input.
    fn next<R: Read>(&mut self, inner: &mut R, n_bits: u32) -> io::Result<Option<u32>> {
        let n = n_bits as usize;
        if self.complete && self.pos + n > self.len * 8 {
            if self.at_eof {
                return Ok(None);
            }
            self.start_group();
        }
        while !self.complete {
            if self.len == n || self.at_eof {
                self.complete = true;
                break;
            }
            match inner.read(&mut self.group[self.len..n])? {
                0 => self.at_eof = true,
                got => self.len += got,
            }
        }
        if self.pos + n > self.len * 8 {
            // A final group too short for another code.
            return Ok(None);
        }
        Ok(Some(self.take(n_bits)))
    }

    /// Take `n_bits` bits at `pos`, least significant bit first.
    fn take(&mut self, n_bits: u32) -> u32 {
        // A code of up to 16 bits, starting at any bit, lies in 3 bytes.
        let byte = self.pos / 8;
        let shift = self.pos % 8;
        let mut word = 0u32;
        for (i, &b) in self.group[byte..self.len.min(byte + 3)].iter().enumerate() {
            word |= u32::from(b) << (8 * i);
        }
        self.pos += n_bits as usize;
        (word >> shift) & ((1 << n_bits) - 1)
    }

    fn start_group(&mut self) {
        self.len = 0;
        self.pos = 0;
        self.complete = false;
    }

    /// Skip the rest of the current group: what follows starts a new one.
    fn skip_group(&mut self) {
        if self.at_eof {
            self.pos = self.len * 8;
            self.complete = true;
        } else {
            self.start_group();
        }
    }
}

/// The state of a stream, once its header has been read.
#[derive(Debug)]
struct Stream {
    max_bits: u8,
    block_mode: bool,
    /// `1 << max_bits`: no string is defined at or past it.
    max_max_code: u32,
    n_bits: u32,
    /// The highest code read at the current width.
    max_code: u32,
    /// The code the next string is defined at.
    free_ent: u32,
    /// The previous code, `None` before the first.
    old_code: Option<u32>,
    /// The first byte of the previous code's string.
    fin_char: u8,
    /// Each string is its prefix's string and one more byte.
    prefix: Box<[u16]>,
    suffix: Box<[u8]>,
}

impl Stream {
    /// The stream a header announces.
    fn new(header: [u8; 3]) -> io::Result<Self> {
        if header[..2] != MAGIC {
            return Err(invalid("not in compressed format"));
        }
        let max_bits = header[2] & BIT_MASK;
        if max_bits > MAX_BITS {
            return Err(invalid(format!(
                "compressed with {max_bits} bits, can only handle {MAX_BITS} bits"
            )));
        }
        let block_mode = header[2] & BLOCK_MODE != 0;
        let mut suffix = vec![0u8; TABLE_SIZE].into_boxed_slice();
        for (code, s) in suffix.iter_mut().take(256).enumerate() {
            *s = code as u8;
        }
        Ok(Self {
            max_bits,
            block_mode,
            max_max_code: 1 << max_bits,
            n_bits: INIT_BITS,
            max_code: (1 << INIT_BITS) - 1,
            free_ent: if block_mode { FIRST } else { 256 },
            old_code: None,
            fin_char: 0,
            prefix: vec![0u16; TABLE_SIZE].into_boxed_slice(),
            suffix,
        })
    }

    /// Decode the next code onto `stack`, last byte first. `Ok(false)` at
    /// the end of the stream.
    fn decode<R: Read>(
        &mut self,
        codes: &mut CodeReader,
        inner: &mut R,
        stack: &mut Vec<u8>,
    ) -> io::Result<bool> {
        loop {
            if self.free_ent > self.max_code {
                // Every width but the last holds a power of two of codes,
                // whole groups of eight, so in a stream any compress writes
                // this skip moves nothing; the one after a CLEAR does.
                codes.skip_group();
                self.n_bits += 1;
                self.max_code = if self.n_bits == u32::from(self.max_bits) {
                    self.max_max_code
                } else {
                    (1 << self.n_bits) - 1
                };
            }
            let Some(code) = codes.next(inner, self.n_bits)? else {
                return Ok(false);
            };

            let Some(old_code) = self.old_code else {
                if code >= 256 {
                    return Err(invalid(format!(
                        "corrupt input: first code {code} is not a byte"
                    )));
                }
                self.old_code = Some(code);
                self.fin_char = code as u8;
                stack.push(self.fin_char);
                return Ok(true);
            };

            if code == CLEAR && self.block_mode {
                // The next string is CLEAR's code, harmlessly redefined by
                // the code that follows.
                self.free_ent = FIRST - 1;
                codes.skip_group();
                self.n_bits = INIT_BITS;
                self.max_code = (1 << INIT_BITS) - 1;
                continue;
            }

            let in_code = code;
            let mut code = code;
            if code >= self.free_ent {
                if code > self.free_ent {
                    return Err(invalid(format!(
                        "corrupt input: code {code} is past the table's end, {}",
                        self.free_ent
                    )));
                }
                // The string being defined: the previous one, and its own
                // first byte.
                stack.push(self.fin_char);
                code = old_code;
            }
            while code >= 256 {
                stack.push(self.suffix[code as usize]);
                code = u32::from(self.prefix[code as usize]);
                if stack.len() > TABLE_SIZE {
                    // Prefixes always lead to lower codes in a stream any
                    // encoder can write; this guards against a cycle.
                    return Err(invalid("corrupt input: string table cycle"));
                }
            }
            self.fin_char = self.suffix[code as usize];
            stack.push(self.fin_char);

            if self.free_ent < self.max_max_code {
                self.prefix[self.free_ent as usize] = old_code as u16;
                self.suffix[self.free_ent as usize] = self.fin_char;
                self.free_ent += 1;
            }
            self.old_code = Some(in_code);
            return Ok(true);
        }
    }
}

/// Where a decoder is.
#[derive(Debug)]
enum State {
    /// Reading the three-byte header; this much of it so far.
    Header([u8; 3], usize),
    Codes(Box<Stream>),
    /// The stream ended.
    Done,
    /// The input was not a valid stream; every read fails with this.
    Failed(io::ErrorKind, String),
}

/// Decompresses a .Z stream read from an inner reader.
///
/// The inner reader is buffered internally, so a plain [`File`] is read
/// efficiently; [`into_inner`](Decoder::into_inner) returns it, and any
/// input read ahead is lost then.
///
/// An empty input is an empty stream, as compress(1) has it. The format has
/// no end marker and no checksum: a stream cut short decodes to a prefix of
/// its data without error, and only some corruption is detectable.
///
/// An error from the inner reader is returned as it is, and the read can be
/// retried; one that comes after a read has decoded some bytes is returned
/// by the next read, after those bytes. A format error ([`io::ErrorKind::InvalidData`]) is final: every
/// later read returns it again.
///
/// ```
/// use std::io::Read;
/// use unix_lzw::Decoder;
///
/// let z = unix_lzw::compress(b"hello, hello, hello");
/// let mut text = String::new();
/// Decoder::new(&z[..]).read_to_string(&mut text)?;
/// assert_eq!(text, "hello, hello, hello");
/// # Ok::<(), std::io::Error>(())
/// ```
///
/// [`File`]: std::fs::File
#[derive(Debug)]
pub struct Decoder<R: Read> {
    inner: BufReader<R>,
    state: State,
    codes: CodeReader,
    /// Decoded bytes not yet returned, last first.
    stack: Vec<u8>,
    /// The header's code width, once read.
    max_bits: Option<u8>,
    /// An error from the inner reader that came after output a read
    /// returned; the next read returns it.
    deferred: Option<io::Error>,
}

impl<R: Read> Decoder<R> {
    /// A decoder reading the stream from `inner`.
    pub fn new(inner: R) -> Self {
        Self {
            inner: BufReader::new(inner),
            state: State::Header([0; 3], 0),
            codes: CodeReader::new(),
            stack: Vec::new(),
            max_bits: None,
            deferred: None,
        }
    }

    /// The largest code width the stream's header announces, once it has
    /// been read.
    pub fn max_bits(&self) -> Option<u8> {
        self.max_bits
    }

    /// The inner reader.
    pub fn get_ref(&self) -> &R {
        self.inner.get_ref()
    }

    /// The inner reader. Reading from it directly corrupts the stream.
    pub fn get_mut(&mut self) -> &mut R {
        self.inner.get_mut()
    }

    /// The inner reader; what was read ahead of the decoder is lost.
    pub fn into_inner(self) -> R {
        self.inner.into_inner()
    }

    /// Decode more of the stream onto the stack. `Ok(false)` at its end.
    fn advance(&mut self) -> io::Result<bool> {
        loop {
            match &mut self.state {
                State::Header(header, len) => {
                    while *len < 3 {
                        match self.inner.read(&mut header[*len..])? {
                            0 => break,
                            got => *len += got,
                        }
                    }
                    self.state = match *len {
                        0 => State::Done,
                        3 => {
                            let stream = Stream::new(*header)?;
                            self.max_bits = Some(stream.max_bits);
                            State::Codes(Box::new(stream))
                        }
                        _ => return Err(invalid("not in compressed format")),
                    };
                }
                State::Codes(stream) => {
                    let more = stream.decode(&mut self.codes, &mut self.inner, &mut self.stack)?;
                    if !more {
                        self.state = State::Done;
                    }
                    return Ok(more);
                }
                State::Done => return Ok(false),
                State::Failed(kind, msg) => return Err(io::Error::new(*kind, msg.clone())),
            }
        }
    }
}

impl<R: Read> Read for Decoder<R> {
    fn read(&mut self, buf: &mut [u8]) -> io::Result<usize> {
        if let Some(e) = self.deferred.take() {
            return Err(e);
        }
        let mut n = 0;
        while n < buf.len() {
            if !self.stack.is_empty() {
                let take = self.stack.len().min(buf.len() - n);
                let from = self.stack.len() - take;
                for (dst, &src) in buf[n..n + take]
                    .iter_mut()
                    .zip(self.stack[from..].iter().rev())
                {
                    *dst = src;
                }
                self.stack.truncate(from);
                n += take;
                continue;
            }
            match self.advance() {
                Ok(true) => {}
                Ok(false) => break,
                Err(e) => {
                    if e.kind() == io::ErrorKind::InvalidData {
                        self.state = State::Failed(e.kind(), e.to_string());
                    }
                    // What was decoded before the error is returned first,
                    // and the error by the next read.
                    if n > 0 {
                        if e.kind() != io::ErrorKind::InvalidData {
                            self.deferred = Some(e);
                        }
                        break;
                    }
                    return Err(e);
                }
            }
        }
        Ok(n)
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn decode(z: &[u8]) -> io::Result<Vec<u8>> {
        let mut out = Vec::new();
        Decoder::new(z).read_to_end(&mut out)?;
        Ok(out)
    }

    #[test]
    fn codes_are_read_least_significant_bit_first() {
        let mut codes = CodeReader::new();
        let mut input: &[u8] = &[0x01, 0xff, 0x01];
        assert_eq!(codes.next(&mut input, 9).unwrap(), Some(0x101));
        assert_eq!(codes.next(&mut input, 9).unwrap(), Some(0x0ff));
        // Six bits remain: too few for a code.
        assert_eq!(codes.next(&mut input, 9).unwrap(), None);
    }

    #[test]
    fn skipping_a_group_moves_to_the_next_n_bits_bytes() {
        let mut data = vec![0u8; 9];
        data[0] = 0x05; // the first 9-bit code is 5
        data.extend_from_slice(&[0x07, 0x00]); // the next group's first code
        let mut input = &data[..];
        let mut codes = CodeReader::new();
        assert_eq!(codes.next(&mut input, 9).unwrap(), Some(5));
        codes.skip_group();
        assert_eq!(codes.next(&mut input, 10).unwrap(), Some(7));
    }

    #[test]
    fn empty_input_is_an_empty_stream() {
        assert_eq!(decode(b"").unwrap(), b"");
    }

    #[test]
    fn a_short_or_foreign_header_is_not_compressed_data() {
        for bad in [&b"\x1f"[..], b"\x1f\x9d", b"\x1f\x8b\x08", b"plain text"] {
            let err = decode(bad).unwrap_err();
            assert_eq!(err.kind(), io::ErrorKind::InvalidData, "{bad:?}");
            assert_eq!(err.to_string(), "not in compressed format");
        }
    }

    #[test]
    fn more_than_sixteen_bits_is_refused() {
        let err = decode(b"\x1f\x9d\x91").unwrap_err();
        assert_eq!(err.kind(), io::ErrorKind::InvalidData);
        assert!(err.to_string().contains("17 bits"), "{err}");
    }

    #[test]
    fn a_header_alone_is_an_empty_stream() {
        assert_eq!(decode(b"\x1f\x9d\x90").unwrap(), b"");
    }

    #[test]
    fn the_reserved_header_bits_are_ignored() {
        assert_eq!(decode(b"\x1f\x9d\xf0\x61\x00").unwrap(), b"a");
    }

    #[test]
    fn a_first_code_past_the_bytes_is_corrupt() {
        // 0x101 as the first code.
        let err = decode(b"\x1f\x9d\x90\x01\x01").unwrap_err();
        assert_eq!(err.kind(), io::ErrorKind::InvalidData);
    }

    #[test]
    fn a_code_past_the_next_string_is_corrupt() {
        // 'a', then 258 where the next string is 257.
        let err = decode(&[0x1f, 0x9d, 0x90, 0x61, 0x04, 0x02]).unwrap_err();
        assert!(err.to_string().contains("past the table"), "{err}");
    }

    #[test]
    fn the_string_being_defined_decodes() {
        // 'a', then 257: "aa", defined by this very code.
        assert_eq!(
            decode(&[0x1f, 0x9d, 0x90, 0x61, 0x02, 0x02]).unwrap(),
            b"aaa"
        );
    }

    #[test]
    fn without_block_mode_256_is_a_string() {
        // 'a', 'b', then 256 = "ab": no CLEAR code reserved.
        let mut w = Vec::new();
        let mut acc: u64 = 0x61 | (0x62 << 9) | (0x100 << 18);
        for _ in 0..4 {
            w.push(acc as u8);
            acc >>= 8;
        }
        let mut z = vec![0x1f, 0x9d, 0x10];
        z.extend_from_slice(&w);
        assert_eq!(decode(&z).unwrap(), b"abab");
    }

    #[test]
    fn a_format_error_is_returned_by_every_later_read() {
        let mut decoder = Decoder::new(&b"\x1f\x9d\x90\x01\x01"[..]);
        let mut buf = [0u8; 8];
        assert!(decoder.read(&mut buf).is_err());
        assert_eq!(
            decoder.read(&mut buf).unwrap_err().kind(),
            io::ErrorKind::InvalidData
        );
    }

    #[test]
    fn what_was_decoded_before_a_format_error_is_returned_first() {
        // 'a', then a code past the table.
        let z = [0x1f, 0x9d, 0x90, 0x61, 0x04, 0x02];
        let mut decoder = Decoder::new(&z[..]);
        let mut buf = [0u8; 8];
        assert_eq!(decoder.read(&mut buf).unwrap(), 1);
        assert_eq!(buf[0], b'a');
        assert!(decoder.read(&mut buf).is_err());
    }

    #[test]
    fn max_bits_is_known_once_the_header_is_read() {
        let z = crate::compress_with_max_bits(b"x", 12).unwrap();
        let mut decoder = Decoder::new(&z[..]);
        assert_eq!(decoder.max_bits(), None);
        decoder.read_exact(&mut [0u8; 1]).unwrap();
        assert_eq!(decoder.max_bits(), Some(12));
        decoder.read_to_end(&mut Vec::new()).unwrap();
        assert_eq!(decoder.max_bits(), Some(12), "after the end");
    }

    #[test]
    fn a_zero_length_read_reads_nothing() {
        let mut decoder = Decoder::new(&b"\x1f\x9d\x90\x61\x00"[..]);
        assert_eq!(decoder.read(&mut []).unwrap(), 0);
        assert_eq!(decoder.max_bits(), None);
    }

    /// Hands out `data`, then fails once with `error`, then reports the end.
    struct FailsOnce {
        data: Vec<u8>,
        error: Option<io::ErrorKind>,
    }

    impl Read for FailsOnce {
        fn read(&mut self, buf: &mut [u8]) -> io::Result<usize> {
            if !self.data.is_empty() {
                let n = buf.len().min(self.data.len());
                buf[..n].copy_from_slice(&self.data[..n]);
                self.data.drain(..n);
                return Ok(n);
            }
            match self.error.take() {
                Some(kind) => Err(kind.into()),
                None => Ok(0),
            }
        }
    }

    #[test]
    fn an_inner_error_after_some_output_is_not_lost() {
        let text = b"a line of text, and another line of text\n".repeat(50);
        let z = crate::compress(&text);
        let mut decoder = Decoder::new(FailsOnce {
            data: z[..z.len() / 2].to_vec(),
            error: Some(io::ErrorKind::ConnectionReset),
        });
        let mut out = vec![0u8; text.len()];
        let n = decoder.read(&mut out).unwrap();
        assert!(n > 0 && text.starts_with(&out[..n]));
        let err = decoder.read(&mut out).unwrap_err();
        assert_eq!(err.kind(), io::ErrorKind::ConnectionReset);
        // Reported once, like any inner error. Reading on, the codes read
        // before it are decoded, and the inner reader's end ends the stream.
        let mut rest = out[..n].to_vec();
        decoder.read_to_end(&mut rest).unwrap();
        assert!(rest.len() > n && text.starts_with(&rest));
    }

    #[test]
    fn read_to_end_fails_when_the_inner_reader_fails() {
        let text = b"0123456789".repeat(500);
        let z = crate::compress(&text);
        let mut decoder = Decoder::new(FailsOnce {
            data: z[..z.len() - 3].to_vec(),
            error: Some(io::ErrorKind::ConnectionReset),
        });
        let err = decoder.read_to_end(&mut Vec::new()).unwrap_err();
        assert_eq!(err.kind(), io::ErrorKind::ConnectionReset);
    }
}
