//
// Copyright (c) 2024-2026 Hemi Labs, Inc.
// Copyright (c) 2026 Jeff Garzik
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//

//! The encoder: [`Encoder`], a [`Write`] adapter, over [`Lzw`], the state
//! machine that turns bytes into codes and does no I/O of its own.

use std::io::{self, Write};

use crate::{BLOCK_MODE, CLEAR, FIRST, INIT_BITS, MAGIC, MAX_BITS, MIN_BITS};

/// Slots in the string table's hash: a prime, so that the secondary probe
/// visits every slot, and large enough that 65536 codes fill it to 95%.
const HSIZE: usize = 69_001;

/// Input bytes between two checks of the compression ratio once the string
/// table is full.
const CHECK_GAP: u64 = 10_000;

/// Input bytes taken by one [`Encoder::write`] call; what they compress to
/// is held until the next call, a flush or the end.
const WRITE_CHUNK: usize = 64 * 1024;

/// Codes packed into bytes, least significant bit first, as compress(1)
/// writes them.
#[derive(Debug, Default)]
struct BitWriter {
    /// Bits not yet written out, in the low `n_acc` bits.
    acc: u64,
    n_acc: u32,
    /// Bits written since the current code width began: the start of the
    /// stream after the header, a change of width, or a CLEAR.
    region_bits: u64,
    /// Every bit written, the header's included.
    total_bits: u64,
}

impl BitWriter {
    /// Append the low `n` bits of `value`.
    fn put(&mut self, value: u32, n: u32, out: &mut Vec<u8>) {
        debug_assert!(n <= 32 && (n == 32 || value >> n == 0));
        self.acc |= u64::from(value) << self.n_acc;
        self.n_acc += n;
        self.region_bits += u64::from(n);
        self.total_bits += u64::from(n);
        while self.n_acc >= 8 {
            out.push(self.acc as u8);
            self.acc >>= 8;
            self.n_acc -= 8;
        }
    }

    /// Fill the current group of `n_bits` bytes with zero bits, so that what
    /// follows starts a new region at a group boundary. Nothing is written
    /// when the region already ends on one.
    fn pad_group(&mut self, n_bits: u32, out: &mut Vec<u8>) {
        let group = u64::from(n_bits) * 8;
        let mut fill = (group - self.region_bits % group) % group;
        while fill > 0 {
            let n = fill.min(32) as u32;
            self.put(0, n, out);
            fill -= u64::from(n);
        }
        self.region_bits = 0;
    }

    /// Write out the last bits, the final byte padded with zeros.
    fn finish(&mut self, out: &mut Vec<u8>) {
        if self.n_acc > 0 {
            out.push(self.acc as u8);
            self.total_bits += u64::from(8 - self.n_acc);
            self.acc = 0;
            self.n_acc = 0;
        }
    }
}

/// The compression ratio as compress(1) measures it, input bytes per output
/// byte with eight fractional bits, saturating rather than overflowing.
fn ratio(bytes_in: u64, bytes_out: u64) -> u64 {
    if bytes_in > 0x007f_ffff {
        match bytes_out >> 8 {
            0 => 0x7fff_ffff,
            d => bytes_in / d,
        }
    } else {
        (bytes_in << 8) / bytes_out.max(1)
    }
}

/// The LZW state machine, from bytes to codes. Pure: it appends what it
/// writes to a caller's buffer.
///
/// Two counts are kept for the string table. `free_ent` is the encoder's:
/// the code its next new string gets. `dec_free` is what a decoder reading
/// the stream holds at the same point, one behind, since a decoder defines
/// a string only when it reads the code after it. The code width follows
/// `dec_free`, because the width a code is read at is the decoder's to
/// decide; so the stream is readable by every decoder, at `-b 9` too.
#[derive(Debug)]
pub(crate) struct Lzw {
    max_bits: u32,
    /// `1 << max_bits`: no code reaches it.
    max_max_code: u32,
    /// The current code width.
    n_bits: u32,
    free_ent: u32,
    dec_free: u32,
    /// The highest code the decoder reads at the current width.
    dec_max_code: u32,
    /// The code of the longest string matched so far, `None` before the
    /// first byte.
    ent: Option<u32>,
    /// No code has been written yet: a decoder defines no string for the
    /// first one.
    first_code: bool,
    /// Input bytes taken, all of them.
    in_count: u64,
    checkpoint: u64,
    best_ratio: u64,
    /// A code was written since the last byte was taken, and with it the
    /// chance of a ratio check, made before the next byte.
    after_output: bool,
    /// `(byte << 16) | prefix` of each table slot, or -1 for none.
    htab: Box<[i32]>,
    codetab: Box<[u16]>,
    bits: BitWriter,
}

impl Lzw {
    /// A new stream of codes at most `max_bits` wide, its header written
    /// to `out`. `max_bits` must be in `MIN_BITS..=MAX_BITS`.
    pub(crate) fn new(max_bits: u32, out: &mut Vec<u8>) -> Self {
        debug_assert!((u32::from(MIN_BITS)..=u32::from(MAX_BITS)).contains(&max_bits));
        out.extend_from_slice(&MAGIC);
        out.push(max_bits as u8 | BLOCK_MODE);
        Self {
            max_bits,
            max_max_code: 1 << max_bits,
            n_bits: INIT_BITS,
            free_ent: FIRST,
            dec_free: FIRST,
            dec_max_code: (1 << INIT_BITS) - 1,
            ent: None,
            first_code: true,
            in_count: 0,
            checkpoint: CHECK_GAP,
            best_ratio: 0,
            after_output: false,
            htab: vec![-1; HSIZE].into_boxed_slice(),
            codetab: vec![0; HSIZE].into_boxed_slice(),
            bits: BitWriter {
                total_bits: 24,
                ..BitWriter::default()
            },
        }
    }

    /// Compress `input`, appending complete bytes of output to `out`.
    pub(crate) fn update(&mut self, input: &[u8], out: &mut Vec<u8>) {
        for &c in input {
            let Some(ent) = self.ent else {
                self.ent = Some(u32::from(c));
                self.in_count += 1;
                continue;
            };
            if self.after_output {
                self.after_output = false;
                if self.free_ent >= self.max_max_code && self.in_count >= self.checkpoint {
                    self.check_ratio(out);
                }
            }
            self.in_count += 1;

            let key = (i32::from(c) << 16) | ent as i32;
            let mut slot = ((usize::from(c) << 8) ^ ent as usize) % HSIZE;
            if let Some(code) = self.lookup(key, &mut slot) {
                self.ent = Some(code);
                continue;
            }
            self.write_data_code(ent, out);
            if self.free_ent < self.max_max_code {
                self.codetab[slot] = self.free_ent as u16;
                self.htab[slot] = key;
                self.free_ent += 1;
            }
            self.ent = Some(u32::from(c));
            self.after_output = true;
        }
    }

    /// The code of the string `key` names, or `None` with `slot` left at the
    /// empty slot where it belongs. Open addressing with the secondary hash
    /// of compress(1) (after G. Knott).
    fn lookup(&self, key: i32, slot: &mut usize) -> Option<u32> {
        if self.htab[*slot] == key {
            return Some(u32::from(self.codetab[*slot]));
        }
        if self.htab[*slot] < 0 {
            return None;
        }
        let disp = HSIZE - *slot - 1;
        loop {
            *slot = if *slot >= disp {
                *slot - disp
            } else {
                *slot + HSIZE - disp
            };
            if self.htab[*slot] == key {
                return Some(u32::from(self.codetab[*slot]));
            }
            if self.htab[*slot] < 0 {
                return None;
            }
        }
    }

    /// With the table full, compare the ratio since the last check with the
    /// best so far, and start the table afresh with a CLEAR when it fell.
    fn check_ratio(&mut self, out: &mut Vec<u8>) {
        self.checkpoint = self.in_count + CHECK_GAP;
        let now = ratio(self.in_count, self.bits.total_bits >> 3);
        if now >= self.best_ratio {
            self.best_ratio = now;
            return;
        }
        self.best_ratio = 0;
        self.htab.fill(-1);
        self.write_code(CLEAR, out);
        self.bits.pad_group(self.n_bits, out);
        self.n_bits = INIT_BITS;
        self.dec_max_code = (1 << INIT_BITS) - 1;
        self.free_ent = FIRST;
        // A decoder sets its next string to CLEAR's code, and redefines it
        // with the code that follows.
        self.dec_free = CLEAR;
    }

    /// Write `code` at the width a decoder will read it at.
    fn write_code(&mut self, code: u32, out: &mut Vec<u8>) {
        if self.dec_free > self.dec_max_code {
            self.bits.pad_group(self.n_bits, out);
            self.n_bits += 1;
            self.dec_max_code = if self.n_bits == self.max_bits {
                self.max_max_code
            } else {
                (1 << self.n_bits) - 1
            };
        }
        self.bits.put(code, self.n_bits, out);
    }

    /// Write `code` for a string of the input, and count the string a
    /// decoder defines on reading it.
    fn write_data_code(&mut self, code: u32, out: &mut Vec<u8>) {
        self.write_code(code, out);
        if self.first_code {
            self.first_code = false;
        } else if self.dec_free < self.max_max_code {
            self.dec_free += 1;
        }
    }

    /// End the stream: the pending string's code, then the last byte.
    /// Calling it again adds nothing.
    pub(crate) fn finish(&mut self, out: &mut Vec<u8>) {
        if let Some(ent) = self.ent.take() {
            self.write_data_code(ent, out);
        }
        self.bits.finish(out);
    }

    /// The width of the next code; for tests.
    #[cfg(test)]
    pub(crate) fn n_bits(&self) -> u32 {
        self.n_bits
    }
}

/// Compresses what is written to it into the .Z format, and writes that to
/// an inner writer.
///
/// The header is written with the first output, at the latest by
/// [`finish`](Encoder::finish), so an encoder given no input still writes a
/// valid stream of three bytes, as compress(1) does.
///
/// LZW has no way to end a code early, so [`flush`](Write::flush) writes
/// out only the complete bytes compressed so far; the stream is complete
/// only once [`finish`](Encoder::finish) or
/// [`try_finish`](Encoder::try_finish) has returned `Ok`. An encoder
/// dropped before either was called finishes the stream on a best-effort
/// basis, ignoring errors; one dropped after a failed finish, or while the
/// thread panics, writes nothing more.
///
/// ```
/// use std::io::Write;
/// use unix_lzw::Encoder;
///
/// let mut encoder = Encoder::new(Vec::new());
/// encoder.write_all(b"TOBEORNOTTOBEORTOBEORNOT")?;
/// let z = encoder.finish()?;
/// assert_eq!(&z[..2], &unix_lzw::MAGIC);
/// # Ok::<(), std::io::Error>(())
/// ```
#[derive(Debug)]
pub struct Encoder<W: Write> {
    /// `None` once [`finish`](Encoder::finish) has returned it.
    inner: Option<W>,
    lzw: Lzw,
    /// Compressed bytes not yet written to `inner`.
    pending: Vec<u8>,
    /// The last code is in `pending`: no more input, and nothing for
    /// `Drop` to do.
    ended: bool,
}

impl<W: Write> Encoder<W> {
    /// An encoder writing codes of up to 16 bits, the format's limit and
    /// compress(1)'s default.
    pub fn new(inner: W) -> Self {
        Self::build(inner, u32::from(MAX_BITS))
    }

    /// An encoder writing codes of up to `max_bits` bits, as `compress -b`.
    ///
    /// Fewer bits use less memory to decompress and compress less well.
    ///
    /// # Errors
    ///
    /// [`io::ErrorKind::InvalidInput`] unless `max_bits` is in
    /// [`MIN_BITS`]`..=`[`MAX_BITS`].
    pub fn with_max_bits(inner: W, max_bits: u8) -> io::Result<Self> {
        if !(MIN_BITS..=MAX_BITS).contains(&max_bits) {
            return Err(io::Error::new(
                io::ErrorKind::InvalidInput,
                format!("LZW code width {max_bits} is outside {MIN_BITS}..={MAX_BITS}"),
            ));
        }
        Ok(Self::build(inner, u32::from(max_bits)))
    }

    fn build(inner: W, max_bits: u32) -> Self {
        let mut pending = Vec::new();
        let lzw = Lzw::new(max_bits, &mut pending);
        Self {
            inner: Some(inner),
            lzw,
            pending,
            ended: false,
        }
    }

    /// The inner writer.
    pub fn get_ref(&self) -> &W {
        self.inner
            .as_ref()
            .expect("an encoder holds its writer until finished")
    }

    /// The inner writer. Writing to it directly corrupts the stream.
    pub fn get_mut(&mut self) -> &mut W {
        self.inner
            .as_mut()
            .expect("an encoder holds its writer until finished")
    }

    /// Complete the stream, write all of it to the inner writer, flush that,
    /// and return it.
    ///
    /// # Errors
    ///
    /// Any error the inner writer returns. The stream is then incomplete,
    /// and the writer is dropped with the encoder; to retry, use
    /// [`try_finish`](Encoder::try_finish).
    pub fn finish(mut self) -> io::Result<W> {
        self.try_finish()?;
        Ok(self
            .inner
            .take()
            .expect("an encoder holds its writer until finished"))
    }

    /// Complete the stream, write all of it to the inner writer, and flush
    /// that, keeping the encoder. After this has been called the encoder
    /// takes no more input; calling it again writes what is left, so it
    /// can be retried after an error such as
    /// [`WouldBlock`](io::ErrorKind::WouldBlock).
    ///
    /// # Errors
    ///
    /// Any error the inner writer returns.
    pub fn try_finish(&mut self) -> io::Result<()> {
        self.lzw.finish(&mut self.pending);
        self.ended = true;
        self.write_pending()?;
        self.get_mut().flush()
    }

    /// Write out what `pending` holds; what could not be written stays.
    fn write_pending(&mut self) -> io::Result<()> {
        let inner = self
            .inner
            .as_mut()
            .expect("an encoder holds its writer until finished");
        let mut written = 0;
        let result = loop {
            if written == self.pending.len() {
                break Ok(());
            }
            match inner.write(&self.pending[written..]) {
                Ok(0) => break Err(io::ErrorKind::WriteZero.into()),
                Ok(n) => written += n,
                Err(e) if e.kind() == io::ErrorKind::Interrupted => {}
                Err(e) => break Err(e),
            }
        };
        self.pending.drain(..written);
        result
    }
}

impl<W: Write> Write for Encoder<W> {
    /// Compress up to 64 KiB of `buf`, after writing out what earlier calls
    /// compressed. An error from the inner writer leaves `buf` untaken.
    /// After [`try_finish`](Encoder::try_finish) this fails with
    /// [`InvalidInput`](io::ErrorKind::InvalidInput).
    fn write(&mut self, buf: &[u8]) -> io::Result<usize> {
        if self.ended {
            return Err(io::Error::new(
                io::ErrorKind::InvalidInput,
                "the .Z stream is already finished",
            ));
        }
        self.write_pending()?;
        let taken = buf.len().min(WRITE_CHUNK);
        self.lzw.update(&buf[..taken], &mut self.pending);
        Ok(taken)
    }

    /// Write out the complete bytes compressed so far, and flush the inner
    /// writer. The stream stays open: see [`Encoder`].
    fn flush(&mut self) -> io::Result<()> {
        self.write_pending()?;
        self.get_mut().flush()
    }
}

impl<W: Write> Drop for Encoder<W> {
    fn drop(&mut self) {
        if self.inner.is_some() && !self.ended && !std::thread::panicking() {
            let _ = self.try_finish();
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn bits_of(put: &[(u32, u32)]) -> Vec<u8> {
        let mut w = BitWriter::default();
        let mut out = Vec::new();
        for &(value, n) in put {
            w.put(value, n, &mut out);
        }
        w.finish(&mut out);
        out
    }

    #[test]
    fn codes_are_packed_least_significant_bit_first() {
        // 0x101 in 9 bits, then 0x0ff: 1_0000_0001, then 0_1111_1111.
        assert_eq!(bits_of(&[(0x101, 9), (0x0ff, 9)]), [0x01, 0xff, 0x01]);
        assert_eq!(bits_of(&[(0x61, 9)]), [0x61, 0x00]);
        assert_eq!(bits_of(&[]), [] as [u8; 0]);
    }

    #[test]
    fn padding_fills_the_group_of_n_bits_bytes() {
        let mut w = BitWriter::default();
        let mut out = Vec::new();
        w.put(1, 9, &mut out);
        w.pad_group(9, &mut out);
        assert_eq!(out.len(), 9, "one 9-bit code pads to a 9-byte group");
        assert_eq!(out[0], 1);
        assert!(out[1..].iter().all(|&b| b == 0));

        // At a boundary there is nothing to pad.
        for _ in 0..8 {
            w.put(0x1ff, 9, &mut out);
        }
        assert_eq!(out.len(), 18);
        w.pad_group(9, &mut out);
        assert_eq!(out.len(), 18);
        // And a fresh region pads relative to its own start.
        w.put(3, 10, &mut out);
        w.pad_group(10, &mut out);
        assert_eq!(out.len(), 28);
    }

    #[test]
    fn ratio_has_eight_fractional_bits_and_does_not_overflow() {
        assert_eq!(ratio(1000, 500), 512);
        assert_eq!(ratio(0, 7), 0);
        // Past 2^23 input bytes the shift moves to the divisor.
        assert_eq!(ratio(0x0100_0000, 0x0080_0000), 0x0100_0000 / 0x8000);
        assert_eq!(ratio(0x0100_0000, 0xff), 0x7fff_ffff);
    }

    fn compress_all(input: &[u8], max_bits: u32) -> Vec<u8> {
        let mut out = Vec::new();
        let mut lzw = Lzw::new(max_bits, &mut out);
        lzw.update(input, &mut out);
        lzw.finish(&mut out);
        out
    }

    #[test]
    fn the_header_names_the_width_and_block_mode() {
        assert_eq!(compress_all(b"", 16), [0x1f, 0x9d, 0x90]);
        assert_eq!(compress_all(b"", 12), [0x1f, 0x9d, 0x8c]);
        assert_eq!(compress_all(b"", 9), [0x1f, 0x9d, 0x89]);
    }

    #[test]
    fn short_inputs_are_their_literal_codes() {
        assert_eq!(compress_all(b"a", 16), [0x1f, 0x9d, 0x90, 0x61, 0x00]);
        // "ab": codes 0x61 and 0x62, 9 bits each.
        assert_eq!(
            compress_all(b"ab", 16),
            [0x1f, 0x9d, 0x90, 0x61, 0xc4, 0x00]
        );
        // "aaa": 'a', then the string "aa" defined by the first code (257).
        assert_eq!(
            compress_all(b"aaa", 16),
            [0x1f, 0x9d, 0x90, 0x61, 0x02, 0x02]
        );
    }

    #[test]
    fn the_width_grows_when_a_decoder_will_need_it() {
        // Distinct pairs define a new string with each code: 256 new strings
        // fill the 9-bit codes, and the decoder then reads 10 bits.
        let mut out = Vec::new();
        let mut lzw = Lzw::new(16, &mut out);
        let input: Vec<u8> = (0..=255u8).flat_map(|a| [a, a.wrapping_mul(7)]).collect();
        lzw.update(&input, &mut out);
        assert!(lzw.n_bits() > INIT_BITS, "{}", lzw.n_bits());
    }

    #[test]
    fn a_nine_bit_stream_stops_defining_strings_at_511() {
        let mut out = Vec::new();
        let mut lzw = Lzw::new(9, &mut out);
        let input: Vec<u8> = (0..4000u32).map(|i| (i * 31 % 251) as u8).collect();
        lzw.update(&input, &mut out);
        assert_eq!(lzw.free_ent, 512);
        // The decoder's table is full and reads 10-bit codes from here.
        assert_eq!(lzw.n_bits(), 10);
    }

    #[test]
    fn with_max_bits_rejects_widths_outside_the_format() {
        for bits in [0, 8, 17, 255] {
            let err = Encoder::with_max_bits(Vec::new(), bits).unwrap_err();
            assert_eq!(err.kind(), io::ErrorKind::InvalidInput, "{bits}");
        }
        for bits in MIN_BITS..=MAX_BITS {
            assert!(Encoder::with_max_bits(Vec::new(), bits).is_ok(), "{bits}");
        }
    }

    /// A writer that refuses everything.
    struct Broken;

    impl Write for Broken {
        fn write(&mut self, _: &[u8]) -> io::Result<usize> {
            Err(io::Error::other("broken"))
        }
        fn flush(&mut self) -> io::Result<()> {
            Ok(())
        }
    }

    #[test]
    fn a_failed_inner_write_takes_none_of_the_input() {
        let mut encoder = Encoder::new(Broken);
        // The header is pending, so the first write tries to write it.
        assert_eq!(encoder.write(b"abc").unwrap_err().to_string(), "broken");
        assert!(encoder.finish().is_err());
    }

    /// A writer that takes one byte at a time, and is interrupted between.
    #[derive(Default)]
    struct Trickle {
        data: Vec<u8>,
        interrupt: bool,
    }

    impl Write for Trickle {
        fn write(&mut self, buf: &[u8]) -> io::Result<usize> {
            self.interrupt = !self.interrupt;
            if self.interrupt {
                return Err(io::ErrorKind::Interrupted.into());
            }
            self.data.push(buf[0]);
            Ok(1)
        }
        fn flush(&mut self) -> io::Result<()> {
            Ok(())
        }
    }

    #[test]
    fn short_and_interrupted_inner_writes_lose_nothing() {
        let input: Vec<u8> = (0..50_000u32).map(|i| (i % 97) as u8).collect();
        let mut encoder = Encoder::new(Trickle::default());
        encoder.write_all(&input).unwrap();
        let trickled = encoder.finish().unwrap().data;
        assert_eq!(trickled, compress_all(&input, 16));
    }

    #[test]
    fn dropping_an_encoder_finishes_the_stream() {
        let mut sink = Vec::new();
        {
            let mut encoder = Encoder::new(&mut sink);
            encoder.write_all(b"ab").unwrap();
        }
        assert_eq!(sink, compress_all(b"ab", 16));
    }

    /// Fails its first `refusals` writes with `WouldBlock`, then takes all.
    struct Busy {
        refusals: usize,
        out: Vec<u8>,
    }

    impl Write for Busy {
        fn write(&mut self, buf: &[u8]) -> io::Result<usize> {
            if self.refusals > 0 {
                self.refusals -= 1;
                return Err(io::ErrorKind::WouldBlock.into());
            }
            self.out.extend_from_slice(buf);
            Ok(buf.len())
        }

        fn flush(&mut self) -> io::Result<()> {
            Ok(())
        }
    }

    #[test]
    fn try_finish_can_be_retried() {
        let data = b"the end of the stream, the end of the stream";
        let mut encoder = Encoder::new(Busy {
            refusals: 0,
            out: Vec::new(),
        });
        encoder.write_all(data).unwrap();
        encoder.get_mut().refusals = 2;
        for _ in 0..2 {
            let err = encoder.try_finish().unwrap_err();
            assert_eq!(err.kind(), io::ErrorKind::WouldBlock);
        }
        encoder.try_finish().unwrap();
        encoder.try_finish().unwrap();
        assert_eq!(encoder.finish().unwrap().out, compress_all(data, 16));
    }

    #[test]
    fn a_finished_stream_takes_no_more_input() {
        let mut encoder = Encoder::new(Vec::new());
        encoder.write_all(b"abc").unwrap();
        encoder.try_finish().unwrap();
        let err = encoder.write(b"d").unwrap_err();
        assert_eq!(err.kind(), io::ErrorKind::InvalidInput);
        assert_eq!(encoder.finish().unwrap(), compress_all(b"abc", 16));
    }

    /// Counts its writes, all of which fail.
    struct CountedFailure<'a>(&'a std::cell::Cell<usize>);

    impl Write for CountedFailure<'_> {
        fn write(&mut self, _: &[u8]) -> io::Result<usize> {
            self.0.set(self.0.get() + 1);
            Err(io::ErrorKind::BrokenPipe.into())
        }

        fn flush(&mut self) -> io::Result<()> {
            Ok(())
        }
    }

    #[test]
    fn drop_does_not_write_after_a_failed_finish() {
        let writes = std::cell::Cell::new(0);
        let encoder = Encoder::new(CountedFailure(&writes));
        assert!(encoder.finish().is_err());
        assert_eq!(writes.get(), 1, "only finish wrote");
    }
}
