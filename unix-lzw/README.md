# unix-lzw

Read and write the `.Z` format of Unix `compress(1)`: a streaming LZW
encoder and decoder in safe Rust, with no dependencies beyond `std`.

```rust
use std::io::{self, Read, Write};

fn round_trip() -> io::Result<()> {
    let mut encoder = unix_lzw::Encoder::new(Vec::new());
    encoder.write_all(b"to be or not to be")?;
    let z = encoder.finish()?;

    let mut text = Vec::new();
    unix_lzw::Decoder::new(&z[..]).read_to_end(&mut text)?;
    assert_eq!(text, b"to be or not to be");
    Ok(())
}
```

- `Encoder<W: Write>` and `Decoder<R: Read>` stream, in constant memory
  (about 420 KiB and 260 KiB), in time linear in the input. Over a
  non-blocking writer, `Encoder::try_finish` can be retried until the
  stream is complete.
- `compress`, `compress_with_max_bits` and `decompress` work on slices.
- Code widths from 9 to 16 bits, as `compress -b`.

## Compatibility

- **Encoding** is byte for byte that of ncompress 5.0, the `compress` of
  Linux distributions and the BSDs, at every width from 10 to 16 bits.
- **At 9 bits** ncompress writes streams that no decoder reads back once the
  string table fills, its own included. This encoder writes what decoders
  read; ncompress, GNU gzip and this crate decode its 9-bit output
  exactly. (The gzip of FreeBSD and macOS reads no stream below 12 bits,
  from any encoder.)
- **Decoding** follows ncompress's decoder, streams without block mode
  (compress 2.0 and 3.0) included, and reports what it cannot decode as
  `io::ErrorKind::InvalidData`.

## What the format cannot do

`.Z` has no length, end marker or checksum. A truncated stream decodes to a
prefix of its data without error, and corruption is detected only when it
yields an impossible code. Verify integrity separately where it matters.

## How it is tested

- The encoder's output for a corpus of inputs, at every width, is pinned to
  ncompress's own output; where ncompress and gzip are installed the tests
  also run them live, in both directions.
- Truncated, bit-flipped and random streams must decode to a prefix or fail
  with `InvalidData`, never panic.
- Output does not depend on write or read sizes, short reads and writes, or
  `Interrupted` and `WouldBlock` errors from the inner stream, all of which
  can be retried.
- Outside the test suite, the codec was checked against 24 `.Z` files from
  public archives: X11R5, Linux 0.99, C News, BSD Net/2, and SunOS, Ultrix,
  Minix, OS-9 and AIX software from 1990 on, at 12, 13 and 16 bits. Every
  file that ncompress and gzip decode, this crate decodes to the same
  bytes; re-encoding gives ncompress's output for all 24, and the original
  file itself, byte for byte, for 9 of them.

## License and history

MIT. Part of [posixutils-rs](https://github.com/rustcoreutils/posixutils-rs),
whose `compress`, `uncompress` and `zcat` use it. The code began as a port of
FreeBSD's `zopen.c` and was rewritten to follow ncompress, which is in the
public domain.
