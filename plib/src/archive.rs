//
// Copyright (c) 2024-2026 Jeff Garzik
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//

//! System V (`ar`) archive helpers shared by `ar`, `strip`, and `nm`.
//!
//! POSIX (RATIONALE 84538-84542) does not mandate a particular `ar` archive
//! format, but in practice the System V layout — magic `"!<arch>\n"`, 60-byte
//! ASCII member headers, optional `"/"` symbol-table member, optional `"//"`
//! long-name string-table member — is the lingua franca on Linux/Unix.
//!
//! This module owns the byte layout of an archive, so that `ar` (which
//! builds archives) and `strip` (which rewrites them after changing members)
//! emit identical output: [`write_archive`] takes the members in order and
//! writes the whole file -- the `"/"` symbol table, the `"//"` name table,
//! each member's header, data and alignment pad.
//!
//! Reading symbol names from object-file member payloads requires an
//! object-file parser; callers do that with whatever parser they already
//! use (the `object` crate is the typical choice in this repo) and pass
//! the names here in each [`Member`].

use std::io::{self, Write};

/// The fixed size of a System V archive member header in bytes.
pub const MEMBER_HEADER_SIZE: u64 = 60;

/// System V archive magic: `"!<arch>\n"`.
pub const MAGIC: &[u8; 8] = b"!<arch>\n";

/// The 2-byte terminator that follows every member header: `` "`\n" ``.
pub const TERMINATOR: &[u8; 2] = b"`\n";

/// One member of an archive to be written by [`write_archive`].
#[derive(Debug, Clone, Copy)]
pub struct Member<'a> {
    /// The member's name: a file name, as bytes.
    pub name: &'a [u8],
    /// Last modification time, in seconds since the Epoch.
    pub mtime: u64,
    /// Owner user ID.
    pub uid: u64,
    /// Owner group ID.
    pub gid: u64,
    /// File mode, as `st_mode` has it.
    pub mode: u64,
    /// The member's contents. Its length is the size the header records.
    pub data: &'a [u8],
    /// The names the archive's symbol table lists for this member, in the
    /// order they are to appear there.
    pub symbols: &'a [String],
}

/// What the `"/"` symbol table needs to know of a member: its size, which
/// places the members after it, and its symbol names.
#[derive(Debug, Clone, Copy)]
struct MemberInfo<'a> {
    /// Payload size in bytes (the file size as written into the archive,
    /// *before* any odd-byte newline padding).
    size: u64,
    /// Symbol names exported by this member. Order is preserved in the
    /// emitted symbol-table member.
    symbols: &'a [String],
}

impl MemberInfo<'_> {
    /// Number of bytes the member's symbol names contribute to the
    /// symbol-table string region (each name plus a NUL terminator).
    fn symbol_bytes(&self) -> u64 {
        self.symbols.iter().map(|s| s.len() as u64 + 1).sum()
    }
}

/// Write a whole archive: the magic, the `"/"` symbol table, the `"//"`
/// long-name table when a name needs it, then each of `members` in order
/// with its header, its data and the newline that keeps the next header on
/// an even offset.
///
/// The pad byte follows the data and is not counted in the header's size
/// field: a reader that counted it would hand the newline back as part of
/// the member.
pub fn write_archive<W: Write>(w: &mut W, members: &[Member<'_>]) -> io::Result<()> {
    w.write_all(MAGIC)?;

    let mut names = NameTable::new();
    for member in members {
        names.push(member.name);
    }
    let infos: Vec<MemberInfo<'_>> = members
        .iter()
        .map(|m| MemberInfo {
            size: m.data.len() as u64,
            symbols: m.symbols,
        })
        .collect();

    // The offsets the symbol table records must allow for the "//" member
    // sitting between it and the first file member.
    write_sysv_symtab(w, &infos, names.member_bytes())?;
    names.write(w)?;
    for (i, member) in members.iter().enumerate() {
        write_member_header(w, &format_name_field(member.name, names.offset(i))?, member)?;
        w.write_all(member.data)?;
        if !member.data.len().is_multiple_of(2) {
            w.write_all(b"\n")?;
        }
    }
    Ok(())
}

/// The first user or group ID too wide for the header's six-character field.
const ID_FIELD_LIMIT: u64 = 1_000_000;

/// Write the 60-byte header of `member`, whose name field is `name_field`:
/// the name, then the modification time, user ID and group ID in decimal,
/// the mode in octal and the size in decimal, each left-justified in its
/// field and padded with spaces, then the two-byte terminator.
///
/// A user or group ID of seven digits or more does not fit its field and is
/// written modulo [`ID_FIELD_LIMIT`], as llvm-ar writes it. Nothing reads
/// the IDs back but `ar -tv`, and the alternative is to refuse every file
/// such a user owns -- on a host whose IDs come from a directory service,
/// all of them. The size has no such reduction: a member too large for its
/// field is an error.
fn write_member_header<W: Write>(
    w: &mut W,
    name_field: &[u8; 16],
    member: &Member<'_>,
) -> io::Result<()> {
    w.write_all(name_field)?;
    w.write_all(&pad_metadata_field::<12>(&member.mtime.to_string())?)?;
    w.write_all(&pad_metadata_field::<6>(
        &(member.uid % ID_FIELD_LIMIT).to_string(),
    )?)?;
    w.write_all(&pad_metadata_field::<6>(
        &(member.gid % ID_FIELD_LIMIT).to_string(),
    )?)?;
    w.write_all(&pad_metadata_field::<8>(&format!("{:o}", member.mode))?)?;
    w.write_all(&pad_metadata_field::<10>(&member.data.len().to_string())?)?;
    w.write_all(TERMINATOR)
}

/// Pad an ASCII metadata field with trailing spaces to fixed width `N`.
/// Returns an error if `s` is longer than `N`.
fn pad_metadata_field<const N: usize>(s: &str) -> io::Result<[u8; N]> {
    if s.len() > N {
        return Err(io::Error::new(
            io::ErrorKind::InvalidInput,
            format!(
                "archive metadata field too long: {} bytes, max {}",
                s.len(),
                N
            ),
        ));
    }
    let mut buf = [b' '; N];
    buf[..s.len()].copy_from_slice(s.as_bytes());
    Ok(buf)
}

/// Longest member name that fits inline in the 16-byte header name field.
/// The System V layout stores short names as `"<name>/"`, so one byte of the
/// field is spent on the terminator.
const MAX_INLINE_NAME: usize = 15;

/// Builder for the System V `"//"` long-name string-table member.
///
/// Member names longer than [`MAX_INLINE_NAME`] cannot fit the 16-byte header
/// field. System V stores them in a dedicated `"//"` member as `"<name>/\n"`
/// records, and the owning member's name field then carries `"/<offset>"`.
///
/// Push every member name in archive order, then use [`NameTable::offset`]
/// when writing each member header.
#[derive(Debug, Default, Clone)]
struct NameTable {
    table: Vec<u8>,
    offsets: Vec<Option<usize>>,
}

impl NameTable {
    /// Create an empty table.
    fn new() -> Self {
        Self::default()
    }

    /// Record the next member's name, in archive order.
    fn push(&mut self, name: &[u8]) {
        if name.len() > MAX_INLINE_NAME {
            self.offsets.push(Some(self.table.len()));
            self.table.extend_from_slice(name);
            self.table.extend_from_slice(b"/\n");
        } else {
            self.offsets.push(None);
        }
    }

    /// Offset into the `"//"` member for the `i`-th pushed name, or `None`
    /// when the name is short enough to be stored inline.
    fn offset(&self, i: usize) -> Option<usize> {
        self.offsets.get(i).copied().flatten()
    }

    /// True when no pushed name required the string table.
    #[cfg(test)]
    fn is_empty(&self) -> bool {
        self.table.is_empty()
    }

    /// Bytes the `"//"` member occupies in the archive, header and alignment
    /// pad included; 0 when the table is empty and no member is emitted.
    ///
    /// Pass this as `prefix_bytes` to [`write_sysv_symtab`] so symbol-table
    /// offsets account for the `"//"` member sitting between the `"/"` member
    /// and the first file member.
    fn member_bytes(&self) -> u64 {
        if self.table.is_empty() {
            0
        } else {
            MEMBER_HEADER_SIZE + self.table.len() as u64 + (self.table.len() % 2) as u64
        }
    }

    /// Write the `"//"` member. Writes nothing when the table is empty.
    fn write<W: Write>(&self, w: &mut W) -> io::Result<()> {
        if self.table.is_empty() {
            return Ok(());
        }
        w.write_all(&pad_metadata_field::<16>("//")?)?;
        w.write_all(&pad_metadata_field::<12>("")?)?; // date
        w.write_all(&pad_metadata_field::<6>("")?)?; // uid
        w.write_all(&pad_metadata_field::<6>("")?)?; // gid
        w.write_all(&pad_metadata_field::<8>("")?)?; // mode
        w.write_all(&pad_metadata_field::<10>(&self.table.len().to_string())?)?;
        w.write_all(TERMINATOR)?;
        w.write_all(&self.table)?;
        if !self.table.len().is_multiple_of(2) {
            w.write_all(b"\n")?;
        }
        Ok(())
    }
}

/// Build the 16-byte header name field for a member.
///
/// `long_name_offset` comes from [`NameTable::offset`]: `None` stores the name
/// inline as `"<name>/"`, `Some(off)` stores the reference `"/<off>"`.
fn format_name_field(name: &[u8], long_name_offset: Option<usize>) -> io::Result<[u8; 16]> {
    let mut field = [b' '; 16];
    match long_name_offset {
        Some(offset) => {
            let encoded = format!("/{}", offset);
            if encoded.len() > field.len() {
                return Err(io::Error::new(
                    io::ErrorKind::InvalidInput,
                    format!("archive name-table offset too large: {}", offset),
                ));
            }
            field[..encoded.len()].copy_from_slice(encoded.as_bytes());
        }
        None => {
            if name.len() > MAX_INLINE_NAME {
                return Err(io::Error::new(
                    io::ErrorKind::InvalidInput,
                    format!(
                        "archive member name too long for an inline header field: {} bytes, max {}",
                        name.len(),
                        MAX_INLINE_NAME
                    ),
                ));
            }
            field[..name.len()].copy_from_slice(name);
            field[name.len()] = b'/';
        }
    }
    Ok(field)
}

/// Write a System V `"/"` archive symbol-table member to `w`.
///
/// The caller is responsible for emitting the archive magic before this
/// call and the file-member contents after it. The byte layout is:
///
/// 1. Member header (60 bytes ASCII): name `"/"` padded to 16, mtime 0,
///    uid 0, gid 0, mode 0, size = N. Trailer `"`\n"`.
/// 2. 4 bytes big-endian: total number of symbols.
/// 3. For each symbol: 4 bytes big-endian member offset (absolute, from the
///    archive magic).
/// 4. For each symbol: NUL-terminated name.
/// 5. Optional NUL pad to keep total payload 2-byte aligned.
///
/// Member offsets assume the symbol-table member comes immediately after the
/// archive magic, followed by `members` in order. `prefix_bytes` accounts for
/// any bytes between this member and the first file member — e.g. a `"//"`
/// long-name string-table member — shifting the offsets so they stay correct;
/// pass 0 when there is no such prefix.
fn write_sysv_symtab<W: Write>(
    w: &mut W,
    members: &[MemberInfo<'_>],
    prefix_bytes: u64,
) -> io::Result<()> {
    let symbol_count: u64 = members.iter().map(|m| m.symbols.len() as u64).sum();
    let symbol_bytes: u64 = members.iter().map(|m| m.symbol_bytes()).sum();

    let mut table_size = (4 + symbol_count * 4 + symbol_bytes) as u32;
    // 2-byte alignment for the member payload.
    if !table_size.is_multiple_of(2) {
        table_size += 1;
    }

    let mut offsets = Vec::with_capacity(symbol_count as usize * 4);
    let mut name_blob = Vec::with_capacity(symbol_bytes as usize);
    // Offsets are computed in u64 and narrowed to the table's 32-bit field per
    // symbol; an archive large enough to overflow u32 (>4 GiB) cannot be
    // represented by a SysV symbol table, so error rather than truncate.
    let mut next_member_offset =
        MAGIC.len() as u64 + MEMBER_HEADER_SIZE + table_size as u64 + prefix_bytes;

    for member in members {
        for symbol in member.symbols {
            let off: u32 = next_member_offset.try_into().map_err(|_| {
                io::Error::new(
                    io::ErrorKind::InvalidInput,
                    "archive too large for 32-bit SysV symbol-table offsets",
                )
            })?;
            offsets.extend_from_slice(&off.to_be_bytes());
            name_blob.extend(symbol.as_bytes());
            name_blob.push(0);
        }
        // System V archives pad each member payload to a 2-byte boundary
        // (typically with `\n`). The pad byte sits AFTER `member.size` and
        // BEFORE the next member's header, so the offset of the next
        // member's header advances by the unpadded payload plus the pad
        // byte (if the payload size is odd).
        let padded = member.size + (member.size % 2);
        next_member_offset += MEMBER_HEADER_SIZE + padded;
    }

    let mut payload = Vec::with_capacity(table_size as usize);
    payload.extend(&(symbol_count as u32).to_be_bytes());
    payload.extend(&offsets);
    payload.extend(&name_blob);
    if payload.len() % 2 != 0 {
        payload.push(0);
    }

    // Member header for the "/" member.
    w.write_all(&pad_metadata_field::<16>("/")?)?;
    w.write_all(&pad_metadata_field::<12>("0")?)?;
    w.write_all(&pad_metadata_field::<6>("0")?)?;
    w.write_all(&pad_metadata_field::<6>("0")?)?;
    w.write_all(&pad_metadata_field::<8>("0")?)?;
    w.write_all(&pad_metadata_field::<10>(&table_size.to_string())?)?;
    w.write_all(TERMINATOR)?;
    w.write_all(&payload)?;

    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn name_table_empty_when_all_names_short() {
        let mut t = NameTable::new();
        t.push(b"short.o");
        t.push(b"exactly15chars_"); // 15 bytes: still inline
        assert!(t.is_empty());
        assert_eq!(t.member_bytes(), 0);
        assert_eq!(t.offset(0), None);
        assert_eq!(t.offset(1), None);
        let mut out = Vec::new();
        t.write(&mut out).unwrap();
        assert!(out.is_empty(), "no // member when every name fits inline");
    }

    #[test]
    fn name_table_records_long_names() {
        let mut t = NameTable::new();
        t.push(b"short.o");
        t.push(b"a_sixteen_byte_x"); // 16 bytes: one over the inline limit
        t.push(b"another_long_member_name.o");
        assert_eq!(t.offset(0), None);
        assert_eq!(t.offset(1), Some(0));
        // "a_sixteen_byte_x/\n" is 18 bytes.
        assert_eq!(t.offset(2), Some(18));

        let mut out = Vec::new();
        t.write(&mut out).unwrap();
        assert_eq!(&out[..2], b"//");
        assert_eq!(out.len() as u64, t.member_bytes());
        assert_eq!(out.len() % 2, 0, "// member must be 2-byte aligned");
        let payload = &out[MEMBER_HEADER_SIZE as usize..];
        assert!(payload.starts_with(b"a_sixteen_byte_x/\n"));
    }

    #[test]
    fn name_field_inline_and_referenced() {
        assert_eq!(
            &format_name_field(b"lib.o", None).unwrap(),
            b"lib.o/          "
        );
        assert_eq!(
            &format_name_field(b"ignored", Some(18)).unwrap(),
            b"/18             "
        );
    }

    #[test]
    fn name_field_rejects_overlong_inline_name() {
        // 16 bytes leaves no room for the "/" terminator.
        assert!(format_name_field(b"a_sixteen_byte_x", None).is_err());
    }

    #[test]
    fn pad_field_short() {
        assert_eq!(&pad_metadata_field::<4>("hi").unwrap(), b"hi  ");
    }

    #[test]
    fn pad_field_exact() {
        assert_eq!(&pad_metadata_field::<2>("hi").unwrap(), b"hi");
    }

    #[test]
    fn pad_field_too_long() {
        assert!(pad_metadata_field::<2>("toolong").is_err());
    }

    #[test]
    fn empty_archive_symbol_table_minimal() {
        let mut out = Vec::new();
        write_sysv_symtab(&mut out, &[], 0).unwrap();
        // Header is 60 bytes; payload is 4 bytes (count = 0).
        assert_eq!(out.len(), 60 + 4);
        // Count of symbols, big-endian.
        assert_eq!(&out[60..64], &[0, 0, 0, 0]);
        // Member name is "/" padded with spaces.
        assert!(out.starts_with(b"/               "));
        // Terminator at byte 58..60.
        assert_eq!(&out[58..60], b"`\n");
    }

    #[test]
    fn one_member_one_symbol() {
        let symbols = ["main".to_string()];
        let members = [MemberInfo {
            size: 100,
            symbols: &symbols,
        }];
        let mut out = Vec::new();
        write_sysv_symtab(&mut out, &members, 0).unwrap();
        // Payload: 4 (count) + 4 (offset) + 5 ("main\0") = 13, padded to 14.
        let payload_start = 60;
        let payload = &out[payload_start..];
        assert_eq!(&payload[0..4], &[0, 0, 0, 1]); // count
                                                   // Offset = MAGIC (8) + member header (60) + payload size (14) = 82.
        assert_eq!(u32::from_be_bytes(payload[4..8].try_into().unwrap()), 82);
        assert_eq!(&payload[8..12], b"main");
        assert_eq!(payload[12], 0); // NUL
        assert_eq!(payload.len(), 14); // padded
        assert_eq!(payload[13], 0); // pad byte
    }

    /// A whole archive, byte for byte: the symbol table, the name table,
    /// an odd-sized member with its pad, and a member whose name is in the
    /// name table.
    #[test]
    fn whole_archive_layout() {
        let symbols = ["sym".to_string()];
        let members = [
            Member {
                name: b"odd.txt",
                mtime: 1,
                uid: 2,
                gid: 3,
                mode: 0o100644,
                data: b"abc",
                symbols: &[],
            },
            Member {
                name: b"a_sixteen_byte_x",
                mtime: 4,
                uid: 5,
                gid: 6,
                mode: 0o100755,
                data: b"wxyz",
                symbols: &symbols,
            },
        ];
        let mut out = Vec::new();
        write_archive(&mut out, &members).unwrap();

        let mut want = Vec::new();
        want.extend(b"!<arch>\n");
        // "/": one symbol, in the second member, whose header is at
        // 8 + (60 + 12) + (60 + 18) + (60 + 3 + 1) = 222.
        want.extend(b"/               0           0     0     0       12        `\n");
        want.extend([0, 0, 0, 1, 0, 0, 0, 222]);
        want.extend(b"sym\0");
        want.extend(b"//                                              18        `\n");
        want.extend(b"a_sixteen_byte_x/\n");
        want.extend(b"odd.txt/        1           2     3     100644  3         `\n");
        want.extend(b"abc\n");
        want.extend(b"/0              4           5     6     100755  4         `\n");
        want.extend(b"wxyz");
        assert_eq!(
            String::from_utf8_lossy(&out),
            String::from_utf8_lossy(&want)
        );
        assert_eq!(out, want);
    }

    /// The header has six characters for a user or group ID. One that
    /// needs more is written modulo 1000000, as llvm-ar writes it; refusing
    /// it left `ar` unable to archive any file of a user whose ID has seven
    /// digits.
    #[test]
    fn wide_user_and_group_ids_are_reduced_to_the_field() {
        let member = Member {
            name: b"f",
            mtime: 0,
            uid: 1_234_567,
            gid: 2_000_000,
            mode: 0o100644,
            data: b"",
            symbols: &[],
        };
        let mut out = Vec::new();
        write_member_header(&mut out, &format_name_field(b"f", None).unwrap(), &member).unwrap();
        assert_eq!(
            String::from_utf8_lossy(&out),
            "f/              0           2345670     100644  0         `\n"
        );

        // An ID that fits is written as it is.
        let member = Member {
            uid: 999_999,
            gid: 1000,
            ..member
        };
        let mut out = Vec::new();
        write_member_header(&mut out, &format_name_field(b"f", None).unwrap(), &member).unwrap();
        assert_eq!(&out[28..40], b"9999991000  ");
    }

    #[test]
    fn member_info_symbol_bytes() {
        let symbols = ["a".to_string(), "bc".to_string()];
        let m = MemberInfo {
            size: 0,
            symbols: &symbols,
        };
        assert_eq!(m.symbol_bytes(), 2 + 3); // "a\0" + "bc\0"
    }

    #[test]
    fn odd_sized_member_pad_advances_next_offset() {
        // Two members, the first one odd-sized. The symbol-table offset
        // for the second member's symbol must include the 1-byte newline
        // pad between member 0's payload and member 1's header.
        let (m0, m1) = (["m0".to_string()], ["m1".to_string()]);
        let members = [
            MemberInfo {
                size: 7, // odd → +1 pad byte before member 1's header
                symbols: &m0,
            },
            MemberInfo {
                size: 10, // even
                symbols: &m1,
            },
        ];
        let mut out = Vec::new();
        write_sysv_symtab(&mut out, &members, 0).unwrap();
        let payload = &out[60..];
        // Count = 2.
        assert_eq!(&payload[0..4], &[0, 0, 0, 2]);
        // Payload: 4 (count) + 8 (2 * offset) + 6 ("m0\0m1\0") = 18; even, no pad.
        // table_size = 18.
        // Offset0 = MAGIC (8) + table_member_header (60) + table_size (18) = 86.
        // Member 0 lays out as: 60 header + 7 payload + 1 pad = 68 bytes.
        // Offset1 = 86 + 68 = 154.
        let off0 = u32::from_be_bytes(payload[4..8].try_into().unwrap());
        let off1 = u32::from_be_bytes(payload[8..12].try_into().unwrap());
        assert_eq!(off0, 86, "offset for first symbol wrong");
        assert_eq!(
            off1, 154,
            "offset for second symbol must account for member-0 pad"
        );
    }
}
