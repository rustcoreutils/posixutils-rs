//
// Copyright (c) 2024-2026 Jeff Garzik
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//

//! The layout of an `ar` archive, shared by `ar` and `strip`.
//!
//! POSIX (RATIONALE 84538-84542) does not mandate a particular `ar` archive
//! format. Two are written here, both beginning with the magic `"!<arch>\n"`
//! and holding each member behind a 60-byte ASCII header ([`Layout`]):
//!
//! - **System V**, the format of GNU and Linux: a `"/"` symbol-table member,
//!   a `"//"` member for names too long for the header, and members padded
//!   to an even offset.
//! - **Darwin**, the BSD format as macOS uses it: a `"__.SYMDEF"`
//!   symbol-table member, every name stored in front of its member's data,
//!   and everything aligned to eight bytes. Apple's linker reads no other.
//!
//! This module owns the byte layout, so that `ar` (which builds archives)
//! and `strip` (which rewrites them after changing members) emit identical
//! output: [`write_archive`] takes the members in order and writes the whole
//! file.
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
    /// order they are to appear there -- or `None` for a member that is not
    /// an object file. An object that exports nothing has `Some(&[])`: an
    /// archive has a symbol table when any member is an object. A name is
    /// bytes, as the object file has it.
    pub symbols: Option<&'a [Vec<u8>]>,
}

impl Member<'_> {
    /// The header fields of this member, recording `size` bytes.
    fn header(&self, size: u64) -> HeaderFields {
        HeaderFields {
            mtime: self.mtime,
            uid: self.uid,
            gid: self.gid,
            mode: self.mode,
            size,
        }
    }
}

/// Which of the two archive formats to write.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Layout {
    /// The System V format, which GNU and Linux use.
    SysV,
    /// The BSD format as macOS writes it, the only one Apple's linker
    /// accepts.
    ///
    /// A member is stored padded with newlines to a multiple of eight bytes,
    /// and the padding is part of the member: the linker steps from one
    /// member to the next by its recorded size, rounded, so the size has to
    /// include it. An object file is already such a multiple. A file that is
    /// not -- a text file, say -- comes back out of the archive with the
    /// newlines appended.
    Darwin,
}

/// What laying out a symbol table needs to know of a member: the sizes
/// that place the members after it, and its symbol names.
#[derive(Debug, Clone, Copy)]
struct MemberInfo<'a> {
    /// The member's name.
    name: &'a [u8],
    /// The length of the member's data, before any padding.
    size: u64,
    /// The member's symbol names, in the order the table lists them;
    /// `None` when it is not an object file.
    symbols: Option<&'a [Vec<u8>]>,
}

impl MemberInfo<'_> {
    /// The member's symbol names; none for a member that is not an object.
    fn symbol_names(&self) -> &[Vec<u8>] {
        self.symbols.unwrap_or_default()
    }
}

impl<'a> From<&Member<'a>> for MemberInfo<'a> {
    fn from(member: &Member<'a>) -> Self {
        MemberInfo {
            name: member.name,
            size: member.data.len() as u64,
            symbols: member.symbols,
        }
    }
}

/// The offset in the archive from which a member's header cannot be
/// recorded in the 32 bits a symbol table ordinarily gives it. An archive
/// with a member at or past it gets the table with 64-bit fields instead:
/// `"/SYM64/"` in the System V layout, `"__.SYMDEF_64"` in the Darwin one.
const WIDE_OFFSETS_FROM: u64 = 1 << 32;

/// Append `value` to `table` as one field of a symbol table: 8 bytes when
/// `wide` and 4 otherwise, big-endian in the System V layout and
/// little-endian in the Darwin one.
fn push_field(table: &mut Vec<u8>, value: u64, wide: bool, big_endian: bool) -> io::Result<()> {
    if wide {
        table.extend(if big_endian {
            value.to_be_bytes()
        } else {
            value.to_le_bytes()
        });
        return Ok(());
    }
    let value = u32::try_from(value).map_err(|_| {
        io::Error::new(
            io::ErrorKind::InvalidInput,
            "archive symbol table field does not fit in 32 bits",
        )
    })?;
    table.extend(if big_endian {
        value.to_be_bytes()
    } else {
        value.to_le_bytes()
    });
    Ok(())
}

/// Write a whole archive holding `members`, in order, in the format `layout`.
pub fn write_archive<W: Write>(
    w: &mut W,
    layout: Layout,
    members: &[Member<'_>],
) -> io::Result<()> {
    match layout {
        Layout::SysV => write_sysv(w, members),
        Layout::Darwin => write_darwin(w, members),
    }
}

/// Write a System V archive: the magic, the `"/"` symbol table, the `"//"`
/// long-name table when a name needs it, then each of `members` in order
/// with its header, its data and the newline that keeps the next header on
/// an even offset.
///
/// The symbol table is written when at least one member is an object file
/// (POSIX 84372-84373), even one that exports nothing, and not otherwise:
/// its count is binary, and an archive made of printable files is to be
/// printable itself (84369-84370).
///
/// The pad byte follows the data and is not counted in the header's size
/// field: a reader that counted it would hand the newline back as part of
/// the member.
fn write_sysv<W: Write>(w: &mut W, members: &[Member<'_>]) -> io::Result<()> {
    w.write_all(MAGIC)?;

    let mut names = NameTable::new();
    for member in members {
        names.push(member.name);
    }
    let infos: Vec<MemberInfo<'_>> = members.iter().map(MemberInfo::from).collect();

    // The offsets the symbol table records must allow for the "//" member
    // sitting between it and the first file member.
    if members.iter().any(|m| m.symbols.is_some()) {
        w.write_all(&sysv_symtab(
            &infos,
            names.member_bytes(),
            WIDE_OFFSETS_FROM,
        )?)?;
    }
    names.write(w)?;
    for (i, member) in members.iter().enumerate() {
        write_header(
            w,
            &format_name_field(member.name, names.offset(i))?,
            &member.header(member.data.len() as u64),
        )?;
        w.write_all(member.data)?;
        if !member.data.len().is_multiple_of(2) {
            w.write_all(b"\n")?;
        }
    }
    Ok(())
}

/// The name of the Darwin symbol-table member.
const DARWIN_SYMDEF: &[u8] = b"__.SYMDEF";

/// The newlines a Darwin member's data is padded with.
const DARWIN_DATA_PAD: &[u8; 8] = b"\n\n\n\n\n\n\n\n";

/// How many bytes bring `len` up to a multiple of eight.
fn pad_to_8(len: u64) -> u64 {
    (8 - len % 8) % 8
}

/// The length a Darwin member's name occupies in front of its data: the
/// name, then NUL bytes up to an eight-byte boundary. Every header starts
/// on such a boundary, so the padding depends on the name alone.
fn darwin_name_len(name: &[u8]) -> u64 {
    let len = name.len() as u64;
    len + pad_to_8(MEMBER_HEADER_SIZE + len)
}

/// The bytes of a Darwin member behind its header: the padded name, then
/// its `data_len` bytes of data padded to eight bytes. This is the size its
/// header records.
fn darwin_member_size(name: &[u8], data_len: u64) -> u64 {
    darwin_name_len(name) + data_len + pad_to_8(data_len)
}

/// Write the header of a Darwin member named `name` and then the name
/// itself, NUL-padded. The header's name field is `"#1/<n>"`, `n` being the
/// padded name's length, which `fields.size` must already include.
fn write_darwin_header<W: Write>(w: &mut W, name: &[u8], fields: &HeaderFields) -> io::Result<()> {
    let padded = darwin_name_len(name);
    write_header(
        w,
        &pad_metadata_field::<16>(&format!("#1/{padded}"))?,
        fields,
    )?;
    w.write_all(name)?;
    w.write_all(&[0u8; 8][..(padded - name.len() as u64) as usize])
}

/// Write a Darwin archive: the magic, the symbol table, then each of
/// `members` in order. See [`Layout::Darwin`].
fn write_darwin<W: Write>(w: &mut W, members: &[Member<'_>]) -> io::Result<()> {
    if members.iter().any(|m| m.name.contains(&0)) {
        // The name is read back up to its first NUL.
        return Err(io::Error::new(
            io::ErrorKind::InvalidInput,
            "archive member name contains a NUL byte",
        ));
    }
    let infos: Vec<MemberInfo<'_>> = members.iter().map(MemberInfo::from).collect();

    w.write_all(MAGIC)?;
    w.write_all(&darwin_symdef(&infos, WIDE_OFFSETS_FROM)?)?;
    for member in members {
        let size = darwin_member_size(member.name, member.data.len() as u64);
        write_darwin_header(w, member.name, &member.header(size))?;
        w.write_all(member.data)?;
        w.write_all(&DARWIN_DATA_PAD[..pad_to_8(member.data.len() as u64) as usize])?;
    }
    Ok(())
}

/// The Darwin symbol-table member for `members`, header and name included:
/// what follows the magic and precedes the first member.
///
/// It is always present, since the linker refuses an archive without one.
/// Its body is a sequence of little-endian fields: the byte length of the
/// entries; an entry per symbol, of the name's offset in the string table
/// and the offset in the file of the header of the member defining it; the
/// byte length of the string table; then the NUL-terminated names, and NUL
/// bytes to an eight-byte boundary. The bytes are those llvm-ar writes for
/// the same members.
///
/// The member is `"__.SYMDEF"` with 32-bit fields, unless that puts a
/// member's header at or past `wide_from`: then it is `"__.SYMDEF_64"`,
/// with 64-bit ones.
fn darwin_symdef(members: &[MemberInfo<'_>], wide_from: u64) -> io::Result<Vec<u8>> {
    // The string table, and for each symbol where its name is in it and
    // which member defines it.
    let mut strings: Vec<u8> = Vec::new();
    let mut entries: Vec<(u64, usize)> = Vec::new();
    for (index, member) in members.iter().enumerate() {
        for symbol in member.symbol_names() {
            entries.push((strings.len() as u64, index));
            strings.extend(symbol);
            strings.push(0);
        }
    }
    if strings.is_empty() && members.iter().any(|m| m.symbols.is_some()) {
        // Objects that export nothing: llvm-ar writes three NULs for the
        // string table rather than an empty one.
        strings.extend([0, 0, 0]);
    }

    // The member's name, the length of its body, and where each member's
    // header then falls, for fields of `width` bytes.
    let layout = |width: u64| {
        let name: &'static [u8] = if width == 8 {
            b"__.SYMDEF_64"
        } else {
            DARWIN_SYMDEF
        };
        let unpadded = width + 2 * width * entries.len() as u64 + width + strings.len() as u64;
        let body_len = unpadded + pad_to_8(unpadded);
        let mut offset = MAGIC.len() as u64 + MEMBER_HEADER_SIZE + darwin_name_len(name) + body_len;
        let headers: Vec<u64> = members
            .iter()
            .map(|member| {
                let at = offset;
                offset += MEMBER_HEADER_SIZE + darwin_member_size(member.name, member.size);
                at
            })
            .collect();
        (name, body_len, headers)
    };
    let (mut name, mut body_len, mut headers) = layout(4);
    let wide = headers.last().is_some_and(|&last| last >= wide_from);
    if wide {
        (name, body_len, headers) = layout(8);
    }

    let mut out = Vec::new();
    let symdef = HeaderFields {
        mtime: 0,
        uid: 0,
        gid: 0,
        mode: 0,
        size: darwin_name_len(name) + body_len,
    };
    write_darwin_header(&mut out, name, &symdef)?;
    let body_at = out.len();
    let entry_len = if wide { 16 } else { 8 };
    push_field(&mut out, entry_len * entries.len() as u64, wide, false)?;
    for (string_offset, index) in entries {
        push_field(&mut out, string_offset, wide, false)?;
        push_field(&mut out, headers[index], wide, false)?;
    }
    push_field(&mut out, strings.len() as u64, wide, false)?;
    out.extend(&strings);
    out.resize(body_at + body_len as usize, 0);
    Ok(out)
}

/// The fields of a member header that follow its name.
#[derive(Debug, Clone, Copy)]
struct HeaderFields {
    /// Last modification time, in seconds since the Epoch.
    mtime: u64,
    /// Owner user ID.
    uid: u64,
    /// Owner group ID.
    gid: u64,
    /// File mode, as `st_mode` has it.
    mode: u64,
    /// The number of bytes that follow the header and belong to the member.
    size: u64,
}

/// The first user or group ID too wide for the header's six-character field.
const ID_FIELD_LIMIT: u64 = 1_000_000;

/// Write a 60-byte member header whose name field is `name_field`: the
/// name, then the modification time, user ID and group ID in decimal, the
/// mode in octal and the size in decimal, each left-justified in its field
/// and padded with spaces, then the two-byte terminator.
///
/// A user or group ID of seven digits or more does not fit its field and is
/// written modulo [`ID_FIELD_LIMIT`], as llvm-ar writes it. Nothing reads
/// the IDs back but `ar -tv`, and the alternative is to refuse every file
/// such a user owns -- on a host whose IDs come from a directory service,
/// all of them. The size has no such reduction: a member too large for its
/// field is an error.
fn write_header<W: Write>(
    w: &mut W,
    name_field: &[u8; 16],
    fields: &HeaderFields,
) -> io::Result<()> {
    w.write_all(name_field)?;
    w.write_all(&pad_metadata_field::<12>(&fields.mtime.to_string())?)?;
    w.write_all(&pad_metadata_field::<6>(
        &(fields.uid % ID_FIELD_LIMIT).to_string(),
    )?)?;
    w.write_all(&pad_metadata_field::<6>(
        &(fields.gid % ID_FIELD_LIMIT).to_string(),
    )?)?;
    w.write_all(&pad_metadata_field::<8>(&format!("{:o}", fields.mode))?)?;
    w.write_all(&pad_metadata_field::<10>(&fields.size.to_string())?)?;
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

/// The System V symbol-table member for `members`, header included: what
/// follows the magic.
///
/// Its body is big-endian: the number of symbols; for each symbol the
/// offset in the file of the header of the member defining it; then the
/// NUL-terminated names in the same order, and a NUL to an even length.
///
/// The offsets assume the table comes right after the magic and is followed
/// by `prefix_bytes` of something else -- the `"//"` name table -- and then
/// by `members` in order, each padded to an even length.
///
/// The member is `"/"` with 32-bit fields, unless that puts a member's
/// header at or past `wide_from`: then it is `"/SYM64/"`, with 64-bit ones,
/// as GNU ar and llvm-ar write it.
fn sysv_symtab(
    members: &[MemberInfo<'_>],
    prefix_bytes: u64,
    wide_from: u64,
) -> io::Result<Vec<u8>> {
    let symbols = || members.iter().flat_map(|m| m.symbol_names());
    let symbol_count = symbols().count() as u64;
    let name_bytes: u64 = symbols().map(|s| s.len() as u64 + 1).sum();

    // The length of the table's body, and where each member's header then
    // falls, for fields of `width` bytes.
    let layout = |width: u64| {
        let unpadded = width + symbol_count * width + name_bytes;
        let table_size = unpadded + unpadded % 2;
        let mut offset = MAGIC.len() as u64 + MEMBER_HEADER_SIZE + table_size + prefix_bytes;
        let headers: Vec<u64> = members
            .iter()
            .map(|member| {
                let at = offset;
                // The pad byte follows the data and precedes the next
                // header, uncounted in the member's size.
                offset += MEMBER_HEADER_SIZE + member.size + member.size % 2;
                at
            })
            .collect();
        (table_size, headers)
    };
    let (mut table_size, mut headers) = layout(4);
    let wide = headers.last().is_some_and(|&last| last >= wide_from);
    if wide {
        (table_size, headers) = layout(8);
    }

    let mut out = Vec::new();
    let table = HeaderFields {
        mtime: 0,
        uid: 0,
        gid: 0,
        mode: 0,
        size: table_size,
    };
    let name = if wide { "/SYM64/" } else { "/" };
    write_header(&mut out, &pad_metadata_field::<16>(name)?, &table)?;
    let body_at = out.len();
    push_field(&mut out, symbol_count, wide, true)?;
    for (member, &header) in members.iter().zip(&headers) {
        for _ in member.symbol_names() {
            push_field(&mut out, header, wide, true)?;
        }
    }
    for symbol in symbols() {
        out.extend(symbol);
        out.push(0);
    }
    out.resize(body_at + table_size as usize, 0);
    Ok(out)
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
        let out = sysv_symtab(&[], 0, WIDE_OFFSETS_FROM).unwrap();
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
        let symbols = [b"main".to_vec()];
        let members = [MemberInfo {
            name: b"m",
            size: 100,
            symbols: Some(&symbols),
        }];
        let out = sysv_symtab(&members, 0, WIDE_OFFSETS_FROM).unwrap();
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
        let symbols = [b"sym".to_vec()];
        let members = [
            Member {
                name: b"odd.txt",
                mtime: 1,
                uid: 2,
                gid: 3,
                mode: 0o100644,
                data: b"abc",
                symbols: None,
            },
            Member {
                name: b"a_sixteen_byte_x",
                mtime: 4,
                uid: 5,
                gid: 6,
                mode: 0o100755,
                data: b"wxyz",
                symbols: Some(&symbols),
            },
        ];
        let mut out = Vec::new();
        write_archive(&mut out, Layout::SysV, &members).unwrap();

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
            symbols: None,
        };
        let name_field = format_name_field(b"f", None).unwrap();
        let mut out = Vec::new();
        write_header(&mut out, &name_field, &member.header(0)).unwrap();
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
        write_header(&mut out, &name_field, &member.header(0)).unwrap();
        assert_eq!(&out[28..40], b"9999991000  ");
    }

    /// POSIX 84369-84373: the symbol table is for object files, and an
    /// archive of printable files is printable. With no object among the
    /// members there is no "/" member: the first header is the first
    /// member's.
    #[test]
    fn sysv_archive_without_an_object_has_no_symbol_table() {
        let member = Member {
            name: b"a.txt",
            mtime: 1,
            uid: 2,
            gid: 3,
            mode: 0o100644,
            data: b"alpha\n",
            symbols: None,
        };
        let mut out = Vec::new();
        write_archive(&mut out, Layout::SysV, &[member]).unwrap();
        assert_eq!(
            String::from_utf8(out).unwrap(),
            "!<arch>\na.txt/          1           2     3     100644  6         `\nalpha\n"
        );

        let mut out = Vec::new();
        write_archive(&mut out, Layout::SysV, &[]).unwrap();
        assert_eq!(out, MAGIC);
    }

    /// An object that exports no symbol is an object all the same, and the
    /// archive has its symbol table, empty.
    #[test]
    fn sysv_object_without_symbols_has_an_empty_symbol_table() {
        let member = Member {
            name: b"o.o",
            mtime: 0,
            uid: 0,
            gid: 0,
            mode: 0o100644,
            data: b"xy",
            symbols: Some(&[]),
        };
        let mut out = Vec::new();
        write_archive(&mut out, Layout::SysV, &[member]).unwrap();
        let mut want = Vec::new();
        want.extend(b"!<arch>\n");
        want.extend(b"/               0           0     0     0       4         `\n");
        want.extend([0, 0, 0, 0]);
        want.extend(b"o.o/            0           0     0     100644  2         `\nxy");
        assert_eq!(out, want);
    }

    // The Darwin tests compare against archives written by
    // `llvm-ar --format=darwin rcD`, whose bytes are quoted here.

    /// A text member: its name is stored NUL-padded in front of the data,
    /// and its three bytes are padded with newlines to eight, inside the
    /// size the header records.
    #[test]
    fn darwin_text_member_matches_llvm_ar() {
        let member = Member {
            name: b"t3.txt",
            mtime: 0,
            uid: 0,
            gid: 0,
            mode: 0o644,
            data: b"abc",
            symbols: None,
        };
        let mut out = Vec::new();
        write_archive(&mut out, Layout::Darwin, &[member]).unwrap();
        let want: &[u8] = b"!<arch>\n#1/12           0           0     0     0       20     \
            \x20  `\n__.SYMDEF\0\0\0\0\0\0\0\0\0\0\0#1/12           0       \
            \x20   0     0     644     20        `\nt3.txt\0\0\0\0\0\0abc\n\n\
            \n\n\n";
        assert_eq!(String::from_utf8_lossy(&out), String::from_utf8_lossy(want));
        assert_eq!(out, want);
    }

    /// An archive with no members still has its symbol table, empty.
    #[test]
    fn darwin_empty_archive_matches_llvm_ar() {
        let mut out = Vec::new();
        write_archive(&mut out, Layout::Darwin, &[]).unwrap();
        let want: &[u8] = b"!<arch>\n#1/12           0           0     0     0       20     \
            \x20  `\n__.SYMDEF\0\0\0\0\0\0\0\0\0\0\0";
        assert_eq!(out, want);
    }

    /// The symbol table: an entry per symbol pointing at the header of the
    /// member that defines it, then the string table. Checked up to the end
    /// of the first member's header and name, which is as far as the bytes
    /// depend on anything but the names, sizes and metadata given here.
    #[test]
    fn darwin_symbol_table_matches_llvm_ar() {
        let symbols = [b"_one_data".to_vec(), b"_one_fn".to_vec()];
        let data = [0u8; 648];
        let member = Member {
            name: b"one_arm64.o",
            mtime: 0,
            uid: 0,
            gid: 0,
            mode: 0o644,
            data: &data,
            symbols: Some(&symbols),
        };
        let mut out = Vec::new();
        write_archive(&mut out, Layout::Darwin, &[member]).unwrap();
        let want: &[u8] = b"!<arch>\n#1/12           0           0     0     0       60     \
            \x20  `\n__.SYMDEF\0\0\0\x10\0\0\0\0\0\0\0\x80\0\0\0\n\0\0\0\x80\
            \0\0\0\x12\0\0\0_one_data\0_one_fn\0\0\0\0\0\0\0#1/12           \
            0           0     0     644     660       `\none_arm64.o\0";
        assert_eq!(&out[..200], want);
        assert_eq!(out.len(), 200 + 648);
    }

    /// An object that exports no symbol: the entries are empty and the
    /// string table is three NUL bytes, as llvm-ar has it.
    #[test]
    fn darwin_object_without_symbols_matches_llvm_ar() {
        let data = [0u8; 672];
        let member = Member {
            name: b"nosym_arm64.o",
            mtime: 0,
            uid: 0,
            gid: 0,
            mode: 0o644,
            data: &data,
            symbols: Some(&[]),
        };
        let mut out = Vec::new();
        write_archive(&mut out, Layout::Darwin, &[member]).unwrap();
        let want: &[u8] = b"!<arch>\n#1/12           0           0     0     0       28     \
            \x20  `\n__.SYMDEF\0\0\0\0\0\0\0\x03\0\0\0\0\0\0\0\0\0\0\0";
        assert_eq!(&out[..96], want);
    }

    /// The header fields of the Darwin member whose header is at `at`:
    /// the length of its padded name and the size it records.
    fn darwin_header_at(archive: &[u8], at: usize) -> (usize, usize) {
        let field = |from: usize, to: usize| {
            std::str::from_utf8(&archive[at + from..at + to])
                .unwrap()
                .trim_end()
                .to_string()
        };
        assert_eq!(&archive[at + 58..at + 60], TERMINATOR, "header at {at}");
        let name = field(0, 16);
        let name_len = name
            .strip_prefix("#1/")
            .expect("a #1/ name")
            .parse()
            .unwrap();
        (name_len, field(48, 58).parse().unwrap())
    }

    /// Every header is on an eight-byte boundary and so is every member's
    /// data, whatever the lengths of the names and of the data; the name
    /// and the data read back, the data with its newline padding; and each
    /// symbol-table entry points at the header of its member.
    #[test]
    fn darwin_alignment_holds_for_every_name_and_data_length() {
        for name_len in 1..=20usize {
            for data_len in 0..=17usize {
                let name = vec![b'n'; name_len];
                let data = vec![b'd'; data_len];
                let symbols = [b"_s".to_vec()];
                let member = |symbols| Member {
                    name: &name,
                    mtime: 1,
                    uid: 2,
                    gid: 3,
                    mode: 0o100644,
                    data: &data,
                    symbols,
                };
                let members = [member(None), member(Some(&symbols[..]))];
                let mut out = Vec::new();
                write_archive(&mut out, Layout::Darwin, &members).unwrap();

                // The symbol table, then the two members.
                let (symdef_name, symdef_size) = darwin_header_at(&out, 8);
                assert_eq!(&out[68..68 + symdef_name], b"__.SYMDEF\0\0\0");
                let mut at = 8 + 60 + symdef_size;
                let mut headers = Vec::new();
                for _ in 0..2 {
                    assert_eq!(at % 8, 0, "name {name_len}, data {data_len}");
                    headers.push(at);
                    let (padded_name, size) = darwin_header_at(&out, at);
                    let body = at + 60;
                    assert_eq!((body + padded_name) % 8, 0);
                    assert_eq!(&out[body..body + name_len], &name[..]);
                    assert!(out[body + name_len..body + padded_name]
                        .iter()
                        .all(|&b| b == 0));
                    let stored = &out[body + padded_name..body + size];
                    assert_eq!(stored.len() % 8, 0);
                    assert_eq!(&stored[..data_len], &data[..]);
                    assert!(stored[data_len..].iter().all(|&b| b == b'\n'));
                    at = body + size;
                }
                assert_eq!(at, out.len());

                // One entry, for the second member.
                let word = |i: usize| u32::from_le_bytes(out[i..i + 4].try_into().unwrap());
                let table = 68 + symdef_name;
                assert_eq!(word(table), 8);
                assert_eq!(word(table + 4), 0);
                assert_eq!(word(table + 8) as usize, headers[1]);
                assert_eq!(word(table + 12), 3);
                assert_eq!(&out[table + 16..table + 19], b"_s\0");
            }
        }
    }

    // The 64-bit tables. The references are llvm-ar's again, made to write
    // them for small archives with SYM64_THRESHOLD=0; the tests ask for
    // the same by passing 0 as the offset the wide table starts from.

    /// The System V "/SYM64/" table: the count and the offsets in 64 bits,
    /// big-endian.
    #[test]
    fn sysv_wide_symbol_table_matches_llvm_ar() {
        let symbols = [
            b"lib1_init".to_vec(),
            b"factorial".to_vec(),
            b"print_factorial".to_vec(),
        ];
        let members = [MemberInfo {
            name: b"lib1.o",
            size: 1640,
            symbols: Some(&symbols),
        }];
        let want: &[u8] = b"/SYM64/         0           0     0     0       68        `\n\0\0\
            \0\0\0\0\0\x03\0\0\0\0\0\0\0\x88\0\0\0\0\0\0\0\x88\0\0\0\0\0\0\0\
            \x88lib1_init\0factorial\0print_factorial\0";
        assert_eq!(sysv_symtab(&members, 0, 0).unwrap(), want);
    }

    /// The Darwin "__.SYMDEF_64" table: every field in 64 bits,
    /// little-endian. Its name is twelve bytes and needs no padding.
    #[test]
    fn darwin_wide_symbol_table_matches_llvm_ar() {
        let symbols = [b"_one_data".to_vec(), b"_one_fn".to_vec()];
        let members = [MemberInfo {
            name: b"one.o",
            size: 648,
            symbols: Some(&symbols),
        }];
        let want: &[u8] = b"#1/12           0           0     0     0       84        `\n__.\
            SYMDEF_64 \0\0\0\0\0\0\0\0\0\0\0\0\0\0\0\x98\0\0\0\0\0\0\0\n\0\0\
            \0\0\0\0\0\x98\0\0\0\0\0\0\0\x12\0\0\0\0\0\0\0_one_data\0_one_fn\
            \0\0\0\0\0\0\0";
        assert_eq!(darwin_symdef(&members, 0).unwrap(), want);
    }

    /// Two members, the first of `first_size` bytes and the second defining
    /// the symbol `_s`: enough to put a header wherever a test wants it
    /// without there being that much data.
    fn two_members(first_size: u64, symbols: &[Vec<u8>]) -> [MemberInfo<'_>; 2] {
        [
            MemberInfo {
                name: b"a",
                size: first_size,
                symbols: None,
            },
            MemberInfo {
                name: b"b",
                size: 8,
                symbols: Some(symbols),
            },
        ]
    }

    /// The System V table has 32-bit offsets for as long as every header is
    /// below 4 GiB, and is "/SYM64/" from the archive whose last header is
    /// at 4 GiB exactly. The switch used to be an error instead.
    #[test]
    fn sysv_symbol_table_widens_at_four_gigabytes() {
        const FOUR_GIB: u64 = 1 << 32;
        let symbols = [b"_s".to_vec()];
        // Narrow: the table's body is 4 + 4 + 3 bytes, padded to 12, so the
        // first header is at 8 + 60 + 12 and the second 60 + first_size on.
        let second_header = |first_size: u64| 8 + 60 + 12 + 60 + first_size;

        let below = FOUR_GIB - 2 - second_header(0);
        let table = sysv_symtab(&two_members(below, &symbols), 0, WIDE_OFFSETS_FROM).unwrap();
        assert_eq!(&table[..16], b"/               ");
        assert_eq!(table[60..64], [0, 0, 0, 1]);
        assert_eq!(table[64..68], ((FOUR_GIB - 2) as u32).to_be_bytes());

        let at = FOUR_GIB - second_header(0);
        let table = sysv_symtab(&two_members(at, &symbols), 0, WIDE_OFFSETS_FROM).unwrap();
        assert_eq!(&table[..16], b"/SYM64/         ");
        assert_eq!(table[60..68], 1u64.to_be_bytes());
        // The wider table is 8 + 8 + 3 bytes, padded to 20: 8 more, and the
        // members move along by as much.
        assert_eq!(table[68..76], (FOUR_GIB + 8).to_be_bytes());
        assert_eq!(&table[76..79], b"_s\0");
        assert_eq!(table.len(), 60 + 20);
    }

    /// The same for the Darwin table, which becomes "__.SYMDEF_64".
    #[test]
    fn darwin_symbol_table_widens_at_four_gigabytes() {
        const FOUR_GIB: u64 = 1 << 32;
        let symbols = [b"_s".to_vec()];
        // Narrow: name 12, body 4 + 8 + 4 + 3 padded to 24; then the first
        // member, whose name pads to 4.
        let second_header = |first_size: u64| 8 + 60 + 12 + 24 + 60 + 4 + first_size;

        let below = FOUR_GIB - 8 - second_header(0);
        let table = darwin_symdef(&two_members(below, &symbols), WIDE_OFFSETS_FROM).unwrap();
        assert_eq!(&table[60..72], b"__.SYMDEF\0\0\0");
        assert_eq!(table[72..76], 8u32.to_le_bytes());
        assert_eq!(table[80..84], ((FOUR_GIB - 8) as u32).to_le_bytes());

        let at = FOUR_GIB - second_header(0);
        let table = darwin_symdef(&two_members(at, &symbols), WIDE_OFFSETS_FROM).unwrap();
        assert_eq!(&table[60..72], b"__.SYMDEF_64");
        assert_eq!(table[72..80], 16u64.to_le_bytes());
        assert_eq!(table[80..88], 0u64.to_le_bytes());
        // The wider body is 8 + 16 + 8 + 3 padded to 40: 16 more.
        assert_eq!(table[88..96], (FOUR_GIB + 16).to_le_bytes());
        assert_eq!(table[96..104], 3u64.to_le_bytes());
        assert_eq!(&table[104..107], b"_s\0");
        assert_eq!(table.len(), 60 + 12 + 40);
    }

    /// A name is read back up to its first NUL, so one holding a NUL cannot
    /// be stored.
    #[test]
    fn darwin_rejects_a_name_with_a_nul() {
        let member = Member {
            name: b"a\0b",
            mtime: 0,
            uid: 0,
            gid: 0,
            mode: 0,
            data: b"",
            symbols: None,
        };
        assert!(write_archive(&mut Vec::new(), Layout::Darwin, &[member]).is_err());
    }

    #[test]
    fn odd_sized_member_pad_advances_next_offset() {
        // Two members, the first one odd-sized. The symbol-table offset
        // for the second member's symbol must include the 1-byte newline
        // pad between member 0's payload and member 1's header.
        let (m0, m1) = ([b"m0".to_vec()], [b"m1".to_vec()]);
        let members = [
            MemberInfo {
                name: b"m0",
                size: 7, // odd → +1 pad byte before member 1's header
                symbols: Some(&m0),
            },
            MemberInfo {
                name: b"m1",
                size: 10, // even
                symbols: Some(&m1),
            },
        ];
        let out = sysv_symtab(&members, 0, WIDE_OFFSETS_FROM).unwrap();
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
