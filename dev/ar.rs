//
// Copyright (c) 2024-2026 Hemi Labs, Inc.
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//

mod armap;

use armap::member_symbols;
use clap::{CommandFactory, Parser};
use gettextrs::gettext;
use plib::diag;
use std::ffi::{OsStr, OsString};
use std::fs::{File, Metadata, OpenOptions};
use std::io::{stdout, Read, Write};
use std::path::Path;

/// The option that says what to do. Exactly one is given.
#[derive(clap::Args)]
#[group(required = true, multiple = false)]
struct ModeArgs {
    #[arg(short = 'd', help = gettext("Delete one or more files from the archive"))]
    delete: bool,

    #[arg(short = 'm', help = gettext("Move named files within the archive"))]
    move_members: bool,

    #[arg(short = 'p', help = gettext("Print the contents of the files in the archive"))]
    print: bool,

    #[arg(short = 'q', help = gettext("Append files to the archive without checking for duplicates"))]
    quick_append: bool,

    #[arg(short = 'r', help = gettext("Replace or add files to the archive"))]
    replace: bool,

    #[arg(short = 't', help = gettext("List the contents of the archive"))]
    list: bool,

    #[arg(short = 'x', help = gettext("Extract files from the archive"))]
    extract: bool,
}

/// What to do, as [`ModeArgs`] says it.
enum Mode {
    Delete,
    Move,
    Print,
    QuickAppend,
    Replace,
    List,
    Extract,
}

impl ModeArgs {
    fn mode(&self) -> Mode {
        if self.delete {
            Mode::Delete
        } else if self.move_members {
            Mode::Move
        } else if self.print {
            Mode::Print
        } else if self.quick_append {
            Mode::QuickAppend
        } else if self.replace {
            Mode::Replace
        } else if self.list {
            Mode::List
        } else {
            // The group requires one of the seven.
            Mode::Extract
        }
    }
}

// The modes each modifier does not go with, by the names of `ModeArgs`'s
// fields. POSIX gives each mode its own synopsis; a modifier outside it is
// refused rather than ignored.

/// -a, -b and -i position members: with -m and -r only.
const NOT_MOVE_OR_REPLACE: [&str; 5] = ["delete", "print", "quick_append", "list", "extract"];
/// -c is about creating the archive: with -q and -r only.
const NOT_QUICK_OR_REPLACE: [&str; 5] = ["delete", "move_members", "print", "list", "extract"];
/// -u: with -r only.
const NOT_REPLACE: [&str; 6] = [
    "delete",
    "move_members",
    "print",
    "quick_append",
    "list",
    "extract",
];
/// -C and -T are about the files extracted: with -x only.
const NOT_EXTRACT: [&str; 6] = [
    "delete",
    "move_members",
    "print",
    "quick_append",
    "replace",
    "list",
];
/// -s: with every mode but -d and -m.
const DELETE_OR_MOVE: [&str; 2] = ["delete", "move_members"];

// The options are one flat set, so that they may be given in any order and
// grouped as the user likes (XBD 12.2, Guidelines 5 and 11): `-t -v`,
// `-v -t` and `-vt` are the same command.
/// ar - create and maintain library archives
#[derive(Parser)]
#[command(
    version,
    about = gettext("ar - create and maintain library archives"),
    override_usage = "ar -d|-m|-p|-q|-r|-t|-x [OPTIONS] [POSNAME] ARCHIVE [FILE]..."
)]
struct Args {
    #[command(flatten)]
    mode: ModeArgs,

    #[arg(
        short = 'a',
        conflicts_with = "insert_before",
        conflicts_with_all = NOT_MOVE_OR_REPLACE,
        help = gettext("Insert the files after the member POSNAME")
    )]
    insert_after: bool,

    #[arg(
        short = 'b',
        short_alias = 'i',
        conflicts_with_all = NOT_MOVE_OR_REPLACE,
        help = gettext("Insert the files before the member POSNAME")
    )]
    insert_before: bool,

    #[arg(
        short = 'c',
        conflicts_with_all = NOT_QUICK_OR_REPLACE,
        help = gettext("Suppress archive creation diagnostics")
    )]
    no_create_message: bool,

    #[arg(
        short = 'C',
        conflicts_with_all = NOT_EXTRACT,
        help = gettext("Do not replace existing files")
    )]
    dont_replace_files: bool,

    // With -p, -t and -x this forces the symbol table to be regenerated.
    // With -q and -r it is accepted for `ar rcs` / `ar qs` and changes
    // nothing: the symbol table is written whenever the archive is.
    #[arg(
        short = 's',
        conflicts_with_all = DELETE_OR_MOVE,
        help = gettext("Force regeneration of the archive's symbol table")
    )]
    regenerate_symbol_table: bool,

    #[arg(
        short = 'T',
        conflicts_with_all = NOT_EXTRACT,
        help = gettext("Allow truncation of file names from the archive")
    )]
    allow_truncation: bool,

    #[arg(
        short = 'u',
        conflicts_with_all = NOT_REPLACE,
        help = gettext("Update older files in the archive")
    )]
    update_if_not_newer: bool,

    #[arg(short = 'v', help = gettext("Give verbose output"))]
    verbose: bool,

    /// POSNAME when -a, -b or -i is given, then ARCHIVE, then the FILEs.
    #[arg(value_name = "OPERAND")]
    operands: Vec<OsString>,
}

/// The operands, told apart: `[posname] archive [file...]`.
struct Operands<'a> {
    /// The member -a, -b or -i positions files against.
    posname: Option<&'a OsStr>,
    archive: &'a Path,
    files: &'a [OsString],
}

impl Args {
    /// The operands by their roles, or the text of the usage error when one
    /// that the options call for is missing. The position option decides
    /// whether the first operand is a posname, which is why clap cannot
    /// name the operands itself.
    fn operands(&self) -> Result<Operands<'_>, String> {
        let mut rest = self.operands.as_slice();
        let posname = if self.insert_after || self.insert_before {
            let Some((posname, after)) = rest.split_first() else {
                return Err(gettext("missing posname operand"));
            };
            rest = after;
            Some(posname.as_os_str())
        } else {
            None
        };
        let Some((archive, files)) = rest.split_first() else {
            return Err(gettext("missing archive operand"));
        };
        // POSIX leaves -r with no files on an existing archive undefined;
        // it is refused, rather than taken as a request to do nothing.
        if self.mode.replace && files.is_empty() {
            return Err(gettext("no file operands specified"));
        }
        Ok(Operands {
            posname,
            archive: Path::new(archive),
            files,
        })
    }
}

/// Report a usage error clap could not see for itself, in clap's form and
/// with its exit status.
fn usage_error(message: &str) -> ! {
    plib::optarg::exit(
        Args::command().error(clap::error::ErrorKind::MissingRequiredArgument, message),
    )
}

const DATE_FORMAT: &str = "%b %e %H:%M %Y";

type ArResult<T> = Result<T, Box<dyn std::error::Error>>;

#[derive(Default)]
struct ArchiveMember {
    name: OsString,
    date: u64,
    uid: u64,
    gid: u64,
    mode: u64,
    contents: Contents,
}

/// A member's contents: a stretch of a buffer that the members share.
///
/// An archive is read into memory once, and each of its members is a
/// stretch of what was read rather than a copy of it; a file being added
/// is the whole of its own buffer. So listing a large archive holds it in
/// memory once, not twice.
#[derive(Default)]
struct Contents {
    buffer: std::rc::Rc<Vec<u8>>,
    range: std::ops::Range<usize>,
}

impl Contents {
    /// All of `data`.
    fn whole(data: Vec<u8>) -> Self {
        Contents {
            range: 0..data.len(),
            buffer: std::rc::Rc::new(data),
        }
    }

    fn bytes(&self) -> &[u8] {
        &self.buffer[self.range.clone()]
    }
}

/// The error "PATH: REASON", which names the file a failure is about.
fn path_error(path: &Path, reason: &str) -> Box<dyn std::error::Error> {
    format!("{}: {}", path.display(), reason).into()
}

/// [`path_error`] for a failed system call on `path`, the reason being the
/// system's own text for it.
fn io_path_error(path: &Path, e: &std::io::Error) -> Box<dyn std::error::Error> {
    path_error(path, &plib::diag::io_error_text(e))
}

/// Open the file `path` to read it whole, and say what it is. O_NONBLOCK
/// keeps the open of a FIFO from waiting for a writer before the caller
/// rejects it, and O_NOCTTY keeps a terminal from becoming the controlling
/// one.
fn open_to_read(path: &Path) -> std::io::Result<(File, Metadata)> {
    let mut options = OpenOptions::new();
    options.read(true);
    #[cfg(unix)]
    {
        use std::os::unix::fs::OpenOptionsExt;
        options.custom_flags(libc::O_NONBLOCK | libc::O_NOCTTY);
    }
    let file = options.open(path)?;
    let metadata = file.metadata()?;
    Ok((file, metadata))
}

/// The contents and metadata of the regular file `path`, both taken from
/// the one open file: the name is resolved once, so the metadata describes
/// the file whose bytes these are.
fn read_regular_file(path: &Path) -> std::io::Result<(Vec<u8>, Metadata)> {
    let (mut file, metadata) = open_to_read(path)?;
    if !metadata.is_file() {
        return Err(std::io::Error::other(gettext("not an ordinary file")));
    }
    let mut data = Vec::new();
    file.read_to_end(&mut data)?;
    Ok((data, metadata))
}

impl ArchiveMember {
    fn read(file_path: &Path) -> ArResult<Self> {
        let (data, file_metadata) =
            read_regular_file(file_path).map_err(|e| io_path_error(file_path, &e))?;
        // A regular file was read through this path, so it has a last
        // component.
        let name = file_path.file_name().unwrap().to_os_string();

        let (uid, gid, mode) = owner_and_mode(&file_metadata);

        // The archive's date field is the member's mtime in seconds since
        // the Epoch -- not the file's age, which `ar -tv` would show as a
        // date near 1970 and `ar -ru` would compare wrongly.
        let date = file_metadata
            .modified()
            .ok()
            .and_then(|t| t.duration_since(std::time::UNIX_EPOCH).ok())
            .map(|d| d.as_secs())
            .unwrap_or_default();

        Ok(ArchiveMember {
            name,
            date,
            uid,
            gid,
            mode,
            contents: Contents::whole(data),
        })
    }

    /// The member's contents.
    fn data(&self) -> &[u8] {
        self.contents.bytes()
    }

    /// The member's size in bytes: what the header records, and what the
    /// symbol table's offsets are computed from. It is the length of the
    /// data and nothing else -- the size `stat` gave for the file is not
    /// kept, since a file that grows while it is read, or one of procfs's,
    /// has more bytes than it said.
    fn size(&self) -> u64 {
        self.data().len() as u64
    }

    /// Whether the member is a Mach-O object file, which only Apple's
    /// linker links -- and which it will take only from an archive in the
    /// Darwin layout.
    fn is_macho(&self) -> bool {
        matches!(
            object::FileKind::parse(self.data()),
            Ok(object::FileKind::MachO32 | object::FileKind::MachO64)
        )
    }

    /// The member as `plib::archive` writes it, with `symbols` as the names
    /// the symbol table lists for it.
    fn as_archive_member<'a>(
        &'a self,
        symbols: Option<&'a [Vec<u8>]>,
    ) -> plib::archive::Member<'a> {
        plib::archive::Member {
            name: self.name.as_encoded_bytes(),
            mtime: self.date,
            uid: self.uid,
            gid: self.gid,
            mode: self.mode,
            data: self.data(),
            symbols,
        }
    }
}

enum InsertPosition {
    After(usize),
    Before(usize),
    End,
}

#[derive(Default)]
struct Archive {
    members: Vec<ArchiveMember>,
    /// Whether the archive was read in the BSD layout, which it then keeps.
    bsd_layout: bool,
}

impl Archive {
    /// The archive in the file `path`, which must exist.
    fn read_from_file(path: &Path) -> ArResult<Self> {
        let (file_data, _) = read_regular_file(path).map_err(|e| io_path_error(path, &e))?;
        Self::parse(path, file_data)
    }

    /// The archive in the file `path`, or an empty one when there is no
    /// such file, as -q and -r create it; the diagnostic that says so goes
    /// to standard error unless `quiet` (-c).
    ///
    /// The file is opened and the answer taken from that, rather than asked
    /// of the name beforehand: only "no such file" means there is none, and
    /// a file that is there but cannot be read is an error, not an archive
    /// to start afresh.
    fn read_or_create(path: &Path, quiet: bool) -> ArResult<Self> {
        match read_regular_file(path) {
            Ok((file_data, _)) => Self::parse(path, file_data),
            Err(e) if e.kind() == std::io::ErrorKind::NotFound => {
                if !quiet {
                    eprintln!("ar: {} {}", gettext("creating"), path.display());
                }
                Ok(Archive::default())
            }
            Err(e) => Err(io_path_error(path, &e)),
        }
    }

    /// The archive that is the contents `file_data` of the file `path`.
    /// The members are stretches of `file_data`, which they keep.
    fn parse(path: &Path, file_data: Vec<u8>) -> ArResult<Self> {
        let malformed = || path_error(path, &gettext("malformed archive"));
        let buffer = std::rc::Rc::new(file_data);
        let file_data: &[u8] = &buffer;
        let parsed_archive = object::read::archive::ArchiveFile::parse(file_data)
            .map_err(|_| path_error(path, &gettext("file format not recognized")))?;
        // A thin archive names its members' files rather than holding them;
        // read as an ordinary one, each member would be an empty file. That
        // format is GNU's and is not read here, which has to be said rather
        // than left to show as an archive of nothing.
        if parsed_archive.is_thin() {
            return Err(path_error(
                path,
                &gettext("thin archives are not supported"),
            ));
        }
        let mut members = Vec::new();
        // A BSD archive is known by its "__.SYMDEF" symbol table, or, when
        // it has none, by a member whose name is stored in front of its
        // data ("#1/<length>").
        let mut bsd_layout = matches!(
            parsed_archive.kind(),
            object::read::archive::ArchiveKind::Bsd | object::read::archive::ArchiveKind::Bsd64
        );

        for member in parsed_archive.members() {
            let member = member.map_err(|_| malformed())?;
            let raw = member.header();
            bsd_layout |= raw.is_some_and(|header| header.name.starts_with(b"#1/"));

            // Checked to lie within the file; then kept as where it lies.
            member.data(file_data).map_err(|_| malformed())?;
            let (offset, size) = member.file_range();
            let range = offset as usize..(offset + size) as usize;
            let name = name_from_bytes(member.name());

            members.push(ArchiveMember {
                name,
                date: header_number(member.date(), raw.map(|h| &h.date[..]))
                    .ok_or_else(malformed)?,
                uid: header_number(member.uid(), raw.map(|h| &h.uid[..])).ok_or_else(malformed)?,
                gid: header_number(member.gid(), raw.map(|h| &h.gid[..])).ok_or_else(malformed)?,
                mode: header_number(member.mode(), raw.map(|h| &h.mode[..]))
                    .ok_or_else(malformed)?,
                contents: Contents {
                    buffer: buffer.clone(),
                    range,
                },
            });
        }
        Ok(Archive {
            members,
            bsd_layout,
        })
    }

    /// The format the archive is written in. POSIX leaves the format to
    /// the implementation but requires an archive of object files to be
    /// usable for link editing (84366-84367), and a Mach-O object is linked
    /// by Apple's linker, which reads the Darwin layout and no other. So an
    /// archive holding a Mach-O object is written in that layout, and so is
    /// one that was read in the BSD layout, which it keeps whatever is left
    /// in it. Every other archive is System V.
    ///
    /// The choice follows the contents and not the host, so that the same
    /// members give the same archive wherever it is built.
    fn layout(&self) -> plib::archive::Layout {
        if self.bsd_layout || self.members.iter().any(ArchiveMember::is_macho) {
            plib::archive::Layout::Darwin
        } else {
            plib::archive::Layout::SysV
        }
    }

    /// Write the archive: its bytes are `plib::archive`'s to lay out, shared
    /// with `strip`.
    fn write<W: Write>(&self, writer: &mut W) -> ArResult<()> {
        // What each member exports is found by reading it as an object
        // file. That is done here, where the symbol table is written, and
        // not where the archive is read: listing, printing and extracting
        // need no symbol and parse no member.
        let symbols: Vec<Option<Vec<Vec<u8>>>> = self
            .members
            .iter()
            .map(|member| member_symbols(member.data()))
            .collect();
        let members: Vec<plib::archive::Member<'_>> = self
            .members
            .iter()
            .zip(&symbols)
            .map(|(member, symbols)| member.as_archive_member(symbols.as_deref()))
            .collect();
        plib::archive::write_archive(writer, self.layout(), &members)?;
        Ok(())
    }

    /// Replace the archive `path` names with this one.
    ///
    /// The new archive is written beside the old and renamed over it, so
    /// that a reader finds one or the other, whole, and a failure part way
    /// leaves the old one as it was. Two things a plain rename over `path`
    /// would get wrong are seen to first (XCU 1.1.1.4, Table 1-1):
    ///
    /// - `path` may be a symbolic link. Writing a file through a link
    ///   writes the file the link leads to; a rename over the link would
    ///   replace the link and leave the archive it named untouched. The
    ///   rename goes to the file at the end of the links.
    /// - The archive may be one the user may not write. A rename needs
    ///   only the directory's permission, and would replace it regardless.
    ///
    /// A hard link to the old archive keeps the old contents: the name is
    /// given a new file.
    fn save(&self, path: &Path) -> ArResult<()> {
        let mut bytes = Vec::new();
        self.write(&mut bytes)?;
        replace_archive(path, &bytes).map_err(|e| io_path_error(path, &e))
    }

    fn insert(&mut self, members: Vec<ArchiveMember>, position: InsertPosition) {
        let added_members = members.len();
        match position {
            InsertPosition::After(index) => {
                // we need to reverse the members to insert them in the order they were given
                let mut reversed = members;
                reversed.reverse();
                self.members.extend(reversed);
                self.members[index + 1..].rotate_right(added_members);
            }
            InsertPosition::Before(index) => {
                self.members.extend(members);
                self.members[index..].rotate_right(added_members);
            }
            InsertPosition::End => {
                self.members.extend(members);
            }
        }
    }

    fn move_to_end(&mut self, index: usize) {
        self.members[index..].rotate_left(1);
    }

    fn move_before(&mut self, index: usize, target: usize) {
        if index > target {
            self.members[target..=index].rotate_right(1);
        } else {
            self.members[index..target].rotate_left(1);
        }
    }

    fn move_after(&mut self, index: usize, target: usize) {
        if index > target {
            self.members[target + 1..=index].rotate_right(1);
        } else {
            self.members[index..=target].rotate_left(1);
        }
    }

    fn replace(&mut self, pos: usize, member: ArchiveMember) {
        self.members[pos] = member;
    }

    fn delete(&mut self, pos: usize) {
        self.members.remove(pos);
    }

    fn member_index(&self, name: &OsStr) -> Option<usize> {
        // POSIX 84379-84380: the comparison of a file operand to archive
        // member names uses the LAST pathname component of the operand,
        // so `ar -d arc sub/foo.o` matches the member `foo.o`.
        let basename = Path::new(name).file_name().unwrap_or(name);
        self.members
            .iter()
            .position(|m| m.name.as_os_str() == basename)
    }

    fn get_member(&self, index: usize) -> &ArchiveMember {
        &self.members[index]
    }
}

/// The value of a numeric field of a member header: what was `parsed` from
/// it, or 0 for a field that is all spaces. Some archivers leave the date,
/// the owner or the mode blank, and a blank says nothing was recorded --
/// GNU ar reads it as zero too. A field holding anything else that is not
/// a number is `None`: the archive is malformed.
fn header_number(parsed: Option<u64>, field: Option<&[u8]>) -> Option<u64> {
    parsed.or_else(|| {
        field
            .is_some_and(|field| field.iter().all(|&b| b == b' '))
            .then_some(0)
    })
}

/// The most symbolic links followed from one name to its file, as many as
/// the system itself follows before it gives up.
const MAX_SYMLINKS: usize = 40;

/// The name of the file that writing to `path` writes: `path` itself, or
/// the file it leads to through symbolic links, which need not exist yet.
/// A link's target is taken relative to the directory the link is in.
///
/// This reads the links; it does not ask the system whether they may be
/// followed. See [`replace_archive`] for what has to come first.
fn file_named_by(path: &Path) -> std::io::Result<std::path::PathBuf> {
    let mut path = path.to_path_buf();
    for _ in 0..MAX_SYMLINKS {
        match std::fs::symlink_metadata(&path) {
            Ok(meta) if meta.file_type().is_symlink() => {
                let target = std::fs::read_link(&path)?;
                path = match path.parent() {
                    Some(dir) => dir.join(target),
                    None => target,
                };
            }
            Ok(_) => return Ok(path),
            // No such file: it is about to be created under this name.
            Err(e) if e.kind() == std::io::ErrorKind::NotFound => return Ok(path),
            Err(e) => return Err(e),
        }
    }
    Err(std::io::Error::other(gettext(
        "too many levels of symbolic links",
    )))
}

/// Replace the archive that `path` names with `bytes`; see
/// [`Archive::save`].
///
/// The rename that replaces it acts on a name, and when `path` is a
/// symbolic link the name wanted is the one of the file the link leads to.
/// Finding that name by reading the link is not enough to act on: in a
/// directory anyone may write, like `/tmp`, the link may be someone
/// else's, pointed at a file of the user's, and the system refuses to
/// follow such a link for exactly that reason -- a refusal that reading
/// the link by hand would step around. So the link is followed by the
/// system first, by opening `path` for writing, which also settles
/// whether the archive may be written and creates it where the link leads
/// if it is not there yet. Only then is the file's name worked out, and it
/// is used only if it is the very file the system reached.
#[cfg(unix)]
fn replace_archive(path: &Path, bytes: &[u8]) -> std::io::Result<()> {
    use std::os::unix::fs::{MetadataExt, OpenOptionsExt};
    // Neither a FIFO nor a terminal named as the archive holds the open up
    // or becomes the controlling terminal.
    let flags = libc::O_NONBLOCK | libc::O_NOCTTY;

    let named = match std::fs::symlink_metadata(path) {
        Ok(named) => named,
        // No such name: the archive is created under it.
        Err(e) if e.kind() == std::io::ErrorKind::NotFound => {
            return plib::io::write_atomic(path, bytes);
        }
        Err(e) => return Err(e),
    };
    if !named.file_type().is_symlink() {
        // The name is the archive itself, which must be one the user may
        // write -- and still itself: O_NOFOLLOW refuses a link put in its
        // place since.
        OpenOptions::new()
            .write(true)
            .custom_flags(flags | libc::O_NOFOLLOW)
            .open(path)?;
        return plib::io::write_atomic(path, bytes);
    }

    let reached = OpenOptions::new()
        .write(true)
        .create(true)
        .custom_flags(flags)
        .open(path)?
        .metadata()?;
    let file = file_named_by(path)?;
    let found = std::fs::symlink_metadata(&file)?;
    if (found.dev(), found.ino()) != (reached.dev(), reached.ino()) {
        return Err(std::io::Error::other(gettext(
            "the symbolic link changed while the archive was being written",
        )));
    }
    plib::io::write_atomic(&file, bytes)
}

/// Replace the archive that `path` names with `bytes`; see
/// [`Archive::save`]. The file a symbolic link leads to is the one
/// replaced, and one that may not be written is refused.
#[cfg(not(unix))]
fn replace_archive(path: &Path, bytes: &[u8]) -> std::io::Result<()> {
    let file = file_named_by(path)?;
    match OpenOptions::new().write(true).open(&file) {
        // The archive is there and may be written: go on to replace it.
        Ok(_) => {}
        // There is none: it is being created.
        Err(e) if e.kind() == std::io::ErrorKind::NotFound => {}
        Err(e) => return Err(e),
    }
    plib::io::write_atomic(&file, bytes)
}

/// A member name from the archive's bytes.
#[cfg(unix)]
fn name_from_bytes(bytes: &[u8]) -> OsString {
    use std::os::unix::ffi::OsStringExt;
    OsString::from_vec(bytes.to_vec())
}

/// A member name from the archive's bytes, which a Windows name can hold
/// only as text: bytes that are not UTF-8 become U+FFFD.
#[cfg(windows)]
fn name_from_bytes(bytes: &[u8]) -> OsString {
    OsString::from(String::from_utf8_lossy(bytes).into_owned())
}

/// The user ID, group ID and mode an archive records for a file.
#[cfg(unix)]
fn owner_and_mode(meta: &std::fs::Metadata) -> (u64, u64, u64) {
    use std::os::unix::fs::MetadataExt;
    (meta.uid() as u64, meta.gid() as u64, meta.mode() as u64)
}

/// Windows has no user or group IDs: a member records 0 for both, and the
/// mode of a regular file whose permissions are its read-only attribute.
#[cfg(windows)]
fn owner_and_mode(meta: &std::fs::Metadata) -> (u64, u64, u64) {
    const S_IFREG: u32 = 0o100000;
    let mode = S_IFREG | plib::perm::mode_of(&meta.permissions());
    (0, 0, mode as u64)
}

fn delete_cmd(args: &Args, operands: &Operands) -> ArResult<()> {
    let archive_path = operands.archive;
    let mut archive = Archive::read_from_file(archive_path)?;
    for file in operands.files {
        if let Some(index) = archive.member_index(file) {
            if args.verbose {
                put_action(b'd', file)?;
            }
            archive.delete(index);
        }
    }
    archive.save(archive_path)?;
    Ok(())
}

fn move_cmd(args: &Args, operands: &Operands) -> ArResult<()> {
    let archive_path = operands.archive;
    let mut archive = Archive::read_from_file(archive_path)?;

    if let Some(posname) = operands.posname {
        if archive.member_index(posname).is_none() {
            return Err(not_in_archive(posname).into());
        }
    }
    for file in operands.files {
        // A wrong operand stops -m before anything is written.
        let Some(index) = archive.member_index(file) else {
            return Err(not_in_archive(file).into());
        };
        if args.verbose {
            put_action(b'm', file)?;
        }
        // The posname is in the archive, and a move takes nothing out.
        match operands.posname.and_then(|p| archive.member_index(p)) {
            Some(target) if args.insert_after => archive.move_after(index, target),
            Some(target) => archive.move_before(index, target),
            None => archive.move_to_end(index),
        }
    }

    archive.save(archive_path)?;
    Ok(())
}

/// The text of the diagnostic for a file operand, or a posname, that names
/// no member of the archive.
fn not_in_archive(name: &OsStr) -> String {
    format!(
        "{}: {}",
        name.to_string_lossy(),
        gettext("not found in archive")
    )
}

/// Write `parts` to standard output, one after the other and as they are.
///
/// A file name is bytes and need not be text in any encoding, so a line
/// that carries one is put together from bytes rather than formatted: what
/// `ar -t` writes is then the member's name, which can be given back as an
/// operand. A failed write is the common "write error" diagnostic.
fn put(parts: &[&[u8]]) -> ArResult<()> {
    let mut out = stdout().lock();
    for part in parts {
        out.write_all(part).map_err(diag::WriteError)?;
    }
    Ok(())
}

/// Write the line `"<letter> - <name>\n"` that -v gives for each file a
/// mode acts on.
fn put_action(letter: u8, name: &OsStr) -> ArResult<()> {
    put(&[&[letter], b" - ", name.as_encoded_bytes(), b"\n"])
}

fn print_cmd(args: &Args, operands: &Operands) -> ArResult<()> {
    let archive_path = operands.archive;
    let archive = Archive::read_from_file(archive_path)?;

    if operands.files.is_empty() {
        for member in &archive.members {
            if args.verbose {
                put(&[b"\n<", member.name.as_encoded_bytes(), b">\n\n"])?;
            }
            put(&[member.data()])?;
        }
    } else {
        for file in operands.files {
            if let Some(index) = archive.member_index(file) {
                let member = archive.get_member(index);
                if args.verbose {
                    // POSIX STDOUT 84476-84479: when file operands are
                    // given, the prefix is the operand, not the member name.
                    put(&[b"\n<", file.as_encoded_bytes(), b">\n\n"])?;
                }
                put(&[member.data()])?;
            } else {
                diag::error(&not_in_archive(file));
            }
        }
    }
    if args.regenerate_symbol_table {
        archive.save(archive_path)?;
    }

    Ok(())
}

fn quick_append_cmd(args: &Args, operands: &Operands) -> ArResult<()> {
    // the verbose flag is not specified to do anything for this command

    let archive_path = operands.archive;
    let mut archive = Archive::read_or_create(archive_path, args.no_create_message)?;

    let mut members = Vec::new();
    for file in operands.files {
        members.push(ArchiveMember::read(Path::new(file))?);
    }

    archive.insert(members, InsertPosition::End);

    archive.save(archive_path)?;

    Ok(())
}

fn replace_cmd(args: &Args, operands: &Operands) -> ArResult<()> {
    let archive_path = operands.archive;
    let mut archive = Archive::read_or_create(archive_path, args.no_create_message)?;
    let mut to_be_added = Vec::new();
    for file in operands.files {
        let member = ArchiveMember::read(Path::new(file))?;
        if let Some(index) = archive.member_index(file) {
            if args.update_if_not_newer {
                let current_member = archive.get_member(index);
                if current_member.date > member.date {
                    continue;
                }
            }
            if args.verbose {
                put_action(b'r', file)?;
            }
            archive.replace(index, member);
        } else {
            if args.verbose {
                put_action(b'a', file)?;
            }
            to_be_added.push(member);
        }
    }

    // A posname that names no member positions nothing: the files go to
    // the end.
    let insert_position = match operands.posname.and_then(|p| archive.member_index(p)) {
        Some(position) if args.insert_after => InsertPosition::After(position),
        Some(position) => InsertPosition::Before(position),
        None => InsertPosition::End,
    };

    archive.insert(to_be_added, insert_position);
    archive.save(archive_path)?;

    Ok(())
}

fn format_mode(mode: u64) -> String {
    let types = ["---", "--x", "-w-", "-wx", "r--", "r-x", "rw-", "rwx"];

    let mut s = format!(
        "{}{}{}",
        types[((mode >> 6) & 7) as usize],
        types[((mode >> 3) & 7) as usize],
        types[(mode & 7) as usize]
    )
    .into_bytes();

    // setuid / setgid / sticky bits, rendered in the exec positions like ls:
    // lowercase when the exec bit is also set, uppercase otherwise.
    if mode & 0o4000 != 0 {
        s[2] = if s[2] == b'x' { b's' } else { b'S' };
    }
    if mode & 0o2000 != 0 {
        s[5] = if s[5] == b'x' { b's' } else { b'S' };
    }
    if mode & 0o1000 != 0 {
        s[8] = if s[8] == b'x' { b't' } else { b'T' };
    }

    String::from_utf8(s).unwrap()
}

/// Write the -t line for `member`, under the name `shown`: the operand that
/// selected it when there were file operands, and its name in the archive
/// when there were none (POSIX 84487-84491, 84498-84499).
fn list_member(member: &ArchiveMember, shown: &OsStr, verbose: bool) -> ArResult<()> {
    let name = shown.as_encoded_bytes();
    if !verbose {
        return put(&[name, b"\n"]);
    }
    // Honor LC_TIME and TZ via libc strftime; chrono's format is locale-blind.
    // The date is in the encoding of LC_TIME, not necessarily UTF-8.
    let date = plib::locale::strftime_bytes(DATE_FORMAT, member.date as i64).unwrap_or_default();
    let details = format!(
        "{} {}/{} {} ",
        format_mode(member.mode),
        member.uid,
        member.gid,
        member.size(),
    );
    put(&[details.as_bytes(), &date, b" ", name, b"\n"])
}

fn list_cmd(args: &Args, operands: &Operands) -> ArResult<()> {
    let archive_path = operands.archive;
    let archive = Archive::read_from_file(archive_path)?;

    if operands.files.is_empty() {
        for member in &archive.members {
            list_member(member, &member.name, args.verbose)?;
        }
    } else {
        for file in operands.files {
            if let Some(index) = archive.member_index(file) {
                list_member(archive.get_member(index), file, args.verbose)?;
            } else {
                // Reported, and counted as an error; the operands after it
                // are still dealt with.
                diag::error(&not_in_archive(file));
            }
        }
    }

    if args.regenerate_symbol_table {
        archive.save(archive_path)?;
    }
    Ok(())
}

/// Largest filename (in bytes) the current directory's filesystem accepts.
#[cfg(unix)]
fn name_max_for_cwd() -> usize {
    let dot = std::ffi::CString::new(".").unwrap();
    let v = unsafe { libc::pathconf(dot.as_ptr(), libc::_PC_NAME_MAX) };
    if v > 0 {
        v as usize
    } else {
        255
    }
}

/// Largest filename an NTFS directory accepts, in UTF-16 units; Windows has
/// no `pathconf`.
#[cfg(windows)]
fn name_max_for_cwd() -> usize {
    255
}

/// What NAME_MAX counts, for the diagnostic.
#[cfg(unix)]
const NAME_MAX_UNIT_SUFFIX: &str = "bytes); use -T to allow truncation";
#[cfg(windows)]
const NAME_MAX_UNIT_SUFFIX: &str = "characters); use -T to allow truncation";

/// A file name's length as NAME_MAX counts it: bytes.
#[cfg(unix)]
fn name_len(name: &OsStr) -> usize {
    name.as_encoded_bytes().len()
}

/// A file name's length as NTFS counts it: UTF-16 units.
#[cfg(windows)]
fn name_len(name: &OsStr) -> usize {
    use std::os::windows::ffi::OsStrExt;
    name.encode_wide().count()
}

/// The first `max` bytes of `name`.
#[cfg(unix)]
fn truncate_name(name: &OsStr, max: usize) -> OsString {
    name_from_bytes(&name.as_encoded_bytes()[..max])
}

/// The longest run of whole characters from the start of `name` that fits in
/// `max` UTF-16 units.
#[cfg(windows)]
fn truncate_name(name: &OsStr, max: usize) -> OsString {
    let mut used = 0;
    name.to_string_lossy()
        .chars()
        .take_while(|c| {
            used += c.len_utf16();
            used <= max
        })
        .collect::<String>()
        .into()
}

/// Whether `name` names a file directly in the current directory: a single
/// path component, not `.` or `..`, so that a crafted archive cannot have a
/// member written through `../`, an absolute path or a subdirectory.
fn is_plain_file_name(name: &OsStr) -> bool {
    let mut parts = Path::new(name).components();
    matches!(
        (parts.next(), parts.next()),
        (Some(std::path::Component::Normal(_)), None)
    ) && !names_something_else(name)
}

/// Unix has no file names that mean something other than a file.
#[cfg(unix)]
fn names_something_else(_name: &OsStr) -> bool {
    false
}

/// Whether a Windows file name means something other than a file in the
/// directory: `file:stream` names an alternate data stream of `file`, and a
/// device name (`CON`, `NUL`, `COM1`...) opens the device, whatever extension
/// follows it and whatever dots and spaces end it.
#[cfg(windows)]
fn names_something_else(name: &OsStr) -> bool {
    const DEVICES: [&str; 8] = [
        "CON", "PRN", "AUX", "NUL", "CONIN$", "CONOUT$", "COM", "LPT",
    ];
    let bytes = name.as_encoded_bytes();
    if bytes.contains(&b':') {
        return true;
    }
    let stem = bytes.split(|&b| b == b'.').next().unwrap_or_default();
    let stem = String::from_utf8_lossy(stem)
        .trim_end_matches(' ')
        .to_ascii_uppercase();
    DEVICES.iter().any(|&device| match device {
        // COM1-COM9 and LPT1-LPT9, the superscript digits included.
        "COM" | "LPT" => stem.strip_prefix(device).is_some_and(|digit| {
            matches!(
                digit,
                "1" | "2"
                    | "3"
                    | "4"
                    | "5"
                    | "6"
                    | "7"
                    | "8"
                    | "9"
                    | "\u{b9}"
                    | "\u{b2}"
                    | "\u{b3}"
            )
        }),
        _ => stem == device,
    })
}

/// Extract `member` into the current directory. `operand` is the file
/// operand that selected it, if there were file operands: -v names that,
/// and otherwise the file created (POSIX 84516-84519).
fn extract_member(
    member: &ArchiveMember,
    operand: Option<&OsStr>,
    dont_replace: bool,
    verbose: bool,
    allow_truncation: bool,
) -> ArResult<()> {
    // POSIX 84418-84421: extracting a name longer than NAME_MAX is an
    // error by default; -T allows the name to be truncated to fit.
    let name_max = name_max_for_cwd();
    let out_name: OsString = if name_len(&member.name) > name_max {
        if !allow_truncation {
            return Err(format!(
                "{}: {} {} {}",
                member.name.to_string_lossy(),
                gettext("file name too long (limit"),
                name_max,
                gettext(NAME_MAX_UNIT_SUFFIX)
            )
            .into());
        }
        truncate_name(&member.name, name_max)
    } else {
        member.name.clone()
    };

    if !is_plain_file_name(&out_name) {
        return Err(format!(
            "{}: {}",
            member.name.to_string_lossy(),
            gettext("member name is not a file name in the current directory")
        )
        .into());
    }

    let file_path = Path::new(&out_name);
    let mut options = OpenOptions::new();
    options.write(true);
    if dont_replace {
        // -C: create the file only if nothing has the name. Asked of the
        // system in the one call, so that nothing can take the name between
        // a look and the creation, and so that a name which is a symbolic
        // link is taken, wherever the link leads.
        options.create_new(true);
    } else {
        options.create(true).truncate(true);
    }
    let mut file = match options.open(file_path) {
        Ok(file) => file,
        Err(e) if dont_replace && e.kind() == std::io::ErrorKind::AlreadyExists => return Ok(()),
        Err(e) => return Err(io_path_error(file_path, &e)),
    };
    if verbose {
        put_action(b'x', operand.unwrap_or(&out_name))?;
    }
    file.write_all(member.data())
        .map_err(|e| io_path_error(file_path, &e))
}

fn extract_cmd(args: &Args, operands: &Operands) -> ArResult<()> {
    let archive_path = operands.archive;
    let archive = Archive::read_from_file(archive_path)?;

    if operands.files.is_empty() {
        for member in &archive.members {
            extract_member(
                member,
                None,
                args.dont_replace_files,
                args.verbose,
                args.allow_truncation,
            )?;
        }
    } else {
        for file in operands.files {
            if let Some(index) = archive.member_index(file) {
                extract_member(
                    archive.get_member(index),
                    Some(file),
                    args.dont_replace_files,
                    args.verbose,
                    args.allow_truncation,
                )?;
            } else {
                // Reported, and counted as an error; the operands after it
                // are still dealt with.
                diag::error(&not_in_archive(file));
            }
        }
    }

    if args.regenerate_symbol_table {
        archive.save(archive_path)?;
    }

    Ok(())
}

/// The seven mode letters; one of these is the "key" that selects the operation.
const MODE_LETTERS: &[u8] = b"dmpqrtx";

/// Give the traditional key its '-'. The first argument may be written as
/// the option letters alone (`ar cr lib.a x.o`, `ar rcs ...`, `ar t lib.a`),
/// as Makefiles, libtool and automake's archiver probe write it; it means
/// the same letters behind a '-'. A first argument is such a key when it is
/// all letters and one of them is a mode letter.
///
/// Nothing else needs doing here: the options are one flat set, so clap
/// takes them grouped or apart and in any order.
fn canonicalize_args(mut args: Vec<OsString>) -> Vec<OsString> {
    let Some(key) = args.get_mut(1) else {
        return args;
    };
    let letters = key.as_encoded_bytes();
    let is_key = !letters.is_empty()
        && letters.iter().all(u8::is_ascii_alphabetic)
        && letters.iter().any(|c| MODE_LETTERS.contains(c));
    if is_key {
        let mut dashed = OsString::from("-");
        dashed.push(&*key);
        *key = dashed;
    }
    args
}

fn main() {
    diag::init_locale("ar");
    let args = plib::optarg::parse_from::<Args>(plib::optarg::keep_leading_equals::<Args>(
        canonicalize_args(std::env::args_os().collect()),
    ));
    let operands = args
        .operands()
        .unwrap_or_else(|message| usage_error(&message));
    let result = match args.mode.mode() {
        Mode::Delete => delete_cmd(&args, &operands),
        Mode::Move => move_cmd(&args, &operands),
        Mode::Print => print_cmd(&args, &operands),
        Mode::QuickAppend => quick_append_cmd(&args, &operands),
        Mode::Replace => replace_cmd(&args, &operands),
        Mode::List => list_cmd(&args, &operands),
        Mode::Extract => extract_cmd(&args, &operands),
    };
    match result {
        // The system's text for a failed call, without the "(os error N)"
        // Rust appends to it.
        Err(err) => diag::error(&diag::error_text(err.as_ref())),
        // Member contents need not end in a <newline>, and what is left in the
        // line buffer at exit is flushed with its error discarded.
        Ok(()) => {
            diag::flush_stdout();
        }
    }
    std::process::exit(diag::exit_status());
}

#[cfg(test)]
mod tests {
    use super::*;
    use clap::error::ErrorKind;

    /// Parse `words` as ar's arguments, as `main` does.
    fn parse(words: &[&str]) -> Result<Args, clap::Error> {
        let argv = std::iter::once("ar")
            .chain(words.iter().copied())
            .map(OsString::from)
            .collect();
        Args::try_parse_from(canonicalize_args(argv))
    }

    /// The kind of error `words` is refused with, if it is.
    fn refusal(words: &[&str]) -> Option<ErrorKind> {
        parse(words).err().map(|e| e.kind())
    }

    /// The operands of `words`, or the usage error for them.
    fn operands(words: &[&str]) -> Result<(Option<String>, String, Vec<String>), String> {
        let args = parse(words).unwrap_or_else(|e| panic!("{words:?}: {e}"));
        let operands = args.operands()?;
        let text = |s: &OsStr| s.to_string_lossy().into_owned();
        Ok((
            operands.posname.map(text),
            text(operands.archive.as_os_str()),
            operands.files.iter().map(|f| text(f)).collect(),
        ))
    }

    // The conflicts are declared by name; a misspelt one is found here
    // rather than when a user first gives the option.
    #[test]
    fn the_option_definitions_are_consistent() {
        Args::command().debug_assert();
    }

    // XBD 12.2, Guidelines 5 and 11: options may be grouped behind one '-'
    // and given in any order. The mode used to have to come first.
    #[test]
    fn options_are_taken_in_any_order_and_grouping() {
        for words in [
            &["-t", "-v", "a"][..],
            &["-v", "-t", "a"],
            &["-tv", "a"],
            &["-vt", "a"],
            &["tv", "a"],
            &["vt", "a"],
            &["-t", "a", "-v"],
            &["a", "-t", "-v"],
        ] {
            let args = parse(words).unwrap_or_else(|e| panic!("{words:?}: {e}"));
            assert!(args.mode.list && args.verbose, "{words:?}");
            assert_eq!(args.operands, ["a"], "{words:?}");
        }
        for words in [
            &["-r", "-c", "-u", "-v", "a", "f"][..],
            &["-c", "-r", "-v", "-u", "a", "f"],
            &["-v", "-u", "-c", "-r", "a", "f"],
            &["-cruv", "a", "f"],
            &["cruv", "a", "f"],
            &["-vucr", "a", "f"],
        ] {
            let args = parse(words).unwrap_or_else(|e| panic!("{words:?}: {e}"));
            assert!(args.mode.replace, "{words:?}");
            assert!(
                args.no_create_message && args.update_if_not_newer && args.verbose,
                "{words:?}"
            );
            assert_eq!(args.operands, ["a", "f"], "{words:?}");
        }
    }

    // The key without its '-', as build systems write it.
    #[test]
    fn the_traditional_key_needs_no_hyphen() {
        for (key, mode) in [
            ("cr", "r"),
            ("rcs", "r"),
            ("cru", "r"),
            ("cq", "q"),
            ("t", "t"),
        ] {
            let args = parse(&[key, "lib.a", "x.o"]).unwrap_or_else(|e| panic!("{key}: {e}"));
            assert_eq!(args.mode.replace, mode == "r", "{key}");
            assert_eq!(args.mode.quick_append, mode == "q", "{key}");
            assert_eq!(args.mode.list, mode == "t", "{key}");
        }
        // A first word that is not all letters, or has no mode letter, is
        // an operand, and the mode is then missing.
        assert_eq!(
            refusal(&["lib.a", "x.o"]),
            Some(ErrorKind::MissingRequiredArgument)
        );
        assert_eq!(
            refusal(&["cv", "lib.a"]),
            Some(ErrorKind::MissingRequiredArgument)
        );
    }

    // -a, -b and -i take the first operand as the posname.
    #[test]
    fn operands_are_posname_archive_files() {
        assert_eq!(
            operands(&["-t", "arc", "f1", "f2"]),
            Ok((None, "arc".into(), vec!["f1".into(), "f2".into()]))
        );
        for words in [
            &["-r", "-a", "pos", "arc", "f"][..],
            &["-ra", "pos", "arc", "f"],
            &["-r", "-b", "pos", "arc", "f"],
            &["-ri", "pos", "arc", "f"],
            &["rav", "pos", "arc", "f"],
            &["-m", "-a", "pos", "arc", "f"],
            &["-mb", "pos", "arc", "f"],
        ] {
            assert_eq!(
                operands(words),
                Ok((Some("pos".into()), "arc".into(), vec!["f".into()])),
                "{words:?}"
            );
        }
        assert_eq!(
            operands(&["-m", "-a", "pos", "arc"]),
            Ok((Some("pos".into()), "arc".into(), vec![]))
        );
    }

    // An operand the options call for and the command line lacks is a usage
    // error -- for every mode. `ar -m` used to index an empty list.
    #[test]
    fn a_missing_operand_is_a_usage_error() {
        for mode in ["-d", "-m", "-p", "-q", "-r", "-t", "-x"] {
            assert_eq!(
                operands(&[mode]),
                Err("missing archive operand".to_string()),
                "{mode}"
            );
        }
        for words in [&["-r", "-a"][..], &["-m", "-b"], &["-m", "-i"]] {
            assert_eq!(
                operands(words),
                Err("missing posname operand".to_string()),
                "{words:?}"
            );
        }
        assert_eq!(
            operands(&["-r", "-a", "pos"]),
            Err("missing archive operand".to_string())
        );
        // -r wants a file; the other modes do without.
        assert_eq!(
            operands(&["-r", "arc"]),
            Err("no file operands specified".to_string())
        );
        assert_eq!(
            operands(&["-r", "-a", "pos", "arc"]),
            Err("no file operands specified".to_string())
        );
        for mode in ["-d", "-m", "-p", "-q", "-t", "-x"] {
            assert_eq!(operands(&[mode, "arc"]), Ok((None, "arc".into(), vec![])));
        }
    }

    #[test]
    fn exactly_one_mode_is_given() {
        assert_eq!(
            refusal(&["-v", "arc"]),
            Some(ErrorKind::MissingRequiredArgument)
        );
        assert_eq!(refusal(&[]), Some(ErrorKind::MissingRequiredArgument));
        for words in [
            &["-d", "-t", "arc"][..],
            &["-rx", "arc", "f"],
            &["-tt", "arc"],
        ] {
            assert_eq!(
                refusal(words),
                Some(ErrorKind::ArgumentConflict),
                "{words:?}"
            );
        }
    }

    // Each mode takes the modifiers of its POSIX synopsis (and -s with -q
    // and -r, for `ar rcs`), and refuses the rest.
    #[test]
    fn each_mode_takes_its_own_modifiers() {
        let allowed = [
            ('d', "v"),
            ('m', "vabi"),
            ('p', "vs"),
            ('q', "csv"),
            ('r', "csuvabi"),
            ('t', "vs"),
            ('x', "vsCT"),
        ];
        for (mode, modifiers) in allowed {
            for modifier in "abicCsTuv".chars() {
                let words = [format!("-{mode}"), format!("-{modifier}")];
                let words = [&words[0], &words[1], "pos", "arc", "f"];
                let expected =
                    (!modifiers.contains(modifier)).then_some(ErrorKind::ArgumentConflict);
                assert_eq!(refusal(&words), expected, "-{mode} -{modifier}");
            }
        }
        // -a and -b (or -i) are one choice.
        for words in [
            &["-r", "-a", "-b", "p", "arc", "f"][..],
            &["-mai", "p", "arc", "f"],
        ] {
            assert_eq!(
                refusal(words),
                Some(ErrorKind::ArgumentConflict),
                "{words:?}"
            );
        }
    }
}
