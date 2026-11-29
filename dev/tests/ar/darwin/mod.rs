//
// Copyright (c) 2026 Jeff Garzik
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//

//! ar and the Darwin archive layout, which an archive holding a Mach-O
//! object is written in: Apple's linker reads no other.
//!
//! The fixtures beside this file are four small Mach-O objects and the
//! archives `llvm-ar --format=darwin` made of them (`generate.sh`). They are
//! read as files, so the tests run the same on every host and need neither
//! a Mach-O compiler nor llvm-ar.

use super::ar_in_ok;
use std::fs;
use std::path::Path;

const ONE: &[u8] = include_bytes!("one.o");
const TWO: &[u8] = include_bytes!("two.o");
const NOSYM: &[u8] = include_bytes!("nosym.o");
const KINDS: &[u8] = include_bytes!("kinds.o");
const MIX_ARCHIVE: &[u8] = include_bytes!("mix.correct.a");
const NOSYM_ARCHIVE: &[u8] = include_bytes!("nosym.correct.a");
const KINDS_ARCHIVE: &[u8] = include_bytes!("kinds.correct.a");

/// The members of `mix.correct.a`, in order.
const MIX_MEMBERS: [&str; 5] = ["one.o", "t3.txt", "two.o", "t8.txt", "t0.txt"];

/// A directory holding the fixture objects and the three text files, under
/// the names they have as archive members.
fn fixture_dir() -> plib::tmp::TempDir {
    let dir = plib::tmp::TempDir::new().unwrap();
    for (name, data) in [
        ("one.o", ONE),
        ("two.o", TWO),
        ("nosym.o", NOSYM),
        ("kinds.o", KINDS),
        ("t3.txt", b"abc"),
        ("t8.txt", b"12345678"),
        ("t0.txt", b""),
    ] {
        fs::write(dir.path().join(name), data).unwrap();
    }
    dir
}

/// The offset of every member header of the Darwin archive `archive`, the
/// symbol table's first. A Darwin member's recorded size is all there is
/// between its header and the next.
fn header_offsets(archive: &[u8]) -> Vec<usize> {
    assert_eq!(&archive[..8], b"!<arch>\n");
    let mut offsets = Vec::new();
    let mut at = 8;
    while at < archive.len() {
        assert_eq!(&archive[at + 58..at + 60], b"`\n", "header at {at}");
        offsets.push(at);
        let size = std::str::from_utf8(&archive[at + 48..at + 58]).unwrap();
        at += 60 + size.trim_end().parse::<usize>().unwrap();
    }
    assert_eq!(at, archive.len());
    offsets
}

/// `archive` with the date, user ID, group ID and mode of every header
/// blanked. Those are the file's own when ar adds it and zeros in the
/// reference archives, which llvm-ar wrote in its deterministic mode;
/// everything else is the layout, and must agree.
fn without_metadata(archive: &[u8]) -> Vec<u8> {
    let mut masked = archive.to_vec();
    for at in header_offsets(archive) {
        masked[at + 16..at + 48].fill(b'.');
    }
    masked
}

fn archive_in(dir: &Path, name: &str) -> Vec<u8> {
    fs::read(dir.join(name)).unwrap()
}

// The archives ar builds from Mach-O objects are, metadata aside, the bytes
// llvm-ar writes: names in front of the data, eight-byte alignment, and the
// "__.SYMDEF" table -- with a text member among the objects, with an object
// that exports nothing, and with common, hidden and weak symbols, which the
// table lists, beside an undefined one, which it does not.
#[test]
fn darwin_archive_matches_llvm_ar() {
    let dir = fixture_dir();
    for (archive, members, reference) in [
        ("mix.a", &MIX_MEMBERS[..], MIX_ARCHIVE),
        ("nosym.a", &["nosym.o"][..], NOSYM_ARCHIVE),
        ("kinds.a", &["kinds.o"][..], KINDS_ARCHIVE),
    ] {
        let mut args = vec!["-rc", archive];
        args.extend(members);
        ar_in_ok(dir.path(), &args);
        let written = archive_in(dir.path(), archive);
        assert_eq!(
            without_metadata(&written),
            without_metadata(reference),
            "{archive}"
        );
    }
}

// The archive reads back as a BSD one, with its members' names and data,
// and each symbol of its table leads to the member that defines it.
#[test]
fn darwin_archive_reads_back() {
    let dir = fixture_dir();
    let mut args = vec!["-rc", "mix.a"];
    args.extend(MIX_MEMBERS);
    ar_in_ok(dir.path(), &args);
    let bytes = archive_in(dir.path(), "mix.a");

    let archive = object::read::archive::ArchiveFile::parse(&*bytes).unwrap();
    assert_eq!(archive.kind(), object::read::archive::ArchiveKind::Bsd);
    let members: Vec<_> = archive.members().map(|m| m.unwrap()).collect();
    let names: Vec<_> = members
        .iter()
        .map(|m| String::from_utf8_lossy(m.name()).into_owned())
        .collect();
    assert_eq!(names, MIX_MEMBERS);
    assert_eq!(members[0].data(&*bytes).unwrap(), ONE);
    assert_eq!(members[2].data(&*bytes).unwrap(), TWO);

    let mut index = Vec::new();
    for symbol in archive.symbols().unwrap().expect("a symbol table") {
        let symbol = symbol.unwrap();
        let member = archive.member(symbol.offset()).unwrap();
        index.push((
            String::from_utf8_lossy(symbol.name()).into_owned(),
            String::from_utf8_lossy(member.name()).into_owned(),
        ));
    }
    index.sort();
    let expected = [
        ("_one_data", "one.o"),
        ("_one_fn", "one.o"),
        ("_two_fn", "two.o"),
    ]
    .map(|(symbol, member)| (symbol.to_string(), member.to_string()));
    assert_eq!(index, expected);

    assert_eq!(
        ar_in_ok(dir.path(), &["-t", "mix.a"]),
        b"one.o\nt3.txt\ntwo.o\nt8.txt\nt0.txt\n"
    );
}

// An archive in the layout keeps it: replacing every member with itself
// changes no byte, and the archive is still a Darwin one after its objects
// are deleted and a text file added.
#[test]
fn darwin_layout_is_kept() {
    let dir = fixture_dir();
    let mut args = vec!["-rc", "mix.a"];
    args.extend(MIX_MEMBERS);
    ar_in_ok(dir.path(), &args);
    let first = archive_in(dir.path(), "mix.a");

    args[0] = "-r";
    ar_in_ok(dir.path(), &args);
    assert_eq!(archive_in(dir.path(), "mix.a"), first);

    ar_in_ok(dir.path(), &["-d", "mix.a", "one.o", "two.o"]);
    fs::write(dir.path().join("more.txt"), "more").unwrap();
    ar_in_ok(dir.path(), &["-q", "mix.a", "more.txt"]);
    let rewritten = archive_in(dir.path(), "mix.a");
    for at in header_offsets(&rewritten) {
        assert_eq!(&rewritten[at..at + 3], b"#1/", "header at {at}");
    }
    assert_eq!(
        ar_in_ok(dir.path(), &["-t", "mix.a"]),
        b"t3.txt\nt8.txt\nt0.txt\nmore.txt\n"
    );
}

// A Darwin member is stored padded with newlines to eight bytes, and the
// padding is part of it: a file whose size is not such a multiple is read
// back with the newlines. A size that is one, or zero, is unchanged.
#[test]
fn darwin_member_comes_back_padded_to_eight_bytes() {
    let dir = fixture_dir();
    let mut args = vec!["-rc", "mix.a"];
    args.extend(MIX_MEMBERS);
    ar_in_ok(dir.path(), &args);

    assert_eq!(
        ar_in_ok(dir.path(), &["-p", "mix.a", "t3.txt"]),
        b"abc\n\n\n\n\n"
    );
    assert_eq!(
        ar_in_ok(dir.path(), &["-p", "mix.a", "t8.txt"]),
        b"12345678"
    );
    assert_eq!(ar_in_ok(dir.path(), &["-p", "mix.a", "t0.txt"]), b"");
    assert_eq!(ar_in_ok(dir.path(), &["-p", "mix.a", "one.o"]), ONE);
}

// An archive llvm-ar wrote in the layout is read like any other.
#[test]
fn llvm_ar_darwin_archive_is_read() {
    let dir = fixture_dir();
    fs::write(dir.path().join("ref.a"), MIX_ARCHIVE).unwrap();
    assert_eq!(
        ar_in_ok(dir.path(), &["-t", "ref.a"]),
        b"one.o\nt3.txt\ntwo.o\nt8.txt\nt0.txt\n"
    );
    assert_eq!(ar_in_ok(dir.path(), &["-p", "ref.a", "two.o"]), TWO);
}

// The layout follows the members and not the host: an archive with no
// Mach-O object in it is a System V one, on macOS as elsewhere.
#[test]
fn archive_without_a_macho_object_is_system_v() {
    let dir = fixture_dir();
    ar_in_ok(dir.path(), &["-rc", "text.a", "t3.txt", "t8.txt"]);
    let bytes = archive_in(dir.path(), "text.a");
    // The first member's header follows the magic, its name ended by a
    // '/' as System V has it, and the data is as it was: nothing appended.
    assert!(bytes.starts_with(b"!<arch>\nt3.txt/ "));
    assert_eq!(ar_in_ok(dir.path(), &["-p", "text.a", "t3.txt"]), b"abc");

    // Adding a Mach-O object makes it a Darwin archive.
    ar_in_ok(dir.path(), &["-q", "text.a", "one.o"]);
    let bytes = archive_in(dir.path(), "text.a");
    let archive = object::read::archive::ArchiveFile::parse(&*bytes).unwrap();
    assert_eq!(archive.kind(), object::read::archive::ArchiveKind::Bsd);
}

// On macOS itself: an archive of an object the system's compiler made is
// one its linker links against. The System V layout it used to be written
// in was refused ("archive member '/' not a mach-o file").
#[cfg(target_os = "macos")]
#[test]
fn darwin_archive_links() {
    let dir = plib::tmp::TempDir::new().unwrap();
    fs::write(
        dir.path().join("f.c"),
        "int ar_test_value(void) { return 42; }\n",
    )
    .unwrap();
    fs::write(
        dir.path().join("m.c"),
        "int ar_test_value(void);\nint main(void) { return ar_test_value() == 42 ? 0 : 1; }\n",
    )
    .unwrap();
    let cc = |args: &[&str]| {
        let out = crate::c_compiler()
            .args(args)
            .current_dir(dir.path())
            .output()
            .expect("cc");
        assert!(
            out.status.success(),
            "cc {args:?}: {}",
            String::from_utf8_lossy(&out.stderr)
        );
    };
    cc(&["-c", "f.c", "m.c"]);
    ar_in_ok(dir.path(), &["-rc", "libf.a", "f.o"]);
    cc(&["-o", "m", "m.o", "libf.a"]);
    let run = std::process::Command::new(dir.path().join("m"))
        .status()
        .expect("run the linked program");
    assert!(run.success());
}

// strip rewrites a System V archive, stripping its ELF members and leaving
// the others as they are. An object it leaves alone is still an object, and
// the symbol table it regenerates lists that member's symbols: they used to
// be dropped, and the archive could no longer be linked against.
#[test]
fn strip_keeps_the_index_of_a_macho_member_in_a_system_v_archive() {
    let dir = plib::tmp::TempDir::new().unwrap();
    let path = dir.path().join("sysv.a");
    {
        let file = fs::File::create(&path).unwrap();
        let mut builder = ar::GnuBuilder::new(file, vec![b"one.o".to_vec()]);
        let header = ar::Header::new(b"one.o".to_vec(), ONE.len() as u64);
        builder.append(&header, ONE).unwrap();
    }
    let strip = std::process::Command::new(env!("CARGO_BIN_EXE_strip"))
        .arg(&path)
        .output()
        .expect("run strip");
    assert!(
        strip.status.success(),
        "{}",
        String::from_utf8_lossy(&strip.stderr)
    );

    let bytes = fs::read(&path).unwrap();
    let archive = object::read::archive::ArchiveFile::parse(&*bytes).unwrap();
    assert_eq!(archive.kind(), object::read::archive::ArchiveKind::Gnu);
    let mut index: Vec<String> = archive
        .symbols()
        .unwrap()
        .expect("a symbol table")
        .map(|s| String::from_utf8_lossy(s.unwrap().name()).into_owned())
        .collect();
    index.sort();
    assert_eq!(index, ["_one_data", "_one_fn"]);
    let member = archive.members().next().unwrap().unwrap();
    assert_eq!(member.data(&*bytes).unwrap(), ONE);
}
