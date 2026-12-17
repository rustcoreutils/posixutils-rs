//
// Copyright (c) 2024-2026 Jeff Garzik
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//

mod ar;
mod lex;
mod strip;
mod yacc;

use object::{Object, ObjectSection, ObjectSymbol};
use plib::testing::{run_test, TestPlan};
use std::fs;
use std::path::{Path, PathBuf};
use std::process::Command;

/// The C compiler the tests build fixtures and generated code with: `$CC`,
/// else `cc`, or on Windows, which has no `cc`, MinGW's `gcc`.
pub fn c_compiler() -> Command {
    let default = if cfg!(windows) { "gcc" } else { "cc" };
    Command::new(std::env::var_os("CC").unwrap_or_else(|| default.into()))
}

/// The path of the program `stem` a compiler writes in `dir`: Windows
/// programs end in `.exe`.
pub fn exe_path(dir: &Path, stem: &str) -> PathBuf {
    dir.join(format!("{stem}{}", std::env::consts::EXE_SUFFIX))
}

/// What a compiled C program wrote as text. A Windows C runtime writes each
/// newline of a text stream as CR LF; the tests compare newlines.
pub fn program_text(bytes: &[u8]) -> String {
    let text = String::from_utf8_lossy(bytes);
    if cfg!(windows) {
        text.replace("\r\n", "\n")
    } else {
        text.into_owned()
    }
}

fn strip_file(path: &str, previous_contents: &[u8]) -> Vec<u8> {
    run_test(TestPlan {
        cmd: "strip".to_string(),
        args: vec![path.to_string()],
        stdin_data: "".to_string(),
        expected_out: "".to_string(),
        expected_err: "".to_string(),
        expected_exit_code: 0,
    });
    let result = fs::read(path).expect("could not open result file");
    fs::write(path, previous_contents).expect("could not reset result file");
    result
}

fn strings_test(args: &[&str], stdout: &str) {
    strings_test_env(args, &[], stdout);
}

/// Like `strings_test` but injects per-invocation env vars into the spawned
/// `strings` subprocess. Used to pin `LC_CTYPE` for tests where the expected
/// output depends on `iswprint(3)`'s behavior (which differs between glibc
/// and Darwin for Latin-1 supplement codepoints). Goes through
/// `run_test_base_with_env` to avoid the racy `std::env::set_var` pattern.
fn strings_test_env(args: &[&str], env_vars: &[(&str, &str)], stdout: &str) {
    let args_v: Vec<String> = args.iter().map(|s| s.to_string()).collect();
    let output = plib::testing::run_test_base_with_env("strings", &args_v, b"", env_vars);
    assert_eq!(String::from_utf8_lossy(&output.stdout), stdout);
    assert_eq!(String::from_utf8_lossy(&output.stderr), "");
    assert_eq!(output.status.code(), Some(0));
    assert!(output.status.success());
}

#[test]
fn test_strip_stripped_elf_is_valid_elf() {
    let stripped = strip_file(
        "tests/strip/stripped_elf_is_valid_elf.o",
        include_bytes!("strip/stripped_elf_is_valid_elf.o"),
    );
    object::read::elf::ElfFile64::<object::Endianness>::parse(&*stripped).expect("invalid ELF");
}

#[test]
fn test_strip_stripped_archive_contains_valid_elf_members() {
    let stripped = strip_file(
        "tests/strip/stripped_archive_contains_valid_elf_members.a",
        include_bytes!("strip/stripped_archive_contains_valid_elf_members.a"),
    );
    let archive = object::read::archive::ArchiveFile::parse(&*stripped).unwrap();
    for member in archive.members() {
        let member = member.unwrap();
        object::read::elf::ElfFile64::<object::Endianness>::parse(
            member.data(&*stripped).expect("could not read member data"),
        )
        .expect("invalid ELF");
    }
}

#[test]
fn test_strip_keeps_symbols_in_relocatable() {
    // #ST4: a relocatable object (.o) must remain linkable, so stripping keeps
    // its symbol table (only debug info is removed). Previously this test
    // pinned the over-aggressive removal of all non-section symbols.
    let stripped = strip_file(
        "tests/strip/remove_all_non_section_symbols.o",
        include_bytes!("strip/remove_all_non_section_symbols.o"),
    );
    let elf = object::read::elf::ElfFile64::<object::Endianness>::parse(&*stripped).unwrap();
    let non_section = elf
        .symbols()
        .filter(|s| s.kind() != object::SymbolKind::Section)
        .count();
    assert!(
        non_section > 0,
        "a stripped .o must retain its (non-section) symbols to stay linkable"
    );
}

#[test]
fn test_strip_keeps_relocations_in_relocatable() {
    // #ST4: relocations must be preserved on a relocatable object, else it
    // becomes unlinkable. Previously this test pinned their removal.
    let stripped = strip_file(
        "tests/strip/remove_all_relocations.o",
        include_bytes!("strip/remove_all_relocations.o"),
    );
    let elf = object::read::elf::ElfFile64::<object::Endianness>::parse(&*stripped).unwrap();
    let total_relocs: usize = elf.sections().map(|s| s.relocations().count()).sum();
    assert!(
        total_relocs > 0,
        "a stripped .o must retain its relocations to stay linkable"
    );
}

// ELF-specific: cc produces Mach-O on macOS, which strip (intentionally) does
// not support, so this test only runs on Linux.
#[cfg(target_os = "linux")]
#[test]
fn test_strip_executable_removes_symtab() {
    // The aggressive path still applies to executables (ET_EXEC): the symbol
    // table is removed. Build a non-PIE executable so there is no .rela.dyn to
    // confuse the check, strip it, and confirm .symtab is gone.
    let dir = plib::tmp::TempDir::new().unwrap();
    let src = dir.path().join("a.c");
    let exe = dir.path().join("a.out");
    fs::write(&src, "int main(void){return 0;}\n").unwrap();
    let built = c_compiler()
        .args([
            "-no-pie",
            "-o",
            exe.to_str().unwrap(),
            src.to_str().unwrap(),
        ])
        .status()
        .expect("failed to run cc");
    assert!(built.success(), "cc must build the executable");

    let out = std::process::Command::new(env!("CARGO_BIN_EXE_strip"))
        .arg(&exe)
        .output()
        .expect("failed to run strip");
    assert!(
        out.status.success(),
        "strip failed: {}",
        String::from_utf8_lossy(&out.stderr)
    );

    let bytes = fs::read(&exe).unwrap();
    let elf = object::read::elf::ElfFile64::<object::Endianness>::parse(&*bytes)
        .expect("stripped executable must still be a valid ELF");
    assert!(
        elf.section_by_name(".symtab").is_none(),
        "an executable's .symtab must be stripped"
    );
}

// ELF/GNU-ar specific: on macOS cc emits Mach-O and `ar` writes the BSD format,
// so this exercises behavior that only applies on Linux.
#[cfg(target_os = "linux")]
#[test]
fn test_strip_preserves_non_elf_archive_members() {
    // #ST1: a non-ELF archive member must survive stripping unmodified rather
    // than being silently dropped.
    let dir = plib::tmp::TempDir::new().unwrap();
    let cpath = dir.path().join("o.c");
    let opath = dir.path().join("o.o");
    fs::write(&cpath, "int f(void){return 1;}\n").unwrap();
    assert!(c_compiler()
        .args(["-c", "-o", opath.to_str().unwrap(), cpath.to_str().unwrap()])
        .status()
        .expect("cc")
        .success());
    let txt = dir.path().join("readme.txt");
    fs::write(&txt, "hello not an object\n").unwrap();
    let arc = dir.path().join("mixed.a");
    assert!(std::process::Command::new("ar")
        .args([
            "rc",
            arc.to_str().unwrap(),
            opath.to_str().unwrap(),
            txt.to_str().unwrap()
        ])
        .status()
        .expect("ar")
        .success());

    let out = std::process::Command::new(env!("CARGO_BIN_EXE_strip"))
        .arg(&arc)
        .output()
        .expect("failed to run strip");
    assert!(
        out.status.success(),
        "strip failed: {}",
        String::from_utf8_lossy(&out.stderr)
    );

    let bytes = fs::read(&arc).unwrap();
    let archive = object::read::archive::ArchiveFile::parse(&*bytes).unwrap();
    let mut names = Vec::new();
    let mut text_data = None;
    for m in archive.members() {
        let m = m.unwrap();
        let name = String::from_utf8_lossy(m.name()).to_string();
        if name == "readme.txt" {
            text_data = Some(m.data(&*bytes).unwrap().to_vec());
        }
        names.push(name);
    }
    assert!(
        names.iter().any(|n| n == "o.o"),
        "ELF member must remain, got {:?}",
        names
    );
    assert_eq!(
        text_data.as_deref(),
        Some(b"hello not an object\n".as_slice()),
        "non-ELF member must be preserved unmodified, got members {:?}",
        names
    );
}

#[cfg(target_os = "linux")]
#[test]
fn test_strip_preserves_long_archive_member_names() {
    // #ST10: a member name longer than the 16-byte header field must be
    // written to a System V "//" string table, not truncated. The `ar` crate
    // resolves long names on read, so truncating on write silently renamed
    // the member and produced an archive the linker could not match.
    const LONG: &str = "a_very_long_member_name.o";
    assert!(LONG.len() > 16, "fixture name must exceed the header field");

    let dir = plib::tmp::TempDir::new().unwrap();
    let cpath = dir.path().join("s.c");
    let opath = dir.path().join(LONG);
    fs::write(&cpath, "int a_symbol_here(void){return 1;}\n").unwrap();
    assert!(c_compiler()
        .args(["-c", "-o", opath.to_str().unwrap(), cpath.to_str().unwrap()])
        .status()
        .expect("cc")
        .success());

    let arc = dir.path().join("lib.a");
    assert!(std::process::Command::new(env!("CARGO_BIN_EXE_ar"))
        .args(["-r", "-c", arc.to_str().unwrap(), opath.to_str().unwrap()])
        .status()
        .expect("ar")
        .success());

    let out = std::process::Command::new(env!("CARGO_BIN_EXE_strip"))
        .arg(&arc)
        .output()
        .expect("failed to run strip");
    assert!(
        out.status.success(),
        "strip failed: {}",
        String::from_utf8_lossy(&out.stderr)
    );

    let bytes = fs::read(&arc).unwrap();
    let archive = object::read::archive::ArchiveFile::parse(&*bytes)
        .expect("stripped archive must still parse");
    let names: Vec<String> = archive
        .members()
        .map(|m| String::from_utf8_lossy(m.unwrap().name()).to_string())
        .collect();
    assert!(
        names.iter().any(|n| n == LONG),
        "long member name must survive stripping intact, got {:?}",
        names
    );
}

#[test]
fn test_strip_rejects_bsd_variant_archive() {
    // #ST11: `!<arch>\n` is shared by the System V and BSD layouts. Our writer
    // only speaks System V, so a BSD archive (the macOS default) must be
    // refused rather than silently rewritten into a malformed hybrid.
    let dir = plib::tmp::TempDir::new().unwrap();
    let arc = dir.path().join("bsd.a");

    // Minimal BSD archive: the `#1/<len>` header form stores the member name
    // inline, immediately after the header, and counts it in the size field.
    let name = b"a_long_bsd_member_name.o";
    let mut padded_name = name.to_vec();
    while !padded_name.len().is_multiple_of(8) {
        padded_name.push(0);
    }
    let payload = b"\x7fELF fake object payload";

    let mut header = Vec::new();
    header.extend_from_slice(format!("#1/{}", padded_name.len()).as_bytes());
    header.resize(16, b' ');
    let field = |v: String, n: usize| {
        let mut f = v.into_bytes();
        f.resize(n, b' ');
        f
    };
    header.extend(field("0".into(), 12)); // mtime
    header.extend(field("0".into(), 6)); // uid
    header.extend(field("0".into(), 6)); // gid
    header.extend(field("100644".into(), 8)); // mode
    header.extend(field((padded_name.len() + payload.len()).to_string(), 10));
    header.extend_from_slice(b"`\n");
    assert_eq!(header.len(), 60, "archive member header must be 60 bytes");

    let mut bytes = b"!<arch>\n".to_vec();
    bytes.extend_from_slice(&header);
    bytes.extend_from_slice(&padded_name);
    bytes.extend_from_slice(payload);
    fs::write(&arc, &bytes).unwrap();

    let out = std::process::Command::new(env!("CARGO_BIN_EXE_strip"))
        .arg(&arc)
        .output()
        .expect("failed to run strip");
    assert!(
        !out.status.success(),
        "strip must reject a BSD-variant archive rather than corrupt it"
    );
    let err = String::from_utf8_lossy(&out.stderr);
    assert!(
        err.contains("BSD"),
        "diagnostic must name the unsupported variant: {}",
        err
    );
    // The input must be left untouched by a refused run.
    assert_eq!(
        fs::read(&arc).unwrap(),
        bytes,
        "a refused archive must not be modified"
    );
}

#[test]
fn test_strip_removes_all_debug_sections() {
    const DEBUG_SECTIONS: [&[u8]; 7] = [
        b".debug",
        b".gnu.debuglto_.debug_",
        b".gnu.linkonce.wi.",
        b".zdebug",
        b".line",
        b".stab",
        b".gdb_index",
    ];
    let stripped = strip_file(
        "tests/strip/remove_all_debug_sections.o",
        include_bytes!("strip/remove_all_debug_sections.o"),
    );
    let elf = object::read::elf::ElfFile64::<object::Endianness>::parse(&*stripped).unwrap();
    for section in elf.sections() {
        for debug_section in &DEBUG_SECTIONS {
            assert!(!section.name_bytes().unwrap().starts_with(debug_section));
        }
    }
}

#[test]
fn test_strip_rejects_unsupported_format() {
    // #ST3: a non-ELF, non-archive file is rejected with a clear non-zero exit.
    let dir = plib::tmp::TempDir::new().unwrap();
    let f = dir.path().join("plain.txt");
    fs::write(&f, "not an object file\n").unwrap();
    let out = std::process::Command::new(env!("CARGO_BIN_EXE_strip"))
        .arg(&f)
        .output()
        .expect("failed to run strip");
    assert!(
        !out.status.success(),
        "strip must reject an unsupported format"
    );
    assert!(
        String::from_utf8_lossy(&out.stderr).contains("unsupported file format"),
        "diagnostic should name the limitation: {}",
        String::from_utf8_lossy(&out.stderr)
    );
}

#[test]
fn test_strip_requires_operand() {
    // #ST7: at least one file operand is required.
    let out = std::process::Command::new(env!("CARGO_BIN_EXE_strip"))
        .output()
        .expect("failed to run strip");
    assert!(!out.status.success(), "strip with no operand must fail");
}

#[test]
fn test_strings_empty_file() {
    strings_test(&["tests/strings/empty.txt"], "");
}

#[test]
fn test_strings_print_one() {
    strings_test(
        &["tests/strings/one.txt"],
        include_str!("strings/one.correct.txt"),
    );
}

#[test]
fn test_strings_print_multiple() {
    strings_test(
        &["tests/strings/multiple.bin"],
        include_str!("strings/multiple.correct.txt"),
    );
}

#[test]
fn test_strings_utf8_file() {
    // POSIX-style locale name (the bare "UTF-8" used historically isn't a
    // valid locale on glibc and silently falls back to "C"; C.UTF-8 is
    // universally available since glibc 2.35 / FreeBSD 11).
    strings_test_env(
        &["tests/strings/utf8.bin"],
        &[("LC_CTYPE", "C.UTF-8")],
        include_str!("strings/utf8.correct.txt"),
    );
}

#[test]
fn test_strings_offsets_are_file_relative_for_objects() {
    // #S10: POSIX strings, STDOUT, defines -t's offset as "from the start of
    // the file". Scanning an object file section-by-section previously
    // restarted the count at 0 for every section, so offsets were
    // section-relative. Self-validating: each reported offset must actually
    // locate that string in the file, which pins the property without
    // hardcoding numbers.
    let path = "tests/strings/object.o";
    let bytes = fs::read(path).expect("object fixture");
    let args = vec!["-t".to_string(), "d".to_string(), path.to_string()];
    let out = plib::testing::run_test_base_with_env(
        "strings",
        &args,
        b"",
        &[("LC_CTYPE", "C"), ("LC_ALL", "C"), ("LANG", "C")],
    );
    assert!(out.status.success());
    let stdout = String::from_utf8_lossy(&out.stdout);
    let mut checked = 0;
    for line in stdout.lines() {
        let (off, text) = line
            .split_once(' ')
            .expect("`-t d` emits \"<offset> <string>\"");
        let off: usize = off.parse().expect("offset must be decimal");
        assert!(
            off + text.len() <= bytes.len(),
            "offset {} for {:?} runs past the {}-byte file",
            off,
            text,
            bytes.len()
        );
        assert_eq!(
            &bytes[off..off + text.len()],
            text.as_bytes(),
            "offset {} does not locate {:?} in the file (section-relative?)",
            off,
            text
        );
        checked += 1;
    }
    assert!(checked > 1, "fixture should yield several strings");
}

#[test]
fn test_strings_minimum_length_counts_characters_not_bytes() {
    // #S9: POSIX strings, DESCRIPTION, counts printable *characters*. Three
    // multi-byte characters span nine bytes, so a byte-based comparison wrongly
    // cleared a `-n 4` threshold. GNU strings prints nothing here.
    let dir = plib::tmp::TempDir::new().unwrap();
    let f = dir.path().join("mb.bin");
    // Three EURO SIGNs (U+20AC): 3 characters, 9 bytes.
    fs::write(&f, "\u{20ac}\u{20ac}\u{20ac}\n").unwrap();

    let args = vec!["-n".to_string(), "4".to_string(), f.display().to_string()];
    let out = plib::testing::run_test_base_with_env(
        "strings",
        &args,
        b"",
        &[("LC_CTYPE", "C.UTF-8"), ("LC_ALL", "C.UTF-8")],
    );
    assert!(out.status.success());
    assert_eq!(
        String::from_utf8_lossy(&out.stdout),
        "",
        "a 3-character run must not satisfy -n 4 even though it spans 9 bytes"
    );

    // ...and four of them must still print, proving the threshold still works.
    fs::write(&f, "\u{20ac}\u{20ac}\u{20ac}\u{20ac}\n").unwrap();
    let out = plib::testing::run_test_base_with_env(
        "strings",
        &args,
        b"",
        &[("LC_CTYPE", "C.UTF-8"), ("LC_ALL", "C.UTF-8")],
    );
    assert_eq!(
        String::from_utf8_lossy(&out.stdout),
        "\u{20ac}\u{20ac}\u{20ac}\u{20ac}\n"
    );
}

#[test]
fn test_strings_newline_terminates_a_string() {
    // #S2: POSIX strings, DESCRIPTION -- a printable string is terminated by
    // <newline> or NUL. The audit flagged that no fixture contained an embedded
    // newline, so nothing pinned this behavior.
    let dir = plib::tmp::TempDir::new().unwrap();
    let f = dir.path().join("nl.bin");
    fs::write(&f, b"abcd\nefgh\nijkl\n").unwrap();

    let args = vec![f.display().to_string()];
    let out = plib::testing::run_test_base_with_env(
        "strings",
        &args,
        b"",
        &[("LC_CTYPE", "C"), ("LC_ALL", "C")],
    );
    assert!(out.status.success());
    assert_eq!(
        String::from_utf8_lossy(&out.stdout),
        "abcd\nefgh\nijkl\n",
        "each newline must end the current string rather than be absorbed into it"
    );
}

#[test]
fn test_strings_object_file() {
    // Pin LC_CTYPE so iswprint behavior is identical on glibc and Darwin.
    // The object file contains valid-UTF-8 Latin-1 supplement byte runs
    // (e.g. `~À`, `nÀÃ`, `üÿÿÿ`) that macOS's default locale considers
    // printable but the C locale does not. Pinning to "C" keeps only the
    // ASCII strings, matching object.correct.txt across platforms.
    strings_test_env(
        &["tests/strings/object.o"],
        &[("LC_CTYPE", "C"), ("LC_ALL", "C"), ("LANG", "C")],
        include_str!("strings/object.correct.txt"),
    );
}

#[test]
fn test_strings_print_shorter_than_default_length() {
    strings_test(
        &["tests/strings/short.bin", "-n", "2"],
        include_str!("strings/short.correct.txt"),
    );
}

#[test]
fn test_strings_print_longer_than_default_length() {
    strings_test(
        &["tests/strings/long.bin", "-n", "7"],
        include_str!("strings/long.correct.txt"),
    );
}

#[test]
fn test_strings_print_with_decimal_offset() {
    strings_test(
        &["-t", "d", "tests/strings/with_offset.bin"],
        include_str!("strings/with_decimal_offset.correct.txt"),
    );
}

#[test]
fn test_strings_print_with_hex_offset() {
    strings_test(
        &["-t", "x", "tests/strings/with_offset.bin"],
        include_str!("strings/with_hex_offset.correct.txt"),
    );
}

#[test]
fn test_strings_print_with_octal_offset() {
    strings_test(
        &["-t", "o", "tests/strings/with_offset.bin"],
        include_str!("strings/with_octal_offset.correct.txt"),
    );
}

#[test]
fn test_strings_reads_stdin_when_no_operand() {
    // POSIX: with no file operand, strings reads standard input.
    let input = b"\x00\x00hello\x00\x00world\x00";
    let output = plib::testing::run_test_base("strings", &[], input);
    assert_eq!(String::from_utf8_lossy(&output.stdout), "hello\nworld\n");
    assert!(output.status.success());
    assert_eq!(String::from_utf8_lossy(&output.stderr), "");
}

#[test]
fn test_strings_rejects_n_zero() {
    // POSIX OPTIONS: -n requires a positive integer.
    let args = vec![
        "-n".to_string(),
        "0".to_string(),
        "tests/strings/one.txt".to_string(),
    ];
    let output = plib::testing::run_test_base("strings", &args, b"");
    assert!(!output.status.success(), "-n 0 must be rejected");
}

#[test]
fn test_strings_continues_after_missing_file() {
    // A missing file is reported on stderr but the run continues to the next
    // operand and exits non-zero.
    let args = vec![
        "tests/strings/does_not_exist_xyz".to_string(),
        "tests/strings/one.txt".to_string(),
    ];
    let output = plib::testing::run_test_base("strings", &args, b"");
    assert!(
        String::from_utf8_lossy(&output.stdout).contains("string"),
        "the valid file's strings must still be printed"
    );
    assert!(
        !output.status.success(),
        "a failed file must yield non-zero exit"
    );
    assert!(String::from_utf8_lossy(&output.stderr).contains("strings:"));
}

// ---------------------------------------------------------------------------
// nm tests. Fixtures are compiled at test time with cc (no committed binaries).
// ---------------------------------------------------------------------------

fn nm_compile_obj(dir: &std::path::Path, name: &str, src: &str) -> std::path::PathBuf {
    let c = dir.join(format!("{}.c", name));
    let o = dir.join(format!("{}.o", name));
    fs::write(&c, src).unwrap();
    let ok = c_compiler()
        .args(["-c", "-o", o.to_str().unwrap(), c.to_str().unwrap()])
        .status()
        .expect("run cc")
        .success();
    assert!(ok, "cc must compile the nm fixture");
    o
}

const NM_SRC: &str = r#"
int alpha_global = 1;
int zeta_global = 2;
int mid_func(void) { return 0; }
extern int undef_sym(void);
int use_undef(void) { return undef_sym(); }
"#;

fn nm_run(args: &[&str]) -> std::process::Output {
    std::process::Command::new(env!("CARGO_BIN_EXE_nm"))
        .args(args)
        .output()
        .expect("run nm")
}

/// The type letter of an nm default-format line ("value type name").
fn nm_line_type(line: &str) -> &str {
    let f: Vec<&str> = line.split_whitespace().collect();
    f[f.len() - 2]
}

fn nm_line_name(line: &str) -> &str {
    line.split_whitespace().last().unwrap()
}

#[test]
fn test_nm_default_sorted_by_name() {
    // #N5: default output is sorted by symbol name.
    let dir = plib::tmp::TempDir::new().unwrap();
    let obj = nm_compile_obj(dir.path(), "t", NM_SRC);
    let out = nm_run(&[obj.to_str().unwrap()]);
    assert!(out.status.success());
    let stdout = String::from_utf8_lossy(&out.stdout);
    let names: Vec<&str> = stdout.lines().map(nm_line_name).collect();
    let mut sorted = names.clone();
    sorted.sort_unstable();
    assert_eq!(names, sorted, "default nm output must be sorted by name");
    // Mach-O prefixes user symbols with '_', so match on a suffix.
    assert!(
        names.iter().any(|n| n.ends_with("alpha_global"))
            && names.iter().any(|n| n.ends_with("undef_sym")),
        "expected symbols not found: {:?}",
        names
    );
}

#[test]
fn test_nm_portable_format() {
    // #N3/#N6/#N13: -P emits "name type value size".
    let dir = plib::tmp::TempDir::new().unwrap();
    let obj = nm_compile_obj(dir.path(), "t", NM_SRC);
    let out = nm_run(&["-P", obj.to_str().unwrap()]);
    assert!(out.status.success());
    let stdout = String::from_utf8_lossy(&out.stdout);
    // Match the symbol-name field by suffix (Mach-O prepends '_').
    let line = stdout
        .lines()
        .find(|l| {
            l.split_whitespace()
                .next()
                .is_some_and(|n| n.ends_with("mid_func"))
        })
        .expect("mid_func line");
    let fields: Vec<&str> = line.split_whitespace().collect();
    assert!(fields[0].ends_with("mid_func"));
    assert_eq!(fields[1], "T", "a defined global function is type T");
    assert_eq!(fields.len(), 4, "defined -P line has 4 fields: {}", line);
}

#[test]
fn test_nm_value_sort() {
    // #N9: -v sorts by value (ascending).
    let dir = plib::tmp::TempDir::new().unwrap();
    let obj = nm_compile_obj(dir.path(), "t", NM_SRC);
    let out = nm_run(&["-v", "-P", "-t", "d", obj.to_str().unwrap()]);
    assert!(out.status.success());
    let stdout = String::from_utf8_lossy(&out.stdout);
    let values: Vec<u64> = stdout
        .lines()
        .filter_map(|l| {
            let f: Vec<&str> = l.split_whitespace().collect();
            if f.len() == 4 {
                f[2].parse().ok()
            } else {
                None
            }
        })
        .collect();
    let mut sorted = values.clone();
    sorted.sort_unstable();
    assert_eq!(values, sorted, "-v output must be sorted by value");
}

#[test]
fn test_nm_global_filter() {
    // #N8: -g keeps only global symbols (uppercase type letters).
    let dir = plib::tmp::TempDir::new().unwrap();
    let obj = nm_compile_obj(dir.path(), "t", NM_SRC);
    let out = nm_run(&["-g", obj.to_str().unwrap()]);
    assert!(out.status.success());
    let stdout = String::from_utf8_lossy(&out.stdout);
    for line in stdout.lines() {
        let t = nm_line_type(line);
        assert!(
            t.chars().all(|c| c.is_ascii_uppercase()),
            "-g must keep only globals: {}",
            line
        );
    }
    assert!(stdout.contains("mid_func"));
}

#[test]
fn test_nm_undefined_filter() {
    // #N8: -u keeps only undefined symbols.
    let dir = plib::tmp::TempDir::new().unwrap();
    let obj = nm_compile_obj(dir.path(), "t", NM_SRC);
    let out = nm_run(&["-u", obj.to_str().unwrap()]);
    assert!(out.status.success());
    let stdout = String::from_utf8_lossy(&out.stdout);
    for line in stdout.lines() {
        assert_eq!(
            nm_line_type(line),
            "U",
            "-u must keep only undefined: {}",
            line
        );
    }
    assert!(stdout.contains("undef_sym"));
}

/// `-f` is additive: it un-suppresses the redundant section symbols, but it
/// must not switch off the restrictive filters. POSIX gives `-u` as "write only
/// undefined symbols" and `-g` as "write only external (global) symbol
/// information", and a section symbol is neither undefined nor global.
#[test]
fn test_nm_full_output_still_honors_filters() {
    let dir = plib::tmp::TempDir::new().unwrap();
    let obj = nm_compile_obj(dir.path(), "t", NM_SRC);
    let path = obj.to_str().unwrap();

    let out = nm_run(&["-u", "-f", path]);
    assert!(out.status.success());
    let stdout = String::from_utf8_lossy(&out.stdout);
    for line in stdout.lines() {
        assert_eq!(
            nm_line_type(line),
            "U",
            "-u -f must keep only undefined symbols: {}",
            line
        );
    }
    assert!(
        stdout.contains("undef_sym"),
        "-u -f still has to report the undefined symbol: {}",
        stdout
    );

    let out = nm_run(&["-g", "-f", path]);
    assert!(out.status.success());
    let stdout = String::from_utf8_lossy(&out.stdout);
    for line in stdout.lines() {
        assert!(
            nm_line_type(line).chars().all(|c| c.is_ascii_uppercase()),
            "-g -f must keep only global symbols: {}",
            line
        );
    }
}

#[test]
fn test_nm_print_name_prefix() {
    // #N4: -A prefixes every line with the object pathname.
    let dir = plib::tmp::TempDir::new().unwrap();
    let obj = nm_compile_obj(dir.path(), "t", NM_SRC);
    let out = nm_run(&["-A", obj.to_str().unwrap()]);
    assert!(out.status.success());
    let stdout = String::from_utf8_lossy(&out.stdout);
    let prefix = format!("{}: ", obj.display());
    for line in stdout.lines() {
        assert!(line.starts_with(&prefix), "-A prefix missing: {}", line);
    }
}

#[test]
fn test_nm_multiple_files_headers() {
    // #N11: multiple operands produce a "file:" header per file.
    let dir = plib::tmp::TempDir::new().unwrap();
    let a = nm_compile_obj(dir.path(), "first", NM_SRC);
    let b = nm_compile_obj(dir.path(), "second", "int only_here = 9;\n");
    let out = nm_run(&[a.to_str().unwrap(), b.to_str().unwrap()]);
    assert!(out.status.success());
    let stdout = String::from_utf8_lossy(&out.stdout);
    assert!(stdout.contains(&format!("{}:", a.display())));
    assert!(stdout.contains(&format!("{}:", b.display())));
}

#[test]
fn test_nm_archive_input() {
    // #N2: nm reads .a archives and emits a "[member]:" stanza per member.
    let dir = plib::tmp::TempDir::new().unwrap();
    let obj = nm_compile_obj(dir.path(), "t", NM_SRC);
    let arc = dir.path().join("lib.a");
    assert!(std::process::Command::new(env!("CARGO_BIN_EXE_ar"))
        .args(["-rc", arc.to_str().unwrap(), obj.to_str().unwrap()])
        .output()
        .expect("ar -rc")
        .status
        .success());
    let out = nm_run(&[arc.to_str().unwrap()]);
    assert!(
        out.status.success(),
        "nm on archive failed: {}",
        String::from_utf8_lossy(&out.stderr)
    );
    let stdout = String::from_utf8_lossy(&out.stdout);
    assert!(
        stdout.contains("[t.o]:"),
        "per-member header missing: {}",
        stdout
    );
    assert!(stdout.contains("mid_func"));
}

#[test]
fn test_nm_octal_radix() {
    // #N6/#N7: -t o formats numeric columns in octal (no digits 8/9).
    let dir = plib::tmp::TempDir::new().unwrap();
    let obj = nm_compile_obj(dir.path(), "t", NM_SRC);
    let out = nm_run(&["-P", "-t", "o", obj.to_str().unwrap()]);
    assert!(out.status.success());
    let stdout = String::from_utf8_lossy(&out.stdout);
    for line in stdout.lines() {
        let f: Vec<&str> = line.split_whitespace().collect();
        if f.len() == 4 {
            for col in [f[2], f[3]] {
                assert!(
                    !col.contains('8') && !col.contains('9'),
                    "octal column has a non-octal digit: {}",
                    line
                );
            }
        }
    }
}

#[test]
fn test_nm_requires_operand() {
    // #N1: file operand is required.
    let out = std::process::Command::new(env!("CARGO_BIN_EXE_nm"))
        .output()
        .expect("run nm");
    assert!(!out.status.success(), "nm with no operand must fail");
}

/// A fixture with an external symbol, a static object, a static function and an
/// undefined reference, so the `-g`/`-u`/`-e` filters can be told apart.
const NM_SCOPE_SRC: &str = r#"
int alpha_global = 1;
static int beta_static = 2;
static int gamma_static_fn(void) { return beta_static; }
int mid_func(void) { return gamma_static_fn(); }
extern int undef_sym(void);
int use_undef(void) { return undef_sym(); }
"#;

// `-e` writes "only external (global) and static symbol information". For an
// object compiled from C every symbol is one or the other, so this is not a
// *narrowing* filter there — the assertion is that it retains both classes,
// which is what the spec mandates. (`-g`, tested separately, is the narrowing
// one: it drops the statics.)
#[test]
fn test_nm_external_and_static_filter() {
    let td = plib::tmp::tempdir().unwrap();
    let obj = nm_compile_obj(td.path(), "nmscope", NM_SCOPE_SRC);

    let out = nm_run(&["-e", obj.to_str().unwrap()]);
    assert!(out.status.success());
    let stdout = String::from_utf8_lossy(&out.stdout);
    let names: Vec<&str> = stdout.lines().map(nm_line_name).collect();

    // Mach-O prefixes user symbols with '_', so match on a suffix.
    let has = |names: &[&str], want: &str| names.iter().any(|n| n.ends_with(want));

    for want in ["alpha_global", "mid_func", "use_undef"] {
        assert!(has(&names, want), "-e dropped external {want}: {stdout}");
    }
    for want in ["beta_static", "gamma_static_fn"] {
        assert!(has(&names, want), "-e dropped static {want}: {stdout}");
    }

    // -g is the narrowing counterpart: statics must be gone.
    let g = nm_run(&["-g", obj.to_str().unwrap()]);
    let g_stdout = String::from_utf8_lossy(&g.stdout);
    let g_names: Vec<&str> = g_stdout.lines().map(nm_line_name).collect();
    assert!(!has(&g_names, "beta_static"), "-g kept a static");
    assert!(has(&g_names, "alpha_global"), "-g dropped a global");
}

// `-f` produces "full output", i.e. it adds the redundant section symbols that
// the default suppresses.
//
// This did not work at all until 2026-08-06: an ELF section symbol has
// `st_name == 0`, so its symbol name is empty, and the filter's
// "skip unnamed symbols" guard ran *before* the `-f` check and dropped every
// one of them. `nm -f` therefore printed exactly what plain `nm` printed. The
// section symbol's display name comes from the section it refers to.
//
// ELF-specific: a Mach-O symbol table (what `cc` produces on macOS) has no
// section-symbol equivalent to add, so there is nothing for `-f` to do there.
#[cfg(target_os = "linux")]
#[test]
fn test_nm_full_output_adds_section_symbols() {
    let td = plib::tmp::tempdir().unwrap();
    let obj = nm_compile_obj(td.path(), "nmfull", NM_SCOPE_SRC);

    let plain = nm_run(&[obj.to_str().unwrap()]);
    let full = nm_run(&["-f", obj.to_str().unwrap()]);
    assert!(plain.status.success() && full.status.success());

    let plain_out = String::from_utf8_lossy(&plain.stdout);
    let full_out = String::from_utf8_lossy(&full.stdout);
    let plain_names: Vec<&str> = plain_out.lines().map(nm_line_name).collect();
    let full_names: Vec<&str> = full_out.lines().map(nm_line_name).collect();

    assert!(
        full_names.contains(&".text"),
        "-f must emit the .text section symbol, got:\n{full_out}"
    );
    assert!(
        !plain_names.contains(&".text"),
        "the default must suppress section symbols, got:\n{plain_out}"
    );
    // -f is additive: every default symbol is still present.
    for name in &plain_names {
        assert!(full_names.contains(name), "-f lost {name}:\n{full_out}");
    }
    assert!(
        full_names.len() > plain_names.len(),
        "-f must add symbols, not just reorder them"
    );
}

// A file that cannot be opened, and one that is not an object file, must both
// be diagnosed on stderr with a non-zero exit — not silently skipped.
#[test]
fn test_nm_reports_unreadable_and_unparseable_files() {
    let missing = nm_run(&["/nonexistent/object/file.o"]);
    assert_eq!(missing.status.code(), Some(1));
    assert!(
        missing.stdout.is_empty(),
        "nothing should reach stdout for a missing file"
    );
    let stderr = String::from_utf8_lossy(&missing.stderr);
    assert!(
        stderr.contains("/nonexistent/object/file.o"),
        "the offending path must be named: {stderr}"
    );

    // A regular file that is not an object.
    let td = plib::tmp::tempdir().unwrap();
    let junk = td.path().join("not-an-object.txt");
    fs::write(&junk, b"this is plain text, not ELF\n").unwrap();

    let bad = nm_run(&[junk.to_str().unwrap()]);
    assert_eq!(bad.status.code(), Some(1));
    assert!(bad.stdout.is_empty());
    let stderr = String::from_utf8_lossy(&bad.stderr);
    assert!(
        stderr.contains("not-an-object.txt"),
        "the offending path must be named: {stderr}"
    );
}

// #ST4: end-to-end proof that a stripped relocatable object is still usable.
// `test_strip_keeps_symbols_in_relocatable` and
// `test_strip_keeps_relocations_in_relocatable` assert the preconditions; this
// asserts the consequence, by actually linking the stripped object and running
// the result.
//
// ELF-specific: cc produces Mach-O on macOS, which strip (intentionally) does
// not support.
#[cfg(target_os = "linux")]
#[test]
fn test_strip_relocatable_object_still_links_and_runs() {
    let td = plib::tmp::tempdir().unwrap();

    let lib_c = td.path().join("lib.c");
    let main_c = td.path().join("main.c");
    fs::write(&lib_c, "int answer(void) { return 42; }\n").unwrap();
    fs::write(
        &main_c,
        "extern int answer(void);\nint main(void) { return answer() == 42 ? 0 : 1; }\n",
    )
    .unwrap();

    let lib_o = td.path().join("lib.o");
    let compile = |src: &std::path::Path, obj: &std::path::Path| {
        c_compiler()
            .args(["-c", "-o", obj.to_str().unwrap(), src.to_str().unwrap()])
            .status()
            .expect("run cc")
            .success()
    };
    assert!(compile(&lib_c, &lib_o), "cc must compile the fixture");

    // Strip the object that provides the symbol.
    let before = fs::read(&lib_o).unwrap();
    let after = strip_file(lib_o.to_str().unwrap(), &before);
    assert!(
        after.len() <= before.len(),
        "strip should not grow the object"
    );

    // The link must still resolve `answer`, and the program must return 0.
    let exe = td.path().join("prog");
    let linked = c_compiler()
        .args([
            "-o",
            exe.to_str().unwrap(),
            main_c.to_str().unwrap(),
            lib_o.to_str().unwrap(),
        ])
        .output()
        .expect("run cc for link");
    assert!(
        linked.status.success(),
        "a stripped .o must still link: {}",
        String::from_utf8_lossy(&linked.stderr)
    );

    let run = std::process::Command::new(&exe).status().expect("run prog");
    assert!(
        run.success(),
        "the linked program must run correctly, got {run:?}"
    );
}

// #ST5: after stripping an archive, the archive symbol table must still point
// at the right member offsets — otherwise the archive links to garbage. The
// check is end-to-end: link against the stripped archive and run the result.
//
// ELF/GNU-ar specific: on macOS cc emits Mach-O and `ar` writes the BSD format,
// neither of which strip rewrites.
#[cfg(target_os = "linux")]
#[test]
fn test_strip_archive_symbol_table_still_resolves() {
    let td = plib::tmp::tempdir().unwrap();

    // Two members, so a wrong offset in the index picks the wrong one.
    for (name, body) in [
        ("one", "int one_fn(void) { return 1; }\n"),
        ("two", "int two_fn(void) { return 2; }\n"),
    ] {
        let c = td.path().join(format!("{name}.c"));
        fs::write(&c, body).unwrap();
        let o = td.path().join(format!("{name}.o"));
        assert!(c_compiler()
            .args(["-c", "-o", o.to_str().unwrap(), c.to_str().unwrap()])
            .status()
            .expect("run cc")
            .success());
    }

    let archive = td.path().join("libtwo.a");
    assert!(std::process::Command::new("ar")
        .args([
            "rcs",
            archive.to_str().unwrap(),
            td.path().join("one.o").to_str().unwrap(),
            td.path().join("two.o").to_str().unwrap(),
        ])
        .status()
        .expect("run ar")
        .success());

    let before = fs::read(&archive).unwrap();
    let _ = strip_file(archive.to_str().unwrap(), &before);

    // Pull *both* members out through the symbol table.
    let main_c = td.path().join("main.c");
    fs::write(
        &main_c,
        "extern int one_fn(void);\nextern int two_fn(void);\n\
         int main(void) { return (one_fn() == 1 && two_fn() == 2) ? 0 : 1; }\n",
    )
    .unwrap();

    let exe = td.path().join("prog");
    let linked = c_compiler()
        .args([
            "-o",
            exe.to_str().unwrap(),
            main_c.to_str().unwrap(),
            archive.to_str().unwrap(),
        ])
        .output()
        .expect("run cc for link");
    assert!(
        linked.status.success(),
        "a stripped archive must still link via its symbol table: {}",
        String::from_utf8_lossy(&linked.stderr)
    );

    let run = std::process::Command::new(&exe).status().expect("run prog");
    assert!(
        run.success(),
        "both archive members must have been resolved correctly, got {run:?}"
    );
}

// #ST6: strip writes the result back into the operand's own file, as GNU
// strip does, so it needs write permission on the file and none on its
// directory. A file it cannot open for writing is reported and left
// byte-identical; a writable file in an unwritable directory is stripped.
// Linux only: the host cc must produce ELF, which strip reads (macOS cc
// writes Mach-O).
#[cfg(target_os = "linux")]
#[test]
fn test_strip_leaves_input_intact_when_it_cannot_write() {
    use std::os::unix::fs::PermissionsExt;
    // Root ignores permission bits, so the failure cannot be staged.
    if unsafe { libc::geteuid() } == 0 {
        return;
    }

    let td = plib::tmp::tempdir().unwrap();
    let dir = td.path().join("locked");
    fs::create_dir(&dir).unwrap();

    let c = dir.join("obj.c");
    fs::write(&c, "int keep_me(void) { return 7; }\n").unwrap();
    let obj = dir.join("obj.o");
    assert!(c_compiler()
        .args(["-c", "-o", obj.to_str().unwrap(), c.to_str().unwrap()])
        .status()
        .expect("run cc")
        .success());

    let original = fs::read(&obj).unwrap();

    // Readable but not writable.
    fs::set_permissions(&obj, fs::Permissions::from_mode(0o444)).unwrap();

    let output = std::process::Command::new(env!("CARGO_BIN_EXE_strip"))
        .arg(obj.to_str().unwrap())
        .output()
        .expect("run strip");

    assert!(
        !output.status.success(),
        "strip must report failure when it cannot write"
    );
    assert!(
        !output.stderr.is_empty(),
        "a diagnostic is required on failure"
    );

    let after = fs::read(&obj).unwrap();
    assert_eq!(
        after, original,
        "a failed strip must leave the input byte-identical, not truncated"
    );

    // Writable file, read+execute-only directory: no new file can be
    // created alongside it, and none needs to be.
    fs::set_permissions(&obj, fs::Permissions::from_mode(0o644)).unwrap();
    fs::set_permissions(&dir, fs::Permissions::from_mode(0o500)).unwrap();
    let output = std::process::Command::new(env!("CARGO_BIN_EXE_strip"))
        .args(["--strip-unneeded", obj.to_str().unwrap()])
        .output()
        .expect("run strip");
    fs::set_permissions(&dir, fs::Permissions::from_mode(0o700)).unwrap();
    assert!(
        output.status.success(),
        "{}",
        String::from_utf8_lossy(&output.stderr)
    );
    assert_ne!(fs::read(&obj).unwrap(), original);
}

// XBD 12.2, Guideline 7: an option-argument may begin with '-'. Each option
// below used to have the word after it refused as an unknown option.
#[test]
fn nm_option_argument_may_begin_with_hyphen() {
    plib::testing::assert_hyphen_option_argument("nm", &["-t", "-zq", "--help"]);
}

/// The default format pads each value with zeros to the address width (16
/// digits for a 64-bit object), and an undefined symbol's value with as many
/// spaces, as GNU and BSD nm do, in every radix.
#[test]
fn test_nm_default_format_pads_values() {
    let dir = plib::tmp::TempDir::new().unwrap();
    let obj = nm_compile_obj(dir.path(), "t", NM_SRC);
    let obj = obj.to_str().unwrap();
    for (args, digits) in [
        (vec![], "0123456789"),
        (vec!["-t", "d"], "0123456789"),
        (vec!["-t", "o"], "01234567"),
        (vec!["-t", "x"], "0123456789abcdef"),
    ] {
        let mut argv = args.clone();
        argv.push(obj);
        let out = nm_run(&argv);
        assert!(out.status.success(), "{argv:?}");
        let stdout = String::from_utf8_lossy(&out.stdout);
        for line in stdout.lines() {
            let (value, rest) = line.split_at(16);
            let fields: Vec<&str> = rest.split(' ').collect();
            assert_eq!(fields.len(), 3, "{argv:?}: {line:?}");
            assert_eq!(fields[0], "", "{argv:?}: {line:?}");
            if fields[1] == "U" {
                assert_eq!(value, " ".repeat(16), "{argv:?}: {line:?}");
            } else {
                assert!(
                    value.chars().all(|c| digits.contains(c)),
                    "{argv:?}: {line:?}"
                );
            }
        }
    }
}

/// db5.3's build lists its symbols with
/// `nm *.o | grep " [DTR] " | cut -d" " -f3`.
#[test]
fn test_nm_default_format_cut_field_three() {
    let dir = plib::tmp::TempDir::new().unwrap();
    let obj = nm_compile_obj(dir.path(), "t", NM_SRC);
    let out = nm_run(&[obj.to_str().unwrap()]);
    let stdout = String::from_utf8_lossy(&out.stdout);
    let names: Vec<&str> = stdout
        .lines()
        .filter(|l| [" D ", " T ", " R "].iter().any(|t| l.contains(t)))
        .map(|l| l.split(' ').nth(2).unwrap())
        .collect();
    for want in ["alpha_global", "zeta_global", "mid_func", "use_undef"] {
        assert!(names.iter().any(|n| n.ends_with(want)), "{want}: {names:?}");
    }
}

// XBD 12.2, Guideline 7: an option-argument may begin with '-'. Each option
// below used to have the word after it refused as an unknown option.
#[test]
fn strings_option_argument_may_begin_with_hyphen() {
    for opt in ["-t", "-n"] {
        plib::testing::assert_hyphen_option_argument("strings", &[opt, "-zq", "--help"]);
    }
}
