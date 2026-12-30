//
// Copyright (c) 2025-2026 Jeff Garzik
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//
// What `-g` has to put in the assembly for a debugger to be able to use it.
//
// These are assembly assertions rather than a debugger session: gdb is not a
// build dependency, and the properties below are exactly the ones whose absence
// left a c17-built binary showing symbol names and no source lines.
//

use crate::common::asm_probe::{asm_for_with, body_of, AARCH64_LINUX, X86_64_LINUX};

const DARWIN: &str = "aarch64-apple-darwin";

/// A function's prologue carries a `.loc`, so its entry address has a line.
///
/// `.loc` is emitted per instruction as the blocks are walked, so the first one
/// of a function used to land *after* the prologue -- leaving the function's
/// entry address with no row in the line table at all. `break f` asks for
/// exactly that address, so gdb answered "No line number information available"
/// and gave up on the whole function, though every later address in it was
/// covered. gcc emits the opening line before `.cfi_startproc` for this reason.
#[test]
fn codegen_debug_prologue_has_a_line() {
    let src = "int add(int a, int b)\n{\n\tint c = a + b;\n\treturn c;\n}\n";

    for triple in [X86_64_LINUX, AARCH64_LINUX] {
        let asm = asm_for_with("debug_prologue_loc", triple, src, &["-g", "-O0"]);
        let body = body_of(&asm, "add");
        let first = body
            .lines()
            .map(str::trim)
            .find(|l| l.starts_with(".loc ") || l.starts_with(".cfi_startproc"))
            .unwrap_or_else(|| panic!("{triple}: neither .loc nor .cfi_startproc in:\n{body}"));
        assert!(
            first.starts_with(".loc "),
            "{triple}: the first thing in the function must be a .loc, so the \
             entry address has a line; found {first:?} in:\n{body}"
        );
    }
}

/// Each function records its size, so a debugger can tell which one owns an
/// address. Without `.size` the symbol carries `st_size = 0`.
#[test]
fn codegen_debug_functions_have_a_size() {
    let src = "int add(int a, int b) { return a + b; }\nint main(void) { return add(1, 2) - 3; }\n";

    for triple in [X86_64_LINUX, AARCH64_LINUX] {
        let asm = asm_for_with("debug_size", triple, src, &["-g", "-O0"]);
        for f in ["add", "main"] {
            assert!(
                asm.contains(&format!(".size {f}, .-{f}")),
                "{triple}: {f} needs `.size {f}, .-{f}`:\n{asm}"
            );
        }
    }

    // Mach-O has no `.size`; emitting one is an assembler error there.
    let asm = asm_for_with("debug_size_macho", DARWIN, src, &["-g", "-O0"]);
    assert!(
        !asm.contains(".size"),
        "Mach-O has no .size directive:\n{asm}"
    );
}

/// `DW_AT_stmt_list` names *this* unit's line program, not offset zero.
///
/// The assembler builds one line program per object from the `.loc` directives
/// and the linker packs them into `.debug_line` one after another, so only the
/// first object's program sits at offset 0. Emitting a literal 0 made every
/// unit share the first one's line table: linking sparse's 56 units gave source
/// lines for exactly one file and none for the other 55, which reads like
/// missing debug info rather than a misdirected offset.
///
/// A single-unit program cannot show this -- its line program really is at 0 --
/// which is why it survived every small test.
#[test]
fn codegen_debug_stmt_list_is_relocatable() {
    let src = "int f(void) { return 1; }\n";

    // The label is assembler-private, so it takes the target's private
    // prefix: `.L` on ELF, `L` on Mach-O.
    for (triple, label) in [
        (X86_64_LINUX, ".Ldebug_line0"),
        (AARCH64_LINUX, ".Ldebug_line0"),
        (DARWIN, "Ldebug_line0"),
    ] {
        let asm = asm_for_with("debug_stmt_list", triple, src, &["-g", "-O0"]);
        assert!(
            asm.contains(&format!(".long {label}\n")),
            "{triple}: DW_AT_stmt_list must reference this unit's line program:\n{asm}"
        );
        assert!(
            asm.contains(&format!("\n{label}:")),
            "{triple}: the label DW_AT_stmt_list names must be defined, at the \
             start of this object's .debug_line contribution:\n{asm}"
        );
    }
}

/// The compile unit header names *this* object's abbreviation table, not
/// offset zero -- the same packing as `DW_AT_stmt_list`: the linker lays the
/// objects' `.debug_abbrev` contributions end to end, so a literal 0 points
/// every c17 unit at the first object's table. c17's tables are identical, so
/// an all-c17 link survived; dpkg's dselect links g++ units ahead of
/// libdpkg's, its c17 units decoded against g++'s table, and `dwz` stopped
/// the package build with "Could not find DWARF abbreviation 105".
#[test]
fn codegen_debug_abbrev_offset_is_relocatable() {
    let src = "int f(void) { return 1; }\n";
    for (triple, label) in [
        (X86_64_LINUX, ".Ldebug_abbrev0"),
        (AARCH64_LINUX, ".Ldebug_abbrev0"),
        (DARWIN, "Ldebug_abbrev0"),
    ] {
        let asm = asm_for_with("debug_abbrev_offset", triple, src, &["-g", "-O0"]);
        let header = asm
            .split_once(".Ldebug_info_start:")
            .or_else(|| asm.split_once("Ldebug_info_start:"))
            .map(|(_, rest)| rest.lines().take(4).collect::<Vec<_>>().join("\n"))
            .unwrap_or_default();
        assert!(
            header.contains(&format!(".long {label}")),
            "{triple}: the unit header must name this unit's abbreviation table:\n{header}"
        );
        assert!(
            asm.contains(&format!("\n{label}:")),
            "{triple}: the label must be defined:\n{asm}"
        );
    }
}

/// The abbreviation table lists its codes in order, 1, 2, 3, ...
///
/// DWARF allows any order, but gprofng's reader numbers the entries by
/// position and stops at the first code out of place. The file-scope
/// variable shapes (15, 16) had gone out between 7 and 8, so gprofng lost
/// every shape after them -- the type DIEs, so the whole unit -- and a
/// profile of a c17 program had no source (binutils' gp-archive.exp).
#[test]
fn codegen_debug_abbrev_codes_are_in_order() {
    let src = "volatile long v;\nconst int c = 1;\nint *const p = 0;\n\
               int f(int a) { volatile int b = a; return b + c + v; }\n";
    for triple in [X86_64_LINUX, AARCH64_LINUX, DARWIN] {
        let asm = asm_for_with("debug_abbrev_order", triple, src, &["-g", "-O0"]);
        // The table's numbers, from its label to the next section.
        let table: Vec<u64> = asm
            .split_once("debug_abbrev0:")
            .map(|(_, rest)| rest)
            .unwrap_or_else(|| panic!("{triple}: no abbreviation table:\n{asm}"))
            .lines()
            .map(str::trim)
            .take_while(|l| !l.starts_with(".section"))
            .filter_map(|l| {
                let v = l
                    .strip_prefix(".uleb128 ")
                    .or_else(|| l.strip_prefix(".byte "))?;
                v.parse().ok()
            })
            .collect();
        // code, tag, children, then (attribute, form) pairs up to (0, 0).
        let mut codes = Vec::new();
        let mut at = 0;
        while table[at] != 0 {
            codes.push(table[at]);
            at += 3;
            while (table[at], table[at + 1]) != (0, 0) {
                at += 2;
            }
            at += 2;
        }
        let expected: Vec<u64> = (1..=codes.len() as u64).collect();
        assert_eq!(codes, expected, "{triple}: abbreviation codes out of order");
    }
}

/// `-g` is what turns all of this on; without it none of it appears.
#[test]
fn codegen_debug_directives_need_dash_g() {
    let src = "int f(void) { return 1; }\n";
    let asm = asm_for_with("debug_off", X86_64_LINUX, src, &["-O0"]);
    assert!(!asm.contains(".loc "), "no .loc without -g:\n{asm}");
    assert!(
        !asm.contains(".Ldebug_line0"),
        "no line-program label without -g:\n{asm}"
    );
}

/// Functions get a `DW_TAG_subprogram` DIE, with the things inside them as
/// children.
///
/// The abbreviation table used to hold exactly one shape -- a compile unit with
/// no children -- so a c17 binary described its files and nothing inside them.
/// gdb fell back to the ELF symbol table for function names, which is why
/// backtraces named functions while `info args`, `info locals` and `ptype` all
/// came back empty.
#[test]
fn codegen_debug_emits_subprogram_dies() {
    // `sink` takes an address, so `c` and `arr` keep a stack home instead of
    // being promoted into registers -- a variable with no memory to point at
    // gets no location, which is the honest answer but not what this checks.
    let src = r#"
        int sink(int *p);
        int f(int a, int b) {
            int c = a + b;
            int arr[4];
            arr[0] = c;
            sink(&c);
            sink(arr);
            return c;
        }
    "#;

    for (triple, fp) in [(X86_64_LINUX, "rbp"), (AARCH64_LINUX, "x29")] {
        let asm = asm_for_with("debug_subprogram", triple, src, &["-g", "-O0"]);

        // The subprogram tag, and a base type for `int` to point at.
        assert!(
            asm.contains(".uleb128 0x2e") || asm.contains(".uleb128 46"),
            "{triple}: no DW_TAG_subprogram in the abbreviation table:\n{asm}"
        );
        // A function's extent needs an end label to measure against.
        assert!(
            asm.contains(".L.func_end.f"),
            "{triple}: DW_AT_high_pc needs a label at the end of the function:\n{asm}"
        );
        // The variables that kept a stack slot are described, by name.
        for name in ["c", "arr"] {
            assert!(
                asm.contains(&format!("\"{name}\"")) || asm.contains(&format!(".asciz \"{name}\"")),
                "{triple}: {name} should appear as a DIE name:\n{asm}"
            );
        }
        let _ = fp;
    }
}

/// A variable's location names the register the code generator actually used.
///
/// The location is built from the same address computation the loads and stores
/// go through, rather than re-derived from the frame layout, so it stays true
/// for a frame whose locals are not addressed from the frame pointer at all.
#[test]
fn codegen_debug_variable_locations_use_the_real_base() {
    let src = r#"
        int sink(int *p);
        int f(void) { int c = 7; sink(&c); return c; }
    "#;

    // The DWARF register number of each target's frame pointer: 6 for %rbp,
    // 29 for x29. DW_OP_breg0 is 0x70, so the opcode byte is 0x70 + N.
    for (triple, op) in [(X86_64_LINUX, 0x70 + 6), (AARCH64_LINUX, 0x70 + 29)] {
        let asm = asm_for_with("debug_var_loc", triple, src, &["-g", "-O0"]);
        assert!(
            asm.contains(&format!(".byte {op}")),
            "{triple}: a local's location should be DW_OP_breg{} ({op}); \
             aarch64 omits x18 from its register enum, so a number taken from \
             the discriminant lands one low and gdb reads the wrong \
             register:\n{asm}",
            op - 0x70
        );
    }
}

/// No two variables in one function answer to the same name.
///
/// `debug_name` strips the linearizer's uniquing suffix so a debugger shows
/// `c` rather than `c.4`. But there are no `DW_TAG_lexical_block` DIEs yet, so
/// every local and parameter is a sibling directly under the subprogram -- and
/// once two of them are shadowed into the same `DW_AT_name`, a debugger has to
/// pick one. gdb picks the last, so `print x` where the *outer* `x` is in scope
/// answered with the inner one's value: a wrong answer, silently, on ordinary C.
///
/// Where a name collides the suffix is kept, so each DIE names one variable.
/// That is not what a debugger should ideally show -- lexical blocks are the
/// real answer -- but no variable answers to a name that means another.
#[test]
fn codegen_debug_shadowed_variables_get_distinct_names() {
    let src = r#"
        int sink(int *p);
        int f(int x) {
            int y = 1;
            sink(&x);
            sink(&y);
            {
                int y = 2;      /* shadows the outer y */
                sink(&y);
                {
                    int y = 3;  /* and again */
                    sink(&y);
                }
            }
            return y;
        }
    "#;

    for triple in [X86_64_LINUX, AARCH64_LINUX] {
        let asm = asm_for_with("debug_shadow", triple, src, &["-g", "-O0"]);
        // Every name the DIEs carry, in emission order.
        let names: Vec<&str> = asm
            .lines()
            .map(str::trim)
            .filter_map(|l| l.strip_prefix(".asciz \""))
            .filter_map(|l| l.strip_suffix('"'))
            .collect();
        let ys: Vec<&&str> = names.iter().filter(|n| n.starts_with('y')).collect();
        assert!(
            ys.len() >= 2,
            "{triple}: expected several shadowed `y`s among {names:?}"
        );
        let mut uniq = ys.clone();
        uniq.sort();
        uniq.dedup();
        assert_eq!(
            uniq.len(),
            ys.len(),
            "{triple}: shadowed variables must not share a DW_AT_name; got {ys:?}"
        );
    }
}

/// A name that is not shadowed keeps its plain spelling.
///
/// The disambiguation above must not cost the ordinary case its readable
/// names -- `c`, not `c.4`.
#[test]
fn codegen_debug_unshadowed_names_are_plain() {
    let src = r#"
        int sink(int *p);
        int f(void) { int counter = 7; sink(&counter); return counter; }
    "#;

    for triple in [X86_64_LINUX, AARCH64_LINUX] {
        let asm = asm_for_with("debug_plain_name", triple, src, &["-g", "-O0"]);
        assert!(
            asm.contains(".asciz \"counter\""),
            "{triple}: an unshadowed local should be named plainly:\n{asm}"
        );
    }
}

/// `-fdebug-prefix-map` rewrites every path the debug information records --
/// the `.file` table, DW_AT_name and DW_AT_comp_dir -- on both targets, and
/// leaves `__FILE__` alone; `-fmacro-prefix-map` is the reverse.
#[test]
fn codegen_debug_prefix_maps_split_by_kind() {
    let cwd = std::env::current_dir().unwrap();
    let cwd = cwd.to_str().unwrap();
    let src = "const char *f = __FILE__;\nint g(void) { return 1; }\n";
    let debug = [
        format!("-fdebug-prefix-map={cwd}=/CWD"),
        "-fdebug-prefix-map=pm_=/S/".into(),
    ];
    let macros = ["-fmacro-prefix-map=pm_=/M/"];
    for triple in [X86_64_LINUX, AARCH64_LINUX] {
        let mut flags: Vec<&str> = vec!["-g"];
        flags.extend(debug.iter().map(String::as_str));
        let asm = asm_for_with("pm_dbg", triple, src, &flags);
        assert!(asm.contains(".file 1 \"/S/dbg.c\""), "{triple}:\n{asm}");
        assert!(asm.contains(".asciz \"/CWD\""), "{triple}:\n{asm}");
        assert!(!asm.contains(cwd), "{triple}:\n{asm}");
        // __FILE__ is untouched by the debug map.
        assert!(asm.contains("\"pm_dbg.c\""), "{triple}:\n{asm}");

        let mut flags: Vec<&str> = vec!["-g"];
        flags.extend(macros);
        let asm = asm_for_with("pm_dbg", triple, src, &flags);
        assert!(asm.contains("\"/M/dbg.c\""), "{triple}:\n{asm}");
        assert!(asm.contains(".file 1 \"pm_dbg.c\""), "{triple}:\n{asm}");
    }
}

/// A path holding `"` or `\` is escaped wherever it is written into the
/// assembly -- the `.file` table, DW_AT_name, DW_AT_comp_dir -- and in the
/// literal `__FILE__` makes. Unescaped, the `"` ended the `.file` string
/// early and the assembler rejected the line.
#[test]
fn codegen_debug_paths_are_escaped() {
    let cwd = std::env::current_dir().unwrap();
    let cwd = cwd.to_str().unwrap();
    let src = "const char *f = __FILE__;\nint g(void) { return 1; }\n";
    let map = format!("-fdebug-prefix-map={cwd}=/c\"w\\d");
    for triple in [X86_64_LINUX, AARCH64_LINUX] {
        let asm = asm_for_with("q\"d\\e/f", triple, src, &["-g", &map]);
        let file = r#"q\"d\\e/f.c"#;
        assert!(
            asm.contains(&format!(".file 1 \"{file}\"")),
            "{triple}:\n{asm}"
        );
        // DW_AT_name, and the `__FILE__` literal.
        assert!(
            asm.contains(&format!(".asciz \"{file}\"")),
            "{triple}:\n{asm}"
        );
        assert!(asm.contains(r#".asciz "/c\"w\\d""#), "{triple}:\n{asm}");
        assert!(!asm.contains("q\"d\\e"), "{triple}: unescaped path:\n{asm}");
    }
}

/// `-g` describes each file-scope object with a `DW_TAG_variable`: its
/// name, the file and line it was declared on, its type and its address
/// (`DW_OP_addr`), a `static` one too, as gcc does. ld names a warning
/// symbol's referencing object by that file and line ("beginwarn.c:7:"),
/// and a debugger finds the object by it. A thread-local one has no fixed
/// address and gets no location.
#[test]
fn codegen_debug_emits_file_scope_variable_dies() {
    let src = "int counter = 3;\n\
               static const char tag[] = \"t\";\n\
               \n\
               __thread int per_thread;\n\
               int get(void) { return counter + tag[0] + per_thread; }\n";
    for triple in [X86_64_LINUX, AARCH64_LINUX, DARWIN] {
        let asm = asm_for_with("debug_globals", triple, src, &["-g", "-O0"]);
        let lines: Vec<&str> = asm.lines().map(str::trim).collect();
        let prefix = if triple == DARWIN { "_" } else { "" };
        for (name, line) in [("counter", 1), ("tag", 2)] {
            let at = lines
                .iter()
                .position(|l| *l == format!(".asciz \"{name}\""))
                .unwrap_or_else(|| panic!("{triple}: no DIE named {name}:\n{asm}"));
            // decl_file, decl_line, type, external, then the 9-byte
            // `DW_OP_addr` block.
            let die = &lines[at..at + 9];
            assert_eq!(die[2], format!(".long {line}"), "{triple} {name}:\n{die:?}");
            assert_eq!(die[5], ".byte 9", "{triple} {name}:\n{die:?}");
            assert_eq!(die[6], ".byte 3", "{triple} {name}:\n{die:?}");
            assert_eq!(
                die[7],
                format!(".quad {prefix}{name}"),
                "{triple}:\n{die:?}"
            );
        }
        assert!(
            lines.contains(&".asciz \"per_thread\""),
            "{triple}: no DIE for the thread-local:\n{asm}"
        );
        assert!(
            !lines.contains(&format!(".quad {prefix}per_thread").as_str()),
            "{triple}: a thread-local has no fixed address:\n{asm}"
        );
    }
}

/// An object's alignment is written before its `.type` and `.size`, as gcc
/// writes it. Those directives create the symbol, and gas orders a section's
/// symbols by creation: written first, they put `init_array` ahead of the
/// `$d` mapping symbol gas makes at the object's first byte on aarch64. ld
/// names the location of a link warning by the last symbol at the address,
/// found `$d`, matched no `DW_TAG_variable`, and gave a bare section offset
/// where gcc's object gives "beginwarn.c:7:" (binutils' ld-elf beginwarn).
#[test]
fn codegen_object_alignment_precedes_its_type() {
    let src = "extern void foo(void);\n\
               static void (*const init_array[])(void)\n\
               \x20 __attribute__((used, section(\".init_array\"), aligned(sizeof(void *))))\n\
               \x20 = { foo };\n\
               int counter = 1;\n";
    for triple in [X86_64_LINUX, AARCH64_LINUX] {
        let asm = asm_for_with("align_before_type", triple, src, &["-g"]);
        for name in ["init_array", "counter"] {
            let lines: Vec<&str> = asm.lines().map(str::trim).collect();
            let ty = lines
                .iter()
                .position(|l| l.starts_with(".type") && l.contains(&format!("{name},")))
                .unwrap_or_else(|| panic!("{triple}: no .type for {name}:\n{asm}"));
            let label = lines
                .iter()
                .position(|l| *l == format!("{name}:"))
                .unwrap_or_else(|| panic!("{triple}: no label {name}:\n{asm}"));
            let align = lines[..ty]
                .iter()
                .rposition(|l| l.starts_with(".p2align") || l.starts_with(".align"));
            let sect = lines[..ty]
                .iter()
                .rposition(|l| l.starts_with(".section") || *l == ".data");
            assert!(
                align.is_some() && align > sect && ty < label,
                "{triple}: {name}'s alignment is not between its section and its .type:\n{asm}"
            );
        }
    }
}

/// A GDB printer needs the argument value, the spelling of its type,
/// and enough layout to walk it, including tags defined in another unit.
#[test]
fn debug_record_argument_at_og() {
    let src = "typedef struct Hidden Hidden;
               typedef struct Node { unsigned low:3, high:5; Hidden *p; } Node;
               int f(Node *n) { return n->high; }";
    for target in [X86_64_LINUX, AARCH64_LINUX] {
        let asm = asm_for_with("debug_record", target, src, &["-Og", "-g"]);
        let info = asm.split_once(".section .debug_info").unwrap().1;
        for (code, name) in [
            (4, "n"),
            (35, "Node"),
            (37, "Node"),
            (39, "Hidden"),
            (36, "high"),
        ] {
            assert!(
                info.contains(&format!(".uleb128 {code}\n    .asciz \"{name}\"")),
                "{target}: {info}"
            );
        }
        // DWARF 2 counts from the high end of the four-byte container.
        assert!(
            info.contains(".uleb128 4\n    .uleb128 5\n    .uleb128 24"),
            "{target}: {info}"
        );
        assert!(info.contains(".long .Ldie_alias"), "{target}: {info}");
    }
}
