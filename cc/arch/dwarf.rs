//
// Copyright (c) 2024-2026 Jeff Garzik
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//
// DWARF debug information generation for c17 C17 compiler
//

use super::codegen::{escape_path, CodeGenBase};
use super::lir::{Directive, EmitAsm, LirInst, OperandSize, Symbol};
use crate::ir::GlobalDef;
use crate::types::{TypeId, TypeKind, TypeModifiers, TypeTable};
use std::collections::HashMap;

// DWARF Constants (DWARF Version 2)

// DWARF Tags (DW_TAG_*)
pub const DW_TAG_COMPILE_UNIT: u64 = 0x11;

// DWARF Attributes (DW_AT_*)
pub const DW_AT_NAME: u64 = 0x03;
pub const DW_AT_STMT_LIST: u64 = 0x10;
pub const DW_AT_LOW_PC: u64 = 0x11;
pub const DW_AT_HIGH_PC: u64 = 0x12;
pub const DW_AT_LANGUAGE: u64 = 0x13;
pub const DW_AT_COMP_DIR: u64 = 0x1b;
pub const DW_AT_PRODUCER: u64 = 0x25;

// DWARF Forms (DW_FORM_*)
pub const DW_FORM_ADDR: u64 = 0x01;
pub const DW_FORM_DATA4: u64 = 0x06;
pub const DW_FORM_STRING: u64 = 0x08;

// DWARF Language Codes (DW_LANG_*)
pub const DW_LANG_C99: u64 = 0x0c;

// DWARF Children flag
pub const DW_CHILDREN_NO: u64 = 0x00;
pub const DW_CHILDREN_YES: u64 = 0x01;

// Tags for the DIEs that describe functions and the things inside them.
pub const DW_TAG_ARRAY_TYPE: u64 = 0x01;
pub const DW_TAG_FORMAL_PARAMETER: u64 = 0x05;
pub const DW_TAG_MEMBER: u64 = 0x0d;
pub const DW_TAG_POINTER_TYPE: u64 = 0x0f;
pub const DW_TAG_STRUCTURE_TYPE: u64 = 0x13;
pub const DW_TAG_UNION_TYPE: u64 = 0x17;
pub const DW_TAG_BASE_TYPE: u64 = 0x24;
pub const DW_TAG_SUBPROGRAM: u64 = 0x2e;
pub const DW_TAG_VARIABLE: u64 = 0x34;
pub const DW_TAG_SUBRANGE_TYPE: u64 = 0x21;
pub const DW_TAG_CONST_TYPE: u64 = 0x26;
pub const DW_TAG_VOLATILE_TYPE: u64 = 0x35;
pub const DW_TAG_RESTRICT_TYPE: u64 = 0x37;
pub const DW_TAG_ATOMIC_TYPE: u64 = 0x47;

pub const DW_AT_BYTE_SIZE: u64 = 0x0b;
pub const DW_AT_DATA_MEMBER_LOCATION: u64 = 0x38;
pub const DW_AT_ENCODING: u64 = 0x3e;
pub const DW_AT_EXTERNAL: u64 = 0x3f;
pub const DW_AT_LOCATION: u64 = 0x02;
pub const DW_AT_UPPER_BOUND: u64 = 0x2f;
pub const DW_AT_DECL_FILE: u64 = 0x3a;
pub const DW_AT_DECL_LINE: u64 = 0x3b;
pub const DW_AT_TYPE: u64 = 0x49;
pub const DW_AT_LINKAGE_NAME: u64 = 0x6e;

pub const DW_FORM_UDATA: u64 = 0x0f;
pub const DW_FORM_BLOCK1: u64 = 0x0a;
pub const DW_FORM_DATA1: u64 = 0x0b;
pub const DW_FORM_FLAG: u64 = 0x0c;
pub const DW_FORM_REF4: u64 = 0x13;

// Base-type encodings (DW_ATE_*)
pub const DW_ATE_BOOLEAN: u64 = 0x02;
pub const DW_ATE_COMPLEX_FLOAT: u64 = 0x03;
pub const DW_ATE_FLOAT: u64 = 0x04;
pub const DW_ATE_SIGNED: u64 = 0x05;
pub const DW_ATE_SIGNED_CHAR: u64 = 0x06;
pub const DW_ATE_UNSIGNED: u64 = 0x07;
pub const DW_ATE_UNSIGNED_CHAR: u64 = 0x08;
/// GNU `DW_ATE_GNU_complex_int` (`DW_ATE_lo_user`) for `_Complex int` etc.
pub const DW_ATE_LO_USER: u64 = 0x80;

/// `DW_OP_addr` -- a target address, the operand that follows.
pub const DW_OP_ADDR: i64 = 0x03;
/// `DW_OP_plus_uconst` -- add an unsigned LEB128 constant (struct member offset).
pub const DW_OP_PLUS_UCONST: i64 = 0x23;
/// `DW_OP_breg0` -- register N's value plus a signed offset.
pub const DW_OP_BREG0: i64 = 0x70;

// Abbreviation codes. One per DIE shape; `.debug_info` stores the code and the
// attribute values, and this table says which attributes follow.
const ABBREV_CU: u64 = 1;
const ABBREV_SUBPROGRAM_TYPED: u64 = 2;
const ABBREV_SUBPROGRAM_VOID: u64 = 3;
const ABBREV_PARAM_LOC: u64 = 4;
const ABBREV_PARAM_NOLOC: u64 = 5;
const ABBREV_VAR_LOC: u64 = 6;
const ABBREV_VAR_NOLOC: u64 = 7;
const ABBREV_BASE_TYPE: u64 = 8;
const ABBREV_POINTER: u64 = 9;
const ABBREV_POINTER_VOID: u64 = 10;
const ABBREV_ARRAY: u64 = 11;
const ABBREV_SUBRANGE: u64 = 12;
const ABBREV_STRUCT: u64 = 13;
const ABBREV_UNION: u64 = 14;
const ABBREV_GLOBAL_VAR: u64 = 15;
const ABBREV_GLOBAL_VAR_NOLOC: u64 = 16;
const ABBREV_CONST: u64 = 17;
const ABBREV_CONST_VOID: u64 = 18;
const ABBREV_VOLATILE: u64 = 19;
const ABBREV_VOLATILE_VOID: u64 = 20;
const ABBREV_RESTRICT: u64 = 21;
const ABBREV_RESTRICT_VOID: u64 = 22;
const ABBREV_ATOMIC: u64 = 23;
const ABBREV_ATOMIC_VOID: u64 = 24;
const ABBREV_STRUCT_WITH_MEMBERS: u64 = 25;
const ABBREV_UNION_WITH_MEMBERS: u64 = 26;
const ABBREV_MEMBER: u64 = 27;
const ABBREV_UNION_MEMBER: u64 = 28;
const ABBREV_ANON_MEMBER: u64 = 29;
const ABBREV_ANON_UNION_MEMBER: u64 = 30;
const ABBREV_SUBPROGRAM_TYPED_LINKAGE: u64 = 31;
const ABBREV_SUBPROGRAM_VOID_LINKAGE: u64 = 32;
const ABBREV_GLOBAL_VAR_LINKAGE: u64 = 33;
const ABBREV_GLOBAL_VAR_NOLOC_LINKAGE: u64 = 34;
const ABBREV_TYPEDEF: u64 = 35;
const DW_TAG_TYPEDEF: u64 = 0x16;
const ABBREV_BITFIELD: u64 = 36;
const ABBREV_NAMED_STRUCT: u64 = 37;
const ABBREV_NAMED_UNION: u64 = 38;
const ABBREV_STRUCT_DECL: u64 = 39;
const ABBREV_UNION_DECL: u64 = 40;
const DW_AT_DECLARATION: u64 = 0x3c;
const DW_AT_BIT_OFFSET: u64 = 0x0c;
const DW_AT_BIT_SIZE: u64 = 0x0d;

/// A qualifier's modifier DIE: the qualifier, its tag, and its two shapes --
/// over a type DIE, and over `void`, which has none to name.
struct QualifierDie {
    qual: TypeModifiers,
    tag: u64,
    abbrev: u64,
    abbrev_void: u64,
}

/// The qualifiers in the order gcc nests their DIEs, innermost first:
/// `const volatile int` is a volatile DIE over a const DIE over `int`.
const QUALIFIER_DIES: [QualifierDie; 4] = [
    QualifierDie {
        qual: TypeModifiers::CONST,
        tag: DW_TAG_CONST_TYPE,
        abbrev: ABBREV_CONST,
        abbrev_void: ABBREV_CONST_VOID,
    },
    QualifierDie {
        qual: TypeModifiers::VOLATILE,
        tag: DW_TAG_VOLATILE_TYPE,
        abbrev: ABBREV_VOLATILE,
        abbrev_void: ABBREV_VOLATILE_VOID,
    },
    QualifierDie {
        qual: TypeModifiers::RESTRICT,
        tag: DW_TAG_RESTRICT_TYPE,
        abbrev: ABBREV_RESTRICT,
        abbrev_void: ABBREV_RESTRICT_VOID,
    },
    QualifierDie {
        qual: TypeModifiers::ATOMIC,
        tag: DW_TAG_ATOMIC_TYPE,
        abbrev: ABBREV_ATOMIC,
        abbrev_void: ABBREV_ATOMIC_VOID,
    },
];

/// The modifier DIE outermost for `quals`, which holds the DIE of the rest.
fn outermost_qualifier(quals: TypeModifiers) -> Option<&'static QualifierDie> {
    QUALIFIER_DIES.iter().rev().find(|q| quals.contains(q.qual))
}

/// Where a variable lives, as the code generator computed it: a register and a
/// byte offset from it.
///
/// Taken from the same address computation the loads and stores use, rather
/// than re-derived from the frame layout here. That is what makes it right for
/// an over-aligned frame, whose locals are not addressed from the frame
/// pointer at all -- and it means a location can never disagree with the code.
#[derive(Debug, Clone, Copy)]
pub struct VarLocation {
    /// The DWARF register number of the base.
    pub reg: u16,
    /// Byte displacement from that register.
    pub offset: i64,
}

/// A parameter or local a debugger should be able to name.
#[derive(Debug, Clone)]
pub struct VarDie {
    pub name: String,
    pub typ: TypeId,
    pub decl_line: u32,
    pub is_param: bool,
    /// `None` when the variable has no stack home -- promoted to a register,
    /// or optimized away. Emitting a location then would be a lie, and gdb
    /// says "optimized out" on its own when there is none.
    pub loc: Option<VarLocation>,
}

/// A function a debugger should be able to enter.
#[derive(Debug, Clone)]
pub struct FnDie {
    pub name: String,
    /// Original C identifier when renamed via `__asm__("label")`.
    pub c_name: Option<String>,
    pub external: bool,
    /// The `.file` number of the file it is defined in; 0 for none.
    pub decl_file: u32,
    pub decl_line: u32,
    /// Label marking the first byte past the function, for `DW_AT_high_pc`.
    pub end_label: String,
    /// `None` for a `void` function.
    pub ret_typ: Option<TypeId>,
    pub vars: Vec<VarDie>,
}

/// Record a function's DWARF DIE (parameters in declaration order followed by
/// sorted user locals). Shared by both x86-64 and AArch64 backends,
/// parameterized only by the backend's `PseudoId -> Option<VarLocation>` query.
pub fn collect_fn_die<I: LirInst + EmitAsm>(
    base: &mut CodeGenBase<I>,
    func: &crate::ir::Function,
    types: &TypeTable,
    end_label: String,
    mut local_loc: impl FnMut(crate::ir::PseudoId) -> Option<VarLocation>,
) {
    let mut vars = Vec::new();
    let mut param_names: std::collections::HashSet<&str> = std::collections::HashSet::new();
    for (param_name, param_typ) in &func.params {
        if param_name.is_empty() || param_name == "__sret" || param_name.starts_with('.') {
            continue;
        }
        param_names.insert(param_name.as_str());
        let loc = func
            .locals
            .get(param_name)
            .and_then(|local| local_loc(local.sym));
        vars.push(VarDie {
            name: param_name.clone(),
            typ: *param_typ,
            decl_line: 0,
            is_param: true,
            loc,
        });
    }

    let mut names: Vec<&String> = func.locals.keys().collect();
    names.sort();
    for name in names {
        if param_names.contains(name.as_str()) {
            continue;
        }
        let local = &func.locals[name];
        if local.synthetic || name.starts_with('.') {
            continue;
        }
        vars.push(VarDie {
            name: name.clone(),
            typ: local.typ,
            decl_line: 0,
            is_param: false,
            loc: local_loc(local.sym),
        });
    }

    let ret_typ = (types.kind(func.return_type) != TypeKind::Void).then_some(func.return_type);
    let (eff_stream, eff_line, _) = crate::diag::resolve_position(base.func_pos);

    base.fn_dies.push(FnDie {
        name: func.name.clone(),
        c_name: func.c_name.clone(),
        external: !func.is_static,
        decl_file: base.source_files.file_of(eff_stream).unwrap_or(0),
        decl_line: eff_line,
        end_label,
        ret_typ,
        vars,
    });
}

// DWARF Generation Functions

/// Generate the abbreviation table for a minimal compile unit.
/// This defines the structure of DIEs (Debug Information Entries).
/// One abbreviation: its code, tag, whether it has children, and the
/// (attribute, form) pairs that follow in `.debug_info`.
fn abbrev<I: LirInst + EmitAsm>(
    base: &mut CodeGenBase<I>,
    code: u64,
    tag: u64,
    children: u64,
    attrs: &[(u64, u64)],
) {
    base.push_directive(Directive::Uleb128(code));
    base.push_directive(Directive::Uleb128(tag));
    base.push_directive(Directive::Byte(children as i64));
    for (at, form) in attrs {
        base.push_directive(Directive::Uleb128(*at));
        base.push_directive(Directive::Uleb128(*form));
    }
    // (0, 0) ends the attribute list.
    base.push_directive(Directive::Uleb128(0));
    base.push_directive(Directive::Uleb128(0));
}

/// Generate the abbreviation table: the shapes of DIE that `.debug_info` uses.
///
/// This was a single entry -- a compile unit with no children -- so a c17
/// binary described its files and nothing inside them. gdb fell back to the
/// ELF symbol table for function names, which is why backtraces named
/// functions but `info args`, `info locals` and `ptype` all came back empty.
///
/// Several shapes come in pairs because DWARF has no "absent" value: a
/// function with no return type and one with a return type are different
/// shapes, as are a variable that has a location and one that does not.
///
/// The entries go out in code order, 1, 2, 3, ...: DWARF allows any order,
/// but gprofng's reader numbers the entries by position and drops the rest
/// of the table at the first code out of place -- and with it every DIE
/// that used one, so a profile lost its source.
pub fn generate_abbrev_table<I: LirInst + EmitAsm>(base: &mut CodeGenBase<I>) {
    base.push_directive(Directive::DebugAbbrev);
    base.push_directive(Directive::local_label(".Ldebug_abbrev0"));

    abbrev(
        base,
        ABBREV_CU,
        DW_TAG_COMPILE_UNIT,
        DW_CHILDREN_YES,
        &[
            (DW_AT_PRODUCER, DW_FORM_STRING),
            (DW_AT_LANGUAGE, DW_FORM_DATA4),
            (DW_AT_NAME, DW_FORM_STRING),
            (DW_AT_COMP_DIR, DW_FORM_STRING),
            (DW_AT_STMT_LIST, DW_FORM_DATA4),
            (DW_AT_LOW_PC, DW_FORM_ADDR),
            (DW_AT_HIGH_PC, DW_FORM_ADDR),
        ],
    );

    let subprogram_attrs: &[(u64, u64)] = &[
        (DW_AT_EXTERNAL, DW_FORM_FLAG),
        (DW_AT_NAME, DW_FORM_STRING),
        (DW_AT_DECL_FILE, DW_FORM_UDATA),
        (DW_AT_DECL_LINE, DW_FORM_DATA4),
        (DW_AT_LOW_PC, DW_FORM_ADDR),
        (DW_AT_HIGH_PC, DW_FORM_ADDR),
    ];
    let mut typed: Vec<(u64, u64)> = subprogram_attrs.to_vec();
    typed.push((DW_AT_TYPE, DW_FORM_REF4));
    abbrev(
        base,
        ABBREV_SUBPROGRAM_TYPED,
        DW_TAG_SUBPROGRAM,
        DW_CHILDREN_YES,
        &typed,
    );
    abbrev(
        base,
        ABBREV_SUBPROGRAM_VOID,
        DW_TAG_SUBPROGRAM,
        DW_CHILDREN_YES,
        subprogram_attrs,
    );

    // A parameter and a local differ only by tag; both come with and without a
    // location.
    let var_attrs: &[(u64, u64)] = &[
        (DW_AT_NAME, DW_FORM_STRING),
        (DW_AT_DECL_FILE, DW_FORM_UDATA),
        (DW_AT_DECL_LINE, DW_FORM_DATA4),
        (DW_AT_TYPE, DW_FORM_REF4),
    ];
    let mut with_loc: Vec<(u64, u64)> = var_attrs.to_vec();
    with_loc.push((DW_AT_LOCATION, DW_FORM_BLOCK1));
    for (code_loc, code_noloc, tag) in [
        (
            ABBREV_PARAM_LOC,
            ABBREV_PARAM_NOLOC,
            DW_TAG_FORMAL_PARAMETER,
        ),
        (ABBREV_VAR_LOC, ABBREV_VAR_NOLOC, DW_TAG_VARIABLE),
    ] {
        abbrev(base, code_loc, tag, DW_CHILDREN_NO, &with_loc);
        abbrev(base, code_noloc, tag, DW_CHILDREN_NO, var_attrs);
    }

    abbrev(
        base,
        ABBREV_BASE_TYPE,
        DW_TAG_BASE_TYPE,
        DW_CHILDREN_NO,
        &[
            (DW_AT_NAME, DW_FORM_STRING),
            (DW_AT_BYTE_SIZE, DW_FORM_DATA1),
            (DW_AT_ENCODING, DW_FORM_DATA1),
        ],
    );
    abbrev(
        base,
        ABBREV_POINTER,
        DW_TAG_POINTER_TYPE,
        DW_CHILDREN_NO,
        &[(DW_AT_BYTE_SIZE, DW_FORM_DATA1), (DW_AT_TYPE, DW_FORM_REF4)],
    );
    // `void *` has no pointee DIE to name.
    abbrev(
        base,
        ABBREV_POINTER_VOID,
        DW_TAG_POINTER_TYPE,
        DW_CHILDREN_NO,
        &[(DW_AT_BYTE_SIZE, DW_FORM_DATA1)],
    );
    abbrev(
        base,
        ABBREV_ARRAY,
        DW_TAG_ARRAY_TYPE,
        DW_CHILDREN_YES,
        &[(DW_AT_TYPE, DW_FORM_REF4)],
    );
    abbrev(
        base,
        ABBREV_SUBRANGE,
        DW_TAG_SUBRANGE_TYPE,
        DW_CHILDREN_NO,
        &[(DW_AT_UPPER_BOUND, DW_FORM_DATA4)],
    );
    // Aggregates carry their size but no members: a member's *name* is a
    // `StringId`, and no string table reaches the backend. gdb lists a variable
    // of such a type and knows how big it is, and prints it as an aggregate
    // whose fields it cannot name.
    for (code, tag) in [
        (ABBREV_STRUCT, DW_TAG_STRUCTURE_TYPE),
        (ABBREV_UNION, DW_TAG_UNION_TYPE),
    ] {
        abbrev(
            base,
            code,
            tag,
            DW_CHILDREN_NO,
            &[(DW_AT_BYTE_SIZE, DW_FORM_DATA4)],
        );
    }

    // A file-scope object: where it was declared -- in any file of the unit,
    // so the file is a `.file` number rather than always the first -- whether
    // it is exported, and its address. A thread-local one has no address.
    let global_attrs: &[(u64, u64)] = &[
        (DW_AT_NAME, DW_FORM_STRING),
        (DW_AT_DECL_FILE, DW_FORM_UDATA),
        (DW_AT_DECL_LINE, DW_FORM_DATA4),
        (DW_AT_TYPE, DW_FORM_REF4),
        (DW_AT_EXTERNAL, DW_FORM_FLAG),
    ];
    let mut global_with_loc = global_attrs.to_vec();
    global_with_loc.push((DW_AT_LOCATION, DW_FORM_BLOCK1));
    abbrev(
        base,
        ABBREV_GLOBAL_VAR,
        DW_TAG_VARIABLE,
        DW_CHILDREN_NO,
        &global_with_loc,
    );
    abbrev(
        base,
        ABBREV_GLOBAL_VAR_NOLOC,
        DW_TAG_VARIABLE,
        DW_CHILDREN_NO,
        global_attrs,
    );

    // A qualified type: a modifier DIE over the type without it, or over
    // nothing for a qualified `void`.
    for q in &QUALIFIER_DIES {
        abbrev(
            base,
            q.abbrev,
            q.tag,
            DW_CHILDREN_NO,
            &[(DW_AT_TYPE, DW_FORM_REF4)],
        );
        abbrev(base, q.abbrev_void, q.tag, DW_CHILDREN_NO, &[]);
    }

    // Aggregates with member DIEs, in strict ascending code order
    // after `ABBREV_ATOMIC_VOID` (24).
    for (code, tag) in [
        (ABBREV_STRUCT_WITH_MEMBERS, DW_TAG_STRUCTURE_TYPE),
        (ABBREV_UNION_WITH_MEMBERS, DW_TAG_UNION_TYPE),
    ] {
        abbrev(
            base,
            code,
            tag,
            DW_CHILDREN_YES,
            &[(DW_AT_BYTE_SIZE, DW_FORM_DATA4)],
        );
    }
    abbrev(
        base,
        ABBREV_MEMBER,
        DW_TAG_MEMBER,
        DW_CHILDREN_NO,
        &[
            (DW_AT_NAME, DW_FORM_STRING),
            (DW_AT_TYPE, DW_FORM_REF4),
            (DW_AT_DATA_MEMBER_LOCATION, DW_FORM_BLOCK1),
        ],
    );
    abbrev(
        base,
        ABBREV_UNION_MEMBER,
        DW_TAG_MEMBER,
        DW_CHILDREN_NO,
        &[(DW_AT_NAME, DW_FORM_STRING), (DW_AT_TYPE, DW_FORM_REF4)],
    );
    abbrev(
        base,
        ABBREV_ANON_MEMBER,
        DW_TAG_MEMBER,
        DW_CHILDREN_NO,
        &[
            (DW_AT_TYPE, DW_FORM_REF4),
            (DW_AT_DATA_MEMBER_LOCATION, DW_FORM_BLOCK1),
        ],
    );
    abbrev(
        base,
        ABBREV_ANON_UNION_MEMBER,
        DW_TAG_MEMBER,
        DW_CHILDREN_NO,
        &[(DW_AT_TYPE, DW_FORM_REF4)],
    );

    // Subprograms and globals carrying a separate `DW_AT_linkage_name`
    // (from GCC `__asm__("label")`), in strict ascending code order (31..=34).
    let subprogram_linkage_attrs: &[(u64, u64)] = &[
        (DW_AT_EXTERNAL, DW_FORM_FLAG),
        (DW_AT_NAME, DW_FORM_STRING),
        (DW_AT_LINKAGE_NAME, DW_FORM_STRING),
        (DW_AT_DECL_FILE, DW_FORM_UDATA),
        (DW_AT_DECL_LINE, DW_FORM_DATA4),
        (DW_AT_LOW_PC, DW_FORM_ADDR),
        (DW_AT_HIGH_PC, DW_FORM_ADDR),
    ];
    let mut typed_linkage = subprogram_linkage_attrs.to_vec();
    typed_linkage.push((DW_AT_TYPE, DW_FORM_REF4));
    abbrev(
        base,
        ABBREV_SUBPROGRAM_TYPED_LINKAGE,
        DW_TAG_SUBPROGRAM,
        DW_CHILDREN_YES,
        &typed_linkage,
    );
    abbrev(
        base,
        ABBREV_SUBPROGRAM_VOID_LINKAGE,
        DW_TAG_SUBPROGRAM,
        DW_CHILDREN_YES,
        subprogram_linkage_attrs,
    );
    let global_linkage_attrs: &[(u64, u64)] = &[
        (DW_AT_NAME, DW_FORM_STRING),
        (DW_AT_LINKAGE_NAME, DW_FORM_STRING),
        (DW_AT_DECL_FILE, DW_FORM_UDATA),
        (DW_AT_DECL_LINE, DW_FORM_DATA4),
        (DW_AT_TYPE, DW_FORM_REF4),
        (DW_AT_EXTERNAL, DW_FORM_FLAG),
    ];
    let mut global_linkage_loc = global_linkage_attrs.to_vec();
    global_linkage_loc.push((DW_AT_LOCATION, DW_FORM_BLOCK1));
    abbrev(
        base,
        ABBREV_GLOBAL_VAR_LINKAGE,
        DW_TAG_VARIABLE,
        DW_CHILDREN_NO,
        &global_linkage_loc,
    );
    abbrev(
        base,
        ABBREV_GLOBAL_VAR_NOLOC_LINKAGE,
        DW_TAG_VARIABLE,
        DW_CHILDREN_NO,
        global_linkage_attrs,
    );

    abbrev(
        base,
        ABBREV_TYPEDEF,
        DW_TAG_TYPEDEF,
        DW_CHILDREN_NO,
        &[(DW_AT_NAME, DW_FORM_STRING), (DW_AT_TYPE, DW_FORM_REF4)],
    );

    abbrev(
        base,
        ABBREV_BITFIELD,
        DW_TAG_MEMBER,
        DW_CHILDREN_NO,
        &[
            (DW_AT_NAME, DW_FORM_STRING),
            (DW_AT_TYPE, DW_FORM_REF4),
            (DW_AT_BYTE_SIZE, DW_FORM_UDATA),
            (DW_AT_BIT_SIZE, DW_FORM_UDATA),
            (DW_AT_BIT_OFFSET, DW_FORM_UDATA),
            (DW_AT_DATA_MEMBER_LOCATION, DW_FORM_BLOCK1),
        ],
    );

    for (code, tag) in [
        (ABBREV_NAMED_STRUCT, DW_TAG_STRUCTURE_TYPE),
        (ABBREV_NAMED_UNION, DW_TAG_UNION_TYPE),
    ] {
        abbrev(
            base,
            code,
            tag,
            DW_CHILDREN_YES,
            &[
                (DW_AT_NAME, DW_FORM_STRING),
                (DW_AT_BYTE_SIZE, DW_FORM_DATA4),
            ],
        );
    }
    for (code, tag) in [
        (ABBREV_STRUCT_DECL, DW_TAG_STRUCTURE_TYPE),
        (ABBREV_UNION_DECL, DW_TAG_UNION_TYPE),
    ] {
        abbrev(
            base,
            code,
            tag,
            DW_CHILDREN_NO,
            &[
                (DW_AT_NAME, DW_FORM_STRING),
                (DW_AT_DECLARATION, DW_FORM_FLAG),
            ],
        );
    }
    // A zero code ends the table.
    base.push_directive(Directive::Uleb128(0));
}

/// One type DIE: the type `core` stands for, without its top-level
/// qualifiers, under the qualifiers `quals`. With none it is that type's own
/// DIE; with some it is the modifier DIE for the outermost of them.
///
/// Keyed by the unqualified type rather than by `TypeId` so that `int`,
/// `const int` and `volatile int` share one `int` DIE, and every `const int`
/// one modifier DIE, as gcc's do.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
struct DieKey {
    core: TypeId,
    quals: u32,
}

impl DieKey {
    fn quals(self) -> TypeModifiers {
        TypeModifiers::from_bits_truncate(self.quals)
    }
}

/// The type DIEs a set of functions needs, and where each one will sit.
///
/// Types are reached transitively -- a pointer needs its pointee, an array its
/// element, a qualified type the type without the qualifier. Emission follows
/// `order`, the sequence in which they were first reached, so the table does
/// not depend on hash iteration order.
struct TypeDies {
    /// DIE -> index, which names its label `.Ldie_ty<N>`. Lookup only:
    /// emission walks `order`, so hash iteration never reaches the output.
    index: HashMap<DieKey, usize>,
    /// Emission order, so a DIE is written once and the table is stable.
    order: Vec<DieKey>,
    /// Each type a DIE was asked for -> the index of its DIE.
    by_type: HashMap<TypeId, usize>,
    record_names: HashMap<TypeId, String>,
}

impl TypeDies {
    fn collect(fns: &[FnDie], globals: &[GlobalDef], types: &TypeTable) -> Self {
        let mut this = TypeDies {
            index: HashMap::new(),
            order: Vec::new(),
            by_type: HashMap::new(),
            record_names: HashMap::new(),
        };
        for g in globals.iter().filter(|g| g.decl_pos.is_some()) {
            this.add(g.typ, types);
        }
        for f in fns {
            if let Some(t) = f.ret_typ {
                this.add(t, types);
            }
            for v in &f.vars {
                this.add(v.typ, types);
            }
        }
        this
    }

    /// Record `id` and whatever it refers to; its DIE's index, or `None`
    /// for a type with no DIE.
    ///
    /// Cycles (`struct Node { struct Node *next; };`) terminate immediately
    /// because every `Pointer`/`Array`/`Struct`/`Union` registers its key in
    /// `self.index` before recursing into its pointee/element/members.
    fn add(&mut self, id: TypeId, types: &TypeTable) -> Option<usize> {
        if let Some(&n) = self.by_type.get(&id) {
            return Some(n);
        }
        // A type met only qualified is its own unqualified stand-in: its DIE
        // describes it without the qualifiers either way.
        let core = types.unqualified(id);
        let n = self.add_key(core, types.qualifiers(id), types)?;
        self.by_type.insert(id, n);
        Some(n)
    }

    fn add_key(&mut self, core: TypeId, quals: TypeModifiers, types: &TypeTable) -> Option<usize> {
        let key = DieKey {
            core,
            quals: quals.bits(),
        };
        if let Some(&n) = self.index.get(&key) {
            return Some(n);
        }
        let kind = types.kind(core);
        match outermost_qualifier(quals) {
            None => {
                if !describable(kind) {
                    return None;
                }
                let n = self.push(key);
                if matches!(kind, TypeKind::Pointer | TypeKind::Array | TypeKind::Vector) {
                    if let Some(base) = types.base_type(core) {
                        self.add(base, types);
                    }
                } else if matches!(kind, TypeKind::Struct | TypeKind::Union) {
                    // `n` is already inserted in `self.index`, so recursive
                    // pointer cycles terminate immediately on the back-edge.
                    if let Some(comp) = types.composite(core) {
                        let member_types: Vec<TypeId> =
                            comp.members.iter().map(|m| m.typ).collect();
                        for mty in member_types {
                            self.add(mty, types);
                        }
                    }
                }
                Some(n)
            }
            Some(outer) => {
                // The qualifier's DIE wraps the DIE of the rest -- of which
                // a qualified `void` has none.
                let inner = quals - outer.qual;
                if !(inner.is_empty() && kind == TypeKind::Void) {
                    self.add_key(core, inner, types)?;
                }
                // Re-check `self.index`: recursing into a self-referential
                // struct's members (e.g. `const struct Node { const struct Node *next; }`)
                // may have already pushed `key` on the way back.
                if let Some(&n) = self.index.get(&key) {
                    return Some(n);
                }
                Some(self.push(key))
            }
        }
    }

    fn push(&mut self, key: DieKey) -> usize {
        let n = self.order.len();
        self.index.insert(key, n);
        self.order.push(key);
        n
    }

    fn label(&self, id: TypeId) -> Option<String> {
        self.by_type.get(&id).map(|&n| die_label(n))
    }
}

fn die_label(n: usize) -> String {
    format!(".Ldie_ty{}", n)
}

/// Whether this kind of type has a DIE shape in the abbreviation table.
fn describable(kind: TypeKind) -> bool {
    matches!(
        kind,
        TypeKind::Bool
            | TypeKind::Char
            | TypeKind::Short
            | TypeKind::Int
            | TypeKind::Long
            | TypeKind::LongLong
            | TypeKind::Int128
            | TypeKind::Float16
            | TypeKind::Float
            | TypeKind::Double
            | TypeKind::LongDouble
            | TypeKind::Float128
            | TypeKind::Complex
            | TypeKind::Vector
            | TypeKind::Enum
            | TypeKind::Pointer
            | TypeKind::Array
            | TypeKind::Struct
            | TypeKind::Union
    )
}

/// The DWARF encoding for a scalar: how a debugger should interpret its bytes.
fn base_encoding(id: TypeId, types: &TypeTable) -> u64 {
    if types.is_complex_float(id) {
        return DW_ATE_COMPLEX_FLOAT;
    }
    if types.is_complex_integer(id) {
        return DW_ATE_LO_USER;
    }
    match types.kind(id) {
        TypeKind::Bool => DW_ATE_BOOLEAN,
        TypeKind::Float16
        | TypeKind::Float
        | TypeKind::Double
        | TypeKind::LongDouble
        | TypeKind::Float128 => DW_ATE_FLOAT,
        TypeKind::Char => {
            if types.is_unsigned(id) {
                DW_ATE_UNSIGNED_CHAR
            } else {
                DW_ATE_SIGNED_CHAR
            }
        }
        _ => {
            if types.is_unsigned(id) {
                DW_ATE_UNSIGNED
            } else {
                DW_ATE_SIGNED
            }
        }
    }
}

/// A CU-relative reference to another DIE (`DW_FORM_ref4`).
fn type_ref<I: LirInst + EmitAsm>(base: &mut CodeGenBase<I>, label: &str) {
    base.push_directive(Directive::SymDifference {
        size: OperandSize::B32,
        end: Symbol::local(label),
        start: Symbol::local(".Ldebug_info0"),
        addend: 0,
    });
}

/// Emit one DIE per collected type.
fn emit_type_dies<I: LirInst + EmitAsm>(
    base: &mut CodeGenBase<I>,
    dies: &TypeDies,
    types: &TypeTable,
    strings: &crate::strings::StringTable,
) {
    for (n, &key) in dies.order.iter().enumerate() {
        base.push_directive(Directive::local_label(die_label(n)));
        if let Some(outer) = outermost_qualifier(key.quals()) {
            let inner = DieKey {
                core: key.core,
                quals: (key.quals() - outer.qual).bits(),
            };
            match dies.index.get(&inner) {
                Some(&m) => {
                    base.push_directive(Directive::Uleb128(outer.abbrev));
                    type_ref(base, &die_label(m));
                }
                None => base.push_directive(Directive::Uleb128(outer.abbrev_void)),
            }
            continue;
        }
        let id = key.core;
        let size = types.byte_size(id).to_i64();
        match types.kind(id) {
            TypeKind::Pointer => match types
                .base_type(id)
                .and_then(|b| dies.record_names.get(&b).cloned().or_else(|| dies.label(b)))
            {
                Some(pointee) => {
                    base.push_directive(Directive::Uleb128(ABBREV_POINTER));
                    base.push_directive(Directive::Byte(size));
                    type_ref(base, &pointee);
                }
                None => {
                    base.push_directive(Directive::Uleb128(ABBREV_POINTER_VOID));
                    base.push_directive(Directive::Byte(size));
                }
            },
            TypeKind::Array | TypeKind::Vector => {
                let elem = types.base_type(id).and_then(|b| dies.label(b));
                let Some(elem) = elem else {
                    // No element DIE: describe it as an opaque block of bytes
                    // rather than claiming an element type it does not have.
                    base.push_directive(Directive::Uleb128(ABBREV_STRUCT));
                    base.push_directive(Directive::Long(size));
                    continue;
                };
                base.push_directive(Directive::Uleb128(ABBREV_ARRAY));
                type_ref(base, &elem);
                // One subrange child giving the last valid index.
                let elem_size = types
                    .base_type(id)
                    .map(|b| types.byte_size(b).to_i64())
                    .unwrap_or(1)
                    .max(1);
                base.push_directive(Directive::Uleb128(ABBREV_SUBRANGE));
                base.push_directive(Directive::Long((size / elem_size - 1).max(0)));
                base.push_directive(Directive::Byte(0)); // end of children
            }
            TypeKind::Struct | TypeKind::Union => {
                let is_struct = types.kind(id) == TypeKind::Struct;
                let record = types.composite(id).unwrap();
                let tag = record.tag.map(|name| strings.get(name));
                // A declaration must be distinguishable from an empty
                // definition so a debugger can find it in another unit.
                if let Some(name) = tag.filter(|_| !record.is_complete) {
                    base.push_directive(Directive::Uleb128(if is_struct {
                        ABBREV_STRUCT_DECL
                    } else {
                        ABBREV_UNION_DECL
                    }));
                    base.push_directive(Directive::Asciz(name.to_string()));
                    base.push_directive(Directive::Byte(1));
                    continue;
                }
                let code = match (is_struct, tag) {
                    (true, Some(_)) => ABBREV_NAMED_STRUCT,
                    (false, Some(_)) => ABBREV_NAMED_UNION,
                    (true, None) => ABBREV_STRUCT_WITH_MEMBERS,
                    (false, None) => ABBREV_UNION_WITH_MEMBERS,
                };
                base.push_directive(Directive::Uleb128(code));
                if let Some(name) = tag {
                    base.push_directive(Directive::Asciz(name.to_string()));
                }
                base.push_directive(Directive::Long(size));
                for m in &record.members {
                    let name = strings.get(m.name);
                    if m.is_bitfield() && record.reverse_order {
                        continue; // DWARF 2 cannot express reversed storage order.
                    }
                    if name.is_empty()
                        && !matches!(types.kind(m.typ), TypeKind::Struct | TypeKind::Union)
                    {
                        continue;
                    }
                    let name = (!name.is_empty()).then_some(name);
                    let Some(ty) = dies.label(m.typ) else {
                        continue;
                    };
                    let offset = m.offset.get();
                    let field = m.bitfield;
                    let code = match (is_struct, name, field) {
                        (_, _, Some(_)) => ABBREV_BITFIELD,
                        (true, Some(_), _) => ABBREV_MEMBER,
                        (true, None, _) => ABBREV_ANON_MEMBER,
                        (false, Some(_), _) => ABBREV_UNION_MEMBER,
                        (false, None, _) => ABBREV_ANON_UNION_MEMBER,
                    };
                    base.push_directive(Directive::Uleb128(code));
                    if let Some(name) = name {
                        base.push_directive(Directive::Asciz(name.to_string()));
                    }
                    type_ref(base, &ty);
                    if let Some(bits) = field {
                        // DWARF 2 counts from the MSB of the access span.
                        let high = bits.access_bytes * 8 - bits.bit_offset - bits.bit_width;
                        for n in [bits.access_bytes, bits.bit_width, high] {
                            base.push_directive(Directive::Uleb128(n.into()));
                        }
                    }
                    if is_struct || field.is_some() {
                        base.push_directive(Directive::Byte(1 + uleb128_len(offset) as i64));
                        base.push_directive(Directive::Byte(DW_OP_PLUS_UCONST));
                        base.push_directive(Directive::Uleb128(offset));
                    }
                }
                base.push_directive(Directive::Byte(0)); // end of children
            }
            _ => {
                base.push_directive(Directive::Uleb128(ABBREV_BASE_TYPE));
                base.push_directive(Directive::Asciz(types.format_type(id, None)));
                base.push_directive(Directive::Byte(size));
                base.push_directive(Directive::Byte(base_encoding(id, types) as i64));
            }
        }
    }
}

/// Emit the DIEs for one function and the variables inside it.
fn emit_fn_die<I: LirInst + EmitAsm>(base: &mut CodeGenBase<I>, f: &FnDie, dies: &TypeDies) {
    let ret = f.ret_typ.and_then(|t| dies.label(t));
    let linkage_name = f
        .c_name
        .as_deref()
        .filter(|&c| c != f.name)
        .map(|_| f.name.as_str());
    let src_name = f.c_name.as_deref().unwrap_or(&f.name);
    base.push_directive(Directive::Uleb128(
        match (ret.is_some(), linkage_name.is_some()) {
            (true, true) => ABBREV_SUBPROGRAM_TYPED_LINKAGE,
            (false, true) => ABBREV_SUBPROGRAM_VOID_LINKAGE,
            (true, false) => ABBREV_SUBPROGRAM_TYPED,
            (false, false) => ABBREV_SUBPROGRAM_VOID,
        },
    ));
    base.push_directive(Directive::Byte(if f.external { 1 } else { 0 }));
    base.push_directive(Directive::Asciz(src_name.to_string()));
    if let Some(link) = linkage_name {
        base.push_directive(Directive::Asciz(link.to_string()));
    }
    base.push_directive(Directive::Uleb128(f.decl_file.into()));
    base.push_directive(Directive::Long(f.decl_line as i64));
    base.push_directive(Directive::QuadSym(base.global_sym(&f.name)));
    base.push_directive(Directive::QuadSym(Symbol::local(&f.end_label)));
    if let Some(r) = ret {
        type_ref(base, &r);
    }

    // Two variables may share a source name: an inner block shadowing an outer
    // one, or a local shadowing a parameter. Their DIEs are siblings here --
    // there are no `DW_TAG_lexical_block` DIEs yet to nest them in -- and two
    // siblings with the same `DW_AT_name` leave a debugger to pick one. gdb
    // picks the last, so `print x` at a point where the *outer* `x` is in
    // scope answered with the inner one's value: a wrong answer, silently.
    //
    // Where a name collides, every DIE carrying it keeps the linearizer's
    // uniquing suffix instead, so `x.4` and `x.9` name one variable each. That
    // is not what a debugger should show -- the real fix is lexical blocks --
    // but every variable stays reachable and none of them answers to a name
    // that means another.
    let display: Vec<&str> = {
        let mut seen: HashMap<&str, usize> = HashMap::new();
        for v in &f.vars {
            *seen.entry(debug_name(&v.name)).or_insert(0) += 1;
        }
        f.vars
            .iter()
            .map(|v| {
                let short = debug_name(&v.name);
                if seen.get(short).copied().unwrap_or(0) > 1 {
                    v.name.as_str()
                } else {
                    short
                }
            })
            .collect()
    };

    for (v, name) in f.vars.iter().zip(display) {
        // Without a type DIE there is nothing for a debugger to interpret the
        // bytes as, so the variable is left out rather than described wrongly.
        let Some(ty) = dies.label(v.typ) else {
            continue;
        };
        let code = match (v.is_param, v.loc.is_some()) {
            (true, true) => ABBREV_PARAM_LOC,
            (true, false) => ABBREV_PARAM_NOLOC,
            (false, true) => ABBREV_VAR_LOC,
            (false, false) => ABBREV_VAR_NOLOC,
        };
        base.push_directive(Directive::Uleb128(code));
        base.push_directive(Directive::Asciz(name.to_string()));
        // A variable has no position of its own yet; it is in its function's
        // file.
        base.push_directive(Directive::Uleb128(f.decl_file.into()));
        base.push_directive(Directive::Long(v.decl_line as i64));
        type_ref(base, &ty);
        if let Some(loc) = v.loc {
            // A `DW_FORM_block1` expression: one byte of length, then
            // `DW_OP_breg<reg>` and a signed offset. Naming the base register
            // directly rather than going through `DW_AT_frame_base` keeps this
            // true for a frame whose locals are not addressed from the frame
            // pointer.
            //
            // The length is computed rather than measured between labels: a
            // label pair would have to be unique across every variable in the
            // translation unit, and one keyed by register and offset collides
            // the moment two functions put a variable in the same place.
            base.push_directive(Directive::Byte(1 + sleb128_len(loc.offset) as i64));
            base.push_directive(Directive::Byte(DW_OP_BREG0 + loc.reg as i64));
            base.push_directive(Directive::Sleb128(loc.offset));
        }
    }

    base.push_directive(Directive::Byte(0)); // end of this subprogram's children
}

/// Emit the DIE for each file-scope object of the unit, in definition order.
///
/// ld finds the source location of a reference from data by the variable
/// whose address range holds it, so without these a link warning about a
/// symbol referenced from an initializer (binutils' `beginwarn`) named a
/// section offset where gcc's objects give the file and line.
fn emit_global_dies<I: LirInst + EmitAsm>(
    base: &mut CodeGenBase<I>,
    globals: &[GlobalDef],
    dies: &TypeDies,
) {
    for g in globals {
        let (Some(pos), Some(ty)) = (g.decl_pos, dies.label(g.typ)) else {
            continue;
        };
        let linkage_name = g
            .c_name
            .as_deref()
            .filter(|&c| c != g.name)
            .map(|_| g.name.as_str());
        let src_name = g.c_name.as_deref().unwrap_or(&g.name);
        base.push_directive(Directive::Uleb128(
            match (g.is_thread_local, linkage_name.is_some()) {
                (true, true) => ABBREV_GLOBAL_VAR_NOLOC_LINKAGE,
                (false, true) => ABBREV_GLOBAL_VAR_LINKAGE,
                (true, false) => ABBREV_GLOBAL_VAR_NOLOC,
                (false, false) => ABBREV_GLOBAL_VAR,
            },
        ));
        base.push_directive(Directive::Asciz(src_name.to_string()));
        if let Some(link) = linkage_name {
            base.push_directive(Directive::Asciz(link.to_string()));
        }
        let (eff_stream, eff_line, _) = crate::diag::resolve_position(pos);
        let file = base.source_files.file_of(eff_stream).unwrap_or(0);
        base.push_directive(Directive::Uleb128(file.into()));
        base.push_directive(Directive::Long(i64::from(eff_line)));
        type_ref(base, &ty);
        base.push_directive(Directive::Byte(if g.is_static { 0 } else { 1 }));
        if !g.is_thread_local {
            // `DW_OP_addr` and the eight-byte address: a nine-byte block.
            base.push_directive(Directive::Byte(9));
            base.push_directive(Directive::Byte(DW_OP_ADDR));
            base.push_directive(Directive::QuadSym(base.global_sym(&g.name)));
        }
    }
}

/// The name a debugger should show, without the linearizer's uniquing suffix.
///
/// A local is keyed as `c.4` in `func.locals` -- the trailing number keeps two
/// `c`s in different scopes apart. C identifiers cannot contain a `.`, so
/// everything from the last one is the compiler's and not the programmer's.
pub fn debug_name(name: &str) -> &str {
    match name.rsplit_once('.') {
        Some((head, tail)) if !head.is_empty() && tail.bytes().all(|b| b.is_ascii_digit()) => head,
        _ => name,
    }
}

/// How many bytes `.sleb128 v` occupies.
///
/// Needed because a `DW_FORM_block1` location expression states its own length
/// up front, and the assembler will not compute it for us without a label pair
/// that would have to be unique across the whole unit.
fn sleb128_len(mut v: i64) -> usize {
    let mut n = 1;
    loop {
        let byte = (v & 0x7f) as u8;
        v >>= 7;
        // The encoding stops when the remaining bits are all copies of the
        // sign bit already carried by this byte.
        let done = (v == 0 && byte & 0x40 == 0) || (v == -1 && byte & 0x40 != 0);
        if done {
            return n;
        }
        n += 1;
    }
}

/// How many bytes `.uleb128 v` occupies.
fn uleb128_len(mut v: u64) -> usize {
    let mut n = 1;
    while v >= 0x80 {
        v >>= 7;
        n += 1;
    }
    n
}

/// What the compile-unit DIE says about the translation unit as a whole.
pub struct UnitInfo<'a> {
    pub producer: &'a str,
    pub source_name: &'a str,
    pub comp_dir: &'a str,
    /// Labels bounding the unit's code; `None` for a file with no functions.
    pub low_pc_label: Option<&'a str>,
    pub high_pc_label: Option<&'a str>,
    /// The unit's objects; those declared at file scope get a DIE.
    pub globals: &'a [GlobalDef],
    pub typedefs: &'a [(crate::strings::StringId, TypeId)],
    /// String table for resolving struct/union member names.
    pub strings: &'a crate::strings::StringTable,
}

pub fn generate_debug_info<I: LirInst + EmitAsm>(
    base: &mut CodeGenBase<I>,
    unit: &UnitInfo<'_>,
    fns: &[FnDie],
    types: &TypeTable,
) {
    let UnitInfo {
        producer,
        source_name,
        comp_dir,
        low_pc_label,
        high_pc_label,
        globals,
        typedefs,
        strings,
    } = *unit;
    let mut dies = TypeDies::collect(fns, globals, types);
    for &(_, typ) in typedefs {
        dies.add(typ, types);
    }
    // Switch to .debug_info section
    base.push_directive(Directive::DebugInfo);

    // Unit length (will be computed by assembler/linker)
    // Use label arithmetic: .Ldebug_info_end - .Ldebug_info_start
    base.push_directive(Directive::local_label(".Ldebug_info0"));
    base.push_directive(Directive::SymDifference {
        size: OperandSize::B32,
        end: Symbol::local(".Ldebug_info_end"),
        start: Symbol::local(".Ldebug_info_start"),
        addend: 0,
    });
    base.push_directive(Directive::local_label(".Ldebug_info_start"));

    // DWARF version (2)
    base.push_directive(Directive::TwoBytes(2));

    // Abbrev offset: this object's own table, by a relocatable reference.
    // The linker packs every object's `.debug_abbrev` end to end, as it does
    // `.debug_line` (see `DW_AT_stmt_list` below), so a literal 0 names the
    // first object's table. c17's tables are all alike, which hid it until a
    // c17 unit was linked after a g++ one (dpkg's dselect).
    base.push_directive(Directive::LongSym(Symbol::local(".Ldebug_abbrev0")));

    // Address size (8 bytes for 64-bit)
    base.push_directive(Directive::Byte(8));

    // Compile unit DIE using abbreviation code 1
    base.push_directive(Directive::Uleb128(1));

    // DW_AT_producer (inline string)
    base.push_directive(Directive::Asciz(producer.to_string()));

    // DW_AT_language (C99 = 12)
    base.push_directive(Directive::Long(DW_LANG_C99 as i64));

    // DW_AT_name (source filename)
    base.push_directive(Directive::Asciz(escape_path(source_name)));

    // DW_AT_comp_dir (compilation directory)
    base.push_directive(Directive::Asciz(escape_path(comp_dir)));

    // DW_AT_stmt_list: this unit's own line program.
    //
    // A relocatable reference, not a literal 0. The assembler builds one line
    // program per object from the `.loc` directives, and the linker packs them
    // into `.debug_line` one after another -- so only the first object's
    // program sits at offset 0. Every unit claiming 0 made every unit share the
    // first one's line table: in a 56-unit link of sparse, exactly one file
    // resolved to source lines and the other 55 reported none, which reads
    // like missing debug info rather than a misdirected offset.
    base.push_directive(Directive::LongSym(Symbol::local(".Ldebug_line0")));

    // DW_AT_low_pc (start of code)
    // Use 0 for data-only files with no code section
    if let Some(label) = low_pc_label {
        base.push_directive(Directive::QuadSym(Symbol::local(label)));
    } else {
        base.push_directive(Directive::Quad(0));
    }

    // DW_AT_high_pc (end of code)
    // Use 0 for data-only files with no code section
    if let Some(label) = high_pc_label {
        base.push_directive(Directive::QuadSym(Symbol::local(label)));
    } else {
        base.push_directive(Directive::Quad(0));
    }

    // The compile unit's children: every type the objects and functions
    // mention, then the objects, then the functions. A zero byte closes the
    // list.
    for (i, &(name, typ)) in typedefs.iter().enumerate() {
        if let Some(label) = dies.label(typ) {
            // The type table canonicalizes aliases. Name a record
            // pointee by its first file-scope record typedef.
            if matches!(types.kind(typ), TypeKind::Struct | TypeKind::Union) {
                let alias = format!(".Ldie_alias{i}");
                dies.record_names
                    .entry(typ)
                    .or_insert_with(|| alias.clone());
                base.push_directive(Directive::local_label(&alias));
            }
            base.push_directive(Directive::Uleb128(ABBREV_TYPEDEF));
            base.push_directive(Directive::Asciz(strings.get(name).to_string()));
            type_ref(base, &label);
        }
    }
    emit_type_dies(base, &dies, types, strings);
    emit_global_dies(base, globals, &dies);
    for f in fns {
        emit_fn_die(base, f, &dies);
    }
    base.push_directive(Directive::Byte(0));

    // End label for unit length computation
    base.push_directive(Directive::local_label(".Ldebug_info_end"));

    // The label `DW_AT_stmt_list` names. Entering the section is enough to
    // anchor it at the start of this object's contribution; the assembler
    // appends the line program it builds from the `.loc` directives after it.
    base.push_directive(Directive::DebugLine);
    base.push_directive(Directive::local_label(".Ldebug_line0"));
}

#[cfg(test)]
mod tests {
    /// DWARF formal parameters keep declaration order (even when promoted),
    /// `__`-prefixed user locals are preserved, and `VERBATIM_MARKER` is
    /// stripped from `DW_AT_name`.
    #[test]
    fn dwarf_preserves_param_order_user_dunder_locals_and_strips_verbatim_marker() {
        let asm = crate::test_compile::asm_for(
            "dwarf_arch7.c",
            "int counter __asm__(\"real_counter\") = 3;\n\
             int f(int zeta, int alpha, int mid) {\n\
               volatile int __x = zeta;\n\
               return __x + alpha + mid + counter;\n\
             }\n",
            &["--target=x86_64-linux-gnu", "-g", "-O2"],
        );
        assert!(
            !asm.contains('\x01'),
            "DWARF must never emit raw VERBATIM_MARKER (0x01) bytes:\n{asm}"
        );
        assert!(
            asm.contains(".asciz \"real_counter\""),
            "asm-labeled global should emit clean name:\n{asm}"
        );
        assert!(
            asm.contains(".asciz \"__x\""),
            "user local __x must not be dropped from DWARF:\n{asm}"
        );
        let p_zeta = asm.find(".asciz \"zeta\"").expect("missing param zeta");
        let p_alpha = asm.find(".asciz \"alpha\"").expect("missing param alpha");
        let p_mid = asm.find(".asciz \"mid\"").expect("missing param mid");
        assert!(
            p_zeta < p_alpha && p_alpha < p_mid,
            "parameters must appear in declaration order (zeta < alpha < mid)"
        );
    }

    /// `-g -O0` emits `DW_ATE_complex_float` for complex types,
    /// `DW_TAG_member` children for structs/unions (including self-referential
    /// pointer cycles), base-type DIEs for `__int128`/`_Float16`/`_Float128`,
    /// and real `DW_AT_location`s for scalar parameters and locals.
    #[test]
    fn dwarf_call10_members_complex_and_o0_locations() {
        let asm = crate::test_compile::asm_for(
            "dwarf_call10.c",
            "struct Node { int val; struct Node *next; };\n\
             struct Pt { int x; int y; };\n\
             int helper(int a, struct Pt *p, double d) {\n\
               struct Pt local = { 7, 8 };\n\
               struct Node n = { a, 0 };\n\
               _Complex double z = 1.0 + 2.0i;\n\
               __int128 big = a;\n\
               int sum = a + local.x + p->y + n.val + (int)d + (int)__real__(z) + (int)big;\n\
               return sum;\n\
             }\n",
            &["--target=x86_64-linux-gnu", "-g", "-O0"],
        );
        // Complex base type uses DW_ATE_complex_float (3), not DW_ATE_float (4).
        let cx_idx = asm
            .find(".asciz \"double _Complex\"")
            .expect("missing double _Complex DIE");
        let cx_tail = &asm[cx_idx..cx_idx + 80];
        assert!(
            cx_tail.contains(".byte 16") && cx_tail.contains(".byte 3"),
            "double _Complex must use DW_ATE_complex_float (3):\n{cx_tail}"
        );
        // __int128 gets a base-type DIE.
        assert!(
            asm.contains(".asciz \"__int128\""),
            "missing __int128 base-type DIE:\n{asm}"
        );
        // Struct member names appear in `.debug_info`.
        for field in ["val", "next", "x", "y"] {
            assert!(
                asm.contains(&format!(".asciz \"{field}\"")),
                "missing DW_TAG_member for `{field}`:\n{asm}"
            );
        }
        // At -g -O0, scalar parameters and `sum` get real locations (ABBREV_PARAM_LOC=4,
        // ABBREV_VAR_LOC=6), not NOLOC (5 / 7).
        let debug_info = asm
            .split_once(".section .debug_info")
            .expect("missing .debug_info")
            .1;
        for param in ["a", "p", "d"] {
            let needle = format!(".uleb128 4\n    .asciz \"{param}\"");
            assert!(
                debug_info.contains(&needle),
                "parameter `{param}` must have DW_AT_location (abbrev 4) at -g -O0:\n{debug_info}"
            );
        }
        assert!(
            debug_info.contains(".uleb128 6\n    .asciz \"sum\""),
            "local `sum` must appear with DW_AT_location (abbrev 6) at -g -O0:\n{debug_info}"
        );
    }

    /// Regression for fresh-eyes findings #4, #5, #7, #10:
    /// - Self-referential qualified structs emit no duplicate `DW_TAG_const_type`.
    /// - Anonymous union members emit `ABBREV_ANON_MEMBER` (29).
    /// - GNU `_Complex int` uses `DW_ATE_lo_user` (0x80), not `DW_ATE_signed`.
    #[test]
    fn dwarf_qualified_self_ref_anon_member_and_complex_int() {
        let asm = crate::test_compile::asm_for(
            "dwarf_edge.c",
            "struct Node { const struct Node *next; union { int u_i; float u_f; }; };\n\
             const struct Node g_node;\n\
             int probe(_Complex int ci) {\n\
               return __real__(ci) + g_node.u_i;\n\
             }\n",
            &["--target=x86_64-linux-gnu", "-g", "-O0"],
        );
        let debug_info = asm
            .split_once(".section .debug_info")
            .expect("missing .debug_info")
            .1;
        // Exactly one `DW_TAG_const_type` (abbrev 17) for `const struct Node`.
        let const_dies = debug_info.matches("\n    .uleb128 17\n").count();
        assert_eq!(
            const_dies, 1,
            "must emit exactly one DW_TAG_const_type DIE for self-referential const struct:\n{debug_info}"
        );
        // Anonymous union member is emitted (abbrev 29) and its fields appear.
        assert!(
            debug_info.contains("\n    .uleb128 29\n")
                && debug_info.contains(".asciz \"u_i\"")
                && debug_info.contains(".asciz \"u_f\""),
            "anonymous union member must be emitted in DWARF:\n{debug_info}"
        );
        // `_Complex int` uses DW_ATE_lo_user (128).
        let ci_idx = debug_info
            .find(".asciz \"int _Complex\"")
            .expect("missing int _Complex DIE");
        let ci_tail = &debug_info[ci_idx..ci_idx + 80];
        assert!(
            ci_tail.contains(".byte 8") && ci_tail.contains(".byte 128"),
            "int _Complex must use DW_ATE_lo_user (128):\n{ci_tail}"
        );
    }

    /// asm-labeled functions and globals keep clean section names
    /// under `-ffunction-sections -fdata-sections` (no 0x01 bytes) and emit
    /// both `DW_AT_name` (C name) and `DW_AT_linkage_name` (asm label).
    #[test]
    fn becore4_asm_label_sections_and_dwarf_linkage_name() {
        let asm = crate::test_compile::asm_for(
            "becore4.c",
            "int g __asm__(\"real_g\") = 7;\n\
             int f(int x) __asm__(\"real_f\");\n\
             int f(int x) { return x + g; }\n",
            &[
                "--target=x86_64-linux-gnu",
                "-g",
                "-O1",
                "-ffunction-sections",
                "-fdata-sections",
            ],
        );
        assert!(
            !asm.contains('\x01'),
            "assembly must never contain in-band 0x01 marker:\n{asm}"
        );
        assert!(
            asm.contains(".section .text.real_f,\"ax\""),
            "expected clean .text.real_f section:\n{asm}"
        );
        assert!(
            asm.contains(".section .data.real_g,\"aw\""),
            "expected clean .data.real_g section:\n{asm}"
        );
        assert!(
            asm.contains(".asciz \"f\"") && asm.contains(".asciz \"real_f\""),
            "expected DWARF DW_AT_name \"f\" and DW_AT_linkage_name \"real_f\":\n{asm}"
        );
        assert!(
            asm.contains(".asciz \"g\"") && asm.contains(".asciz \"real_g\""),
            "expected DWARF DW_AT_name \"g\" and DW_AT_linkage_name \"real_g\":\n{asm}"
        );
    }

    /// on Mach-O, `__asm__("...")` suppresses the leading `_`
    /// prefix for definitions, calls, and extern references without any
    /// in-band sentinel byte.
    #[test]
    fn becore4_macho_asm_label_suppresses_underscore() {
        let src = "int ext_u(void) __asm__(\"_fputs\");\n\
                   int ext_p(void) __asm__(\"plain_ext\");\n\
                   int def_p(void) __asm__(\"plain_def\");\n\
                   int def_p(void) { return ext_u() + ext_p(); }\n\
                   int normal_fn(void) { return def_p(); }\n";
        for target in [
            "--target=x86_64-apple-darwin",
            "--target=aarch64-apple-darwin",
        ] {
            let asm = crate::test_compile::asm_for("becore4_macho.c", src, &[target, "-O1"]);
            assert!(
                !asm.contains('\x01'),
                "Mach-O asm must not contain 0x01 ({target}):\n{asm}"
            );
            assert!(
                !asm.contains("__fputs"),
                "__asm__(\"_fputs\") must not double-prefix ({target}):\n{asm}"
            );
            assert!(
                asm.contains("_fputs"),
                "expected verbatim _fputs reference ({target}):\n{asm}"
            );
            assert!(
                !asm.contains("_plain_ext") && asm.contains("plain_ext"),
                "__asm__(\"plain_ext\") must not get leading underscore ({target}):\n{asm}"
            );
            assert!(
                !asm.contains("_plain_def") && asm.contains("plain_def:"),
                "__asm__(\"plain_def\") must not get leading underscore ({target}):\n{asm}"
            );
            assert!(
                asm.contains("_normal_fn:"),
                "normal Mach-O symbol must still get leading underscore ({target}):\n{asm}"
            );
        }
    }
}
