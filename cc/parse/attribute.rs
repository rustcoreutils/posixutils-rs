//
// Copyright (c) 2025-2026 Jeff Garzik
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//
// GCC __attribute__ parsing: the attribute argument grammar, the
// AttributeList a declaration collects, and the pending attribute slots
// they feed while a declarator is built
//

use super::ast::{Expr, ExprKind, UnaryOp};
use super::parser::Parser;
use crate::diag;
use crate::strings::StringId;
use crate::symbol::Namespace;
use crate::target::ByteOrder;
use crate::token::lexer::{payload_text, Position, TokenType};
use crate::types::{TypeId, TypeKind, TypeModifiers};
use gettextrs::gettext;
use std::fmt;

/// The `-Wno-<name>` group the unimplemented-attribute warnings belong to.
pub(crate) const ATTRIBUTE_WARNING: &str = "attributes";

/// What gcc says of an attribute only a function may carry when it is
/// written on a declarator that declares no function.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum FunctionOnly {
    /// A declaration's attribute: "'X' attribute ignored" anywhere else, a
    /// pointer to a function included.
    Declaration,
    /// `const`, which a pointer to a function may carry too.
    Const,
    /// `malloc`, in its own words.
    Malloc,
    /// An attribute of a function type: "'X' attribute only applies to
    /// function types", unless the type is a function's or a pointer to one.
    FunctionType,
    /// `no_instrument_function`, which gcc refuses.
    Refused,
}

/// The attributes c17 recognises that only a function may carry, by gcc's
/// verdict on one written anywhere else.
const FUNCTION_ONLY: &[(&str, FunctionOnly)] = &[
    ("access", FunctionOnly::FunctionType),
    ("alloc_align", FunctionOnly::FunctionType),
    ("alloc_size", FunctionOnly::FunctionType),
    ("always_inline", FunctionOnly::Declaration),
    ("artificial", FunctionOnly::Declaration),
    ("assume_aligned", FunctionOnly::FunctionType),
    ("cold", FunctionOnly::Declaration),
    ("const", FunctionOnly::Const),
    ("constructor", FunctionOnly::Declaration),
    ("destructor", FunctionOnly::Declaration),
    ("error", FunctionOnly::Declaration),
    ("flatten", FunctionOnly::Declaration),
    ("format", FunctionOnly::FunctionType),
    ("format_arg", FunctionOnly::FunctionType),
    ("function_return", FunctionOnly::Declaration),
    ("gnu_inline", FunctionOnly::Declaration),
    ("hot", FunctionOnly::Declaration),
    ("indirect_branch", FunctionOnly::Declaration),
    ("leaf", FunctionOnly::Declaration),
    ("malloc", FunctionOnly::Malloc),
    ("no_address_safety_analysis", FunctionOnly::Declaration),
    ("no_caller_saved_registers", FunctionOnly::FunctionType),
    ("no_instrument_function", FunctionOnly::Refused),
    ("no_profile_instrument_function", FunctionOnly::Declaration),
    ("no_sanitize", FunctionOnly::Declaration),
    ("no_sanitize_address", FunctionOnly::Declaration),
    ("no_sanitize_coverage", FunctionOnly::Declaration),
    ("no_sanitize_thread", FunctionOnly::Declaration),
    ("no_sanitize_undefined", FunctionOnly::Declaration),
    ("no_stack_protector", FunctionOnly::Declaration),
    ("noclone", FunctionOnly::Declaration),
    ("noinline", FunctionOnly::Declaration),
    ("noipa", FunctionOnly::Declaration),
    ("nonnull", FunctionOnly::FunctionType),
    ("optimize", FunctionOnly::Declaration),
    ("pure", FunctionOnly::Declaration),
    ("returns_nonnull", FunctionOnly::FunctionType),
    ("sentinel", FunctionOnly::FunctionType),
    ("stack_protect", FunctionOnly::Declaration),
    ("target", FunctionOnly::Declaration),
    ("target_clones", FunctionOnly::Declaration),
    ("warn_unused_result", FunctionOnly::FunctionType),
    ("warning", FunctionOnly::Declaration),
    ("zero_call_used_regs", FunctionOnly::Refused),
];

/// gcc's verdict on the function-only attribute `name`, if it is one.
fn function_only(name: &str) -> Option<(&'static str, FunctionOnly)> {
    let name = name.trim_matches('_');
    FUNCTION_ONLY
        .binary_search_by(|(n, _)| (*n).cmp(name))
        .ok()
        .map(|i| FUNCTION_ONLY[i])
}

// GCC __attribute__ Support

/// An argument to a GCC __attribute__
#[derive(Debug, Clone, PartialEq)]
pub enum AttributeArg {
    /// A name the attribute reads as a name rather than a value: `printf` in
    /// `format(printf, 1, 2)`, `QI` in `mode(QI)`, `fn` in `cleanup(fn)`.
    /// Only ever the first argument of an attribute that is not
    /// integer-valued; see [`AttrArgs`].
    Ident(String),
    /// String literal argument (e.g., `"default"`), adjacent literals joined
    String(String),
    /// An integer constant expression, already folded: `16` in `aligned(16)`,
    /// but equally `0x40`, `16UL`, an enumerator or `sizeof(long double)`
    Int(i128),
    /// An argument that is no integer constant, as gcc's reports give it:
    /// its spelling, its type, and whether that is an integer type (a
    /// variable) rather than another (a string, a floating constant, an
    /// address).
    Other {
        spelled: String,
        typ: String,
        integral: bool,
    },
}

/// A `format` or `format_arg` attribute as written, for
/// `Parser::check_format_uses`.
#[derive(Debug, Clone)]
pub struct FormatUse {
    /// `format` or `format_arg`.
    pub name: &'static str,
    pub args: Vec<AttributeArg>,
    pub pos: Position,
}

/// The largest alignment `aligned` may request: gcc's object-file maximum,
/// 2^28 bytes.
pub(super) const MAX_ATTR_ALIGN: i128 = 1 << 28;

/// How an attribute's arguments are read.
///
/// gcc parses every argument of an attribute it knows as an
/// assignment-expression, keeping a leading bare identifier as a name for the
/// attributes that want one; what the attribute *is* decides whether that
/// name is allowed and what a value that is not an integer constant means.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
enum AttrArgs {
    /// Every argument is an integer constant expression.
    Integers(IntArgRole),
    /// A leading name, then strings and integer constants: `format(printf,
    /// 1, 2)`, `mode(QI)`, `section("x")`.
    General,
    /// `cleanup(fn)`: exactly one argument, the name of a function.
    Cleanup,
    /// Expressions only, a leading name among them: `malloc(dealloc, n)`
    /// and `copy(decl)`, whose name must be declared -- gcc reads them as
    /// expressions and refuses an undeclared one.
    Expressions,
    /// Strings and integer constant expressions, a name among them read as
    /// the value it names: `patchable_function_entry(N, M)`.
    Values,
    /// `format(archetype, n, m)` and `format_arg(n)`: a leading name for
    /// `format`, then expressions, each kept whatever it is, for the checks
    /// against the function's parameters (`Parser::check_format_uses`).
    Format,
    /// An attribute c17 does not recognise, whose arguments are not read.
    Unknown,
}

impl AttrArgs {
    fn of(name: &str, recognised: bool) -> Self {
        if !recognised {
            return AttrArgs::Unknown;
        }
        match name.trim_matches('_') {
            "aligned" => AttrArgs::Integers(IntArgRole::Alignment),
            "vector_size" => AttrArgs::Integers(IntArgRole::VectorSize),
            "constructor" | "destructor" => AttrArgs::Integers(IntArgRole::Priority),
            "assume_aligned" => AttrArgs::Integers(IntArgRole::AssumedAlignment),
            "alloc_size"
            | "alloc_align"
            | "warn_if_not_aligned"
            | "nonnull"
            | "sentinel"
            | "regparm" => AttrArgs::Integers(IntArgRole::Unused),
            "cleanup" => AttrArgs::Cleanup,
            "malloc" | "copy" => AttrArgs::Expressions,
            "format" | "format_arg" => AttrArgs::Format,
            "patchable_function_entry" => AttrArgs::Values,
            _ => AttrArgs::General,
        }
    }
}

/// What an integer-valued attribute's argument means to c17, which decides
/// both the values it accepts and how loudly a bad one is refused.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
enum IntArgRole {
    /// `aligned(N)`: a power of two, in bytes.
    Alignment,
    /// `vector_size(N)`: a positive width, in bytes.
    VectorSize,
    /// `constructor(P)` / `destructor(P)`: an init priority, 0 to 65535.
    Priority,
    /// `assume_aligned(N[, M])`: a power of two, and the misalignment from
    /// it, below it. Accepted and not acted on; a bad argument drops the
    /// attribute with gcc's warning.
    AssumedAlignment,
    /// `nonnull(1, 2)`, `alloc_size(1)`, `sentinel(0)`, ...: accepted and not
    /// acted on, so a bad argument drops the attribute with a warning, as gcc
    /// does.
    Unused,
}

/// What is wrong with an integer-valued attribute's arguments.
#[derive(Clone, Copy, Debug)]
enum IntArgFault {
    NotConstant,
    Count,
    Zero,
    OutOfRange(i128),
    TooLarge(i128),
    /// `assume_aligned`'s misalignment, not below its alignment.
    Misalignment(i128, i128),
}

/// Why a declaration cannot take a variable's attribute -- `tls_model`,
/// which wants a thread-local, or `uninitialized`, which wants an automatic
/// variable -- in gcc's words for it.
#[derive(Clone, Copy, Debug)]
enum NotTheVariable {
    /// A function, typedef, member or parameter.
    NotAVariable,
    /// An object without thread storage duration.
    NoThreadStorage,
    /// An object with static storage duration.
    NotLocal,
}

impl NotTheVariable {
    /// gcc's warning that the attribute `attr` on `name` is ignored.
    fn warn(self, attr: &str, name: &str, pos: Position) {
        let template = match self {
            NotTheVariable::NotAVariable => {
                "'{0}' attribute ignored because '{1}' is not a variable"
            }
            NotTheVariable::NoThreadStorage => {
                "'{0}' attribute ignored because '{1}' does not have thread storage duration"
            }
            NotTheVariable::NotLocal => {
                "'{0}' attribute ignored because '{1}' is not a local variable"
            }
        };
        diag::group_warning_args(ATTRIBUTE_WARNING, pos, template, &[attr, name]);
    }
}

/// An attribute whose arguments have already been diagnosed, and which is
/// dropped rather than applied with a value the source did not give it.
#[derive(Clone, Copy, Debug)]
struct Diagnosed;

impl IntArgRole {
    /// Report `fault` in `name`'s arguments, in gcc's words.
    fn report(self, name: &str, pos: Position, fault: IntArgFault) {
        let name = name.trim_matches('_');
        match (self, fault) {
            (_, IntArgFault::Count) => diag::error_args(
                pos,
                "wrong number of arguments specified for '{0}' attribute",
                &[name],
            ),
            (IntArgRole::Alignment, IntArgFault::NotConstant) => diag::error(
                pos,
                &gettext("requested alignment is not an integer constant"),
            ),
            // gcc warns and ignores `aligned(0)` rather than refusing it.
            (IntArgRole::Alignment, IntArgFault::Zero) => diag::group_warning(
                ATTRIBUTE_WARNING,
                pos,
                &gettext("requested alignment '0' is not a positive power of 2"),
            ),
            (IntArgRole::Alignment, IntArgFault::OutOfRange(n)) => diag::error_args(
                pos,
                "requested alignment '{0}' is not a positive power of 2",
                &[&n.to_string()],
            ),
            (IntArgRole::Alignment, IntArgFault::TooLarge(n)) => diag::error_args(
                pos,
                "requested alignment '{0}' exceeds object file maximum {1}",
                &[&n.to_string(), &MAX_ATTR_ALIGN.to_string()],
            ),
            (IntArgRole::VectorSize, IntArgFault::NotConstant) => diag::error(
                pos,
                &gettext("'vector_size' attribute argument is not an integer constant"),
            ),
            (IntArgRole::VectorSize, IntArgFault::Zero) => {
                diag::error(pos, &gettext("zero vector size"))
            }
            (IntArgRole::VectorSize, IntArgFault::OutOfRange(n) | IntArgFault::TooLarge(n)) => {
                diag::error_args(
                    pos,
                    "'vector_size' attribute argument value '{0}' is negative",
                    &[&n.to_string()],
                )
            }
            (_, IntArgFault::Misalignment(m, n)) => diag::group_warning_args(
                ATTRIBUTE_WARNING,
                pos,
                "'{0}' attribute argument {1} is not in the range [0, {2}]",
                &[name, &m.to_string(), &(n - 1).to_string()],
            ),
            (IntArgRole::AssumedAlignment, IntArgFault::NotConstant) => diag::group_warning_args(
                ATTRIBUTE_WARNING,
                pos,
                "'{0}' attribute argument is not an integer constant",
                &[name],
            ),
            (
                IntArgRole::AssumedAlignment,
                IntArgFault::OutOfRange(n) | IntArgFault::TooLarge(n),
            ) => diag::group_warning_args(
                ATTRIBUTE_WARNING,
                pos,
                "'{0}' attribute argument {1} is not a power of 2",
                &[name, &n.to_string()],
            ),
            (IntArgRole::AssumedAlignment, IntArgFault::Zero) => diag::group_warning_args(
                ATTRIBUTE_WARNING,
                pos,
                "'{0}' attribute argument {1} is not a power of 2",
                &[name, "0"],
            ),
            (IntArgRole::Priority, _) => diag::error_args(
                pos,
                "{0} priorities must be integers from 0 to 65535 inclusive",
                &[name],
            ),
            (IntArgRole::Unused, _) => diag::group_warning_args(
                ATTRIBUTE_WARNING,
                pos,
                "'{0}' attribute argument is not an integer constant",
                &[name],
            ),
        }
    }
}

/// A single GCC __attribute__
#[derive(Debug, Clone)]
pub struct Attribute {
    /// Attribute name (e.g., `packed`, `aligned`, `visibility`)
    pub name: String,
    /// Arguments to the attribute (may be empty)
    pub args: Vec<AttributeArg>,
}

impl Attribute {
    pub fn with_args(name: impl Into<String>, args: Vec<AttributeArg>) -> Self {
        Self {
            name: name.into(),
            args,
        }
    }

    /// Whether this is attribute `name`, in its plain or `__name__` spelling.
    pub(super) fn is_named(&self, name: &str) -> bool {
        self.name == name
            || self
                .name
                .strip_prefix("__")
                .and_then(|n| n.strip_suffix("__"))
                == Some(name)
    }
}

impl fmt::Display for Attribute {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "{}", self.name)?;
        if !self.args.is_empty() {
            write!(f, "(")?;
            for (i, arg) in self.args.iter().enumerate() {
                if i > 0 {
                    write!(f, ", ")?;
                }
                match arg {
                    AttributeArg::Ident(s) => write!(f, "{}", s)?,
                    AttributeArg::String(s) => write!(f, "\"{}\"", s)?,
                    AttributeArg::Int(n) => write!(f, "{}", n)?,
                    AttributeArg::Other { spelled, .. } => write!(f, "{}", spelled)?,
                }
            }
            write!(f, ")")?;
        }
        Ok(())
    }
}

/// A list of GCC __attribute__ declarations
#[derive(Debug, Clone, Default)]
pub struct AttributeList {
    pub attrs: Vec<Attribute>,
}

impl AttributeList {
    pub fn new() -> Self {
        Self { attrs: Vec::new() }
    }

    pub fn push(&mut self, attr: Attribute) {
        self.attrs.push(attr);
    }

    /// Check if this attribute list contains a noreturn attribute
    /// (either "noreturn" or "__noreturn__")
    pub fn has_noreturn(&self) -> bool {
        self.has_attr("noreturn")
    }

    /// The calling convention this list names: `ms_abi` is Win64, and
    /// `sysv_abi` is the x86-64 default. `None` for neither -- or for both,
    /// which [`Parser::merge_fn_type_attrs`] reports.
    ///
    /// Read only on x86-64: anywhere else the names are not attributes, and
    /// `parse_single_attribute` has already warned that they are ignored.
    pub fn calling_conv(&self) -> Option<crate::abi::CallingConv> {
        match (self.has_attr("ms_abi"), self.has_attr("sysv_abi")) {
            (true, false) => Some(crate::abi::CallingConv::Win64),
            (false, true) => Some(crate::abi::CallingConv::C),
            _ => None,
        }
    }

    /// Whether `__attribute__((noinline))` is present.
    pub fn has_noinline(&self) -> bool {
        self.has_attr("noinline")
    }

    /// The memory effect `__attribute__((pure))` or `((const))` promises.
    ///
    /// `const` is a keyword, so only the `__const__` spelling can appear
    /// bare; gcc accepts `__attribute__((const))` because an attribute name
    /// is matched as a token rather than as an identifier, and `has_attr`
    /// compares the text either way.
    pub fn mem_effect(&self) -> crate::parse::ast::MemEffect {
        use crate::parse::ast::MemEffect;
        if self.has_attr("const") {
            MemEffect::Const
        } else if self.has_attr("pure") {
            MemEffect::Pure
        } else {
            MemEffect::Unknown
        }
    }

    /// Whether `__attribute__((always_inline))` is present.
    pub fn has_always_inline(&self) -> bool {
        self.has_attr("always_inline")
    }

    /// `__attribute__((transparent_union))`, in either spelling.
    pub(super) fn has_transparent_union(&self) -> bool {
        self.has_attr("transparent_union")
    }

    /// `__attribute__((packed))`, in either spelling.
    pub(super) fn has_packed(&self) -> bool {
        self.has_attr("packed")
    }

    /// The byte order `__attribute__((scalar_storage_order("...")))` names,
    /// or `None` when the attribute is absent.
    ///
    /// An argument that names no order is gcc's error, reported here, and
    /// the attribute is then ignored.
    pub(super) fn storage_order(&self, pos: Position) -> Option<ByteOrder> {
        let attr = self.find("scalar_storage_order")?;
        match attr.args.as_slice() {
            [AttributeArg::String(s)] if s == "big-endian" => Some(ByteOrder::BigEndian),
            [AttributeArg::String(s)] if s == "little-endian" => Some(ByteOrder::LittleEndian),
            [_] => {
                diag::error(
                    pos,
                    "attribute 'scalar_storage_order' argument must be one of 'big-endian' or 'little-endian'",
                );
                None
            }
            _ => {
                diag::error_args(
                    pos,
                    "wrong number of arguments specified for '{0}' attribute",
                    &["scalar_storage_order"],
                );
                None
            }
        }
    }

    /// Whether an attribute is present, in either spelling.
    fn has_attr(&self, name: &str) -> bool {
        self.find(name).is_some()
    }

    /// The first attribute `name`, in either spelling.
    pub(super) fn find(&self, name: &str) -> Option<&Attribute> {
        self.attrs.iter().find(|a| a.is_named(name))
    }

    /// Look up an attribute in both its plain and `__underscored__` spelling,
    /// returning its optional integer argument. The result distinguishes
    /// "absent" (`None`) from "present without a priority" (`Some(None)`).
    fn init_priority(&self, name: &str) -> Option<Option<u16>> {
        let attr = self.find(name)?;
        match attr.args.first() {
            // In range: `check_integer_args` drops any other priority.
            Some(AttributeArg::Int(n)) => Some(u16::try_from(*n).ok()),
            _ => Some(None),
        }
    }

    /// The `constructor` attribute and its optional priority.
    pub fn constructor_priority(&self) -> Option<Option<u16>> {
        self.init_priority("constructor")
    }

    /// The `destructor` attribute and its optional priority.
    pub fn destructor_priority(&self) -> Option<Option<u16>> {
        self.init_priority("destructor")
    }

    /// Collect the attributes that affect how a function is emitted, for
    /// `target`.
    pub fn function_attrs(
        &self,
        target: &crate::target::Target,
    ) -> crate::parse::ast::FunctionAttrs {
        crate::parse::ast::FunctionAttrs {
            fenv_access: false,
            target: self.target_request(target),
            clones: self.target_clones(target),
            symbol: self.symbol_attrs(),
            noinline: self.has_noinline(),
            always_inline: self.has_always_inline(),
            constructor: self.constructor_priority(),
            destructor: self.destructor_priority(),
            gnu_inline: self.has_attr("gnu_inline"),
            artificial: self.has_attr("artificial"),
            no_instrument: self.has_attr("no_instrument_function"),
            effect: self.mem_effect(),
            align: self
                .get_alignment(target.biggest_alignment())
                .filter(|n| n.is_power_of_two()),
            noreturn: self.has_noreturn(),
            returns_twice: self.has_attr("returns_twice"),
            nothrow: self.has_attr("nothrow"),
            stack_protect: self.stack_protect().unwrap_or_else(|kept| kept),
            stack_protector: self.optimize_stack_protector(),
            branches: self.branch_attrs(),
            shape: self.shape_attrs(),
            flatten: self.has_attr("flatten"),
            noipa: self.has_attr("noipa"),
            saves_all_registers: target.arch == crate::target::Arch::X86_64
                && self.has_attr("no_caller_saved_registers"),
            function_only: Vec::new(),
            format_uses: Vec::new(),
        }
    }

    /// What `patchable_function_entry` and `zero_call_used_regs` ask, the
    /// last of each winning; their values were checked as they were read.
    pub fn shape_attrs(&self) -> crate::target::ShapeAttrs {
        let mut out = crate::target::ShapeAttrs::default();
        for attr in &self.attrs {
            match (attr.name.trim_matches('_'), attr.args.as_slice()) {
                ("zero_call_used_regs", [AttributeArg::String(s)]) => {
                    out.zero_regs = crate::target::ZeroRegs::from_name(s);
                }
                ("patchable_function_entry", args) => {
                    let int = |i: usize| match args.get(i) {
                        Some(AttributeArg::Int(n)) => u32::try_from(*n).unwrap_or(0),
                        _ => 0,
                    };
                    let (total, before) = (int(0), int(1));
                    out.patchable = Some((total > 0).then_some(crate::target::PatchableEntry {
                        total,
                        // An `M` above `N` was warned about, and is 0.
                        before: if before > total { 0 } else { before },
                    }));
                }
                _ => {}
            }
        }
        out
    }

    /// What `indirect_branch` and `function_return` ask, the last of each
    /// winning; their values were checked as they were read.
    pub fn branch_attrs(&self) -> crate::machine::BranchAttrs {
        let mut out = crate::machine::BranchAttrs::default();
        for attr in &self.attrs {
            let Some(AttributeArg::String(value)) = attr.args.first() else {
                continue;
            };
            let thunk = crate::machine::Thunk::from_name(value);
            match attr.name.trim_matches('_') {
                "indirect_branch" => out.indirect = thunk,
                "function_return" => out.ret = thunk,
                _ => {}
            }
        }
        out
    }

    /// The stack-protector level the `optimize` attributes in this list
    /// name, the last one winning. gcc reads each string argument as a
    /// comma-separated list of options, an option with no leading `-` being
    /// `-O<x>` if it starts with a digit or `O`, and `-f<option>` otherwise.
    /// The other options are hints about how hard to optimize, which c17
    /// takes and ignores.
    pub fn optimize_stack_protector(&self) -> Option<crate::target::StackProtector> {
        let mut level = None;
        for attr in self
            .attrs
            .iter()
            .filter(|a| a.name.trim_matches('_') == "optimize")
        {
            for arg in &attr.args {
                let AttributeArg::String(list) = arg else {
                    continue;
                };
                for option in list.split(',').map(str::trim) {
                    let name = match option.strip_prefix("-f") {
                        Some(name) => name,
                        None if option.starts_with(['-', 'O']) => continue,
                        None if option.starts_with(|c: char| c.is_ascii_digit()) => continue,
                        None => option,
                    };
                    if let Some(l) = crate::target::StackProtector::from_option(name) {
                        level = Some(l);
                    }
                }
            }
        }
        level
    }

    /// What `stack_protect` and `no_stack_protector` in this list ask, in
    /// either spelling; `Err` with the one kept when both are written.
    pub fn stack_protect(
        &self,
    ) -> Result<crate::parse::ast::StackProtectAttr, crate::parse::ast::StackProtectAttr> {
        use crate::parse::ast::StackProtectAttr;
        let mut out = Ok(StackProtectAttr::Unspecified);
        for attr in &self.attrs {
            let this = match attr.name.trim_matches('_') {
                "stack_protect" => StackProtectAttr::Protect,
                "no_stack_protector" => StackProtectAttr::Exempt,
                _ => continue,
            };
            let so_far = out.unwrap_or_else(|kept| kept);
            out = match so_far.combine(this) {
                Ok(x) if out.is_ok() => Ok(x),
                Ok(x) | Err(x) => Err(x),
            };
        }
        out
    }

    /// The `weak`, `used`, `section(...)`, `visibility(...)`, `alias(...)` and
    /// `ifunc(...)` requests in this list.
    pub fn symbol_attrs(&self) -> crate::parse::ast::SymbolAttrs {
        use crate::parse::ast::{AliasAttr, AliasForm};
        let mut out = crate::parse::ast::SymbolAttrs::default();
        for attr in &self.attrs {
            let text = |a: &Attribute| match a.args.first() {
                Some(AttributeArg::String(s)) => Some(s.clone()),
                Some(AttributeArg::Ident(s)) => Some(s.clone()),
                _ => None,
            };
            let alias = |a: &Attribute, form| text(a).map(|target| AliasAttr { target, form });
            match attr.name.trim_matches('_') {
                "weak" => out.weak = true,
                "used" => out.used = true,
                "section" => out.section = text(attr),
                "visibility" => {
                    out.visibility = text(attr)
                        .and_then(|v| crate::token::preprocess::SymbolVisibility::from_word(&v))
                }
                "alias" => out.alias = alias(attr, AliasForm::Alias),
                "ifunc" => out.alias = alias(attr, AliasForm::Ifunc),
                "uninitialized" => out.uninitialized = true,
                "retain" => out.retain = true,
                "error" => out.call_diagnostics.error = text(attr),
                "warning" => out.call_diagnostics.warning = text(attr),
                // Checked as it was read (`check_tls_model_attr`).
                "tls_model" => {
                    out.tls_model = text(attr).and_then(|m| crate::target::TlsModel::from_name(&m))
                }
                "alloc_size" => out.alloc_size = alloc_size(&attr.args),
                "access" => out.access.extend(access_size(&attr.args)),
                _ => {}
            }
        }
        out
    }

    /// The alignment `aligned` asks for: a power of two, since
    /// `check_integer_args` drops any other with a diagnostic. With no
    /// argument it is gcc's "largest alignment ever used for any data type
    /// on the target machine", `__BIGGEST_ALIGNMENT__`: `biggest`, the
    /// target's [`crate::target::Target::biggest_alignment`].
    pub fn get_alignment(&self, biggest: u32) -> Option<u32> {
        for attr in &self.attrs {
            if attr.is_named("aligned") {
                if attr.args.is_empty() {
                    return Some(biggest);
                }
                if let Some(AttributeArg::Int(n)) = attr.args.first() {
                    return Some(*n as u32);
                }
            }
        }
        None
    }
}

/// A parameter number an attribute names, counting from 1, as an index
/// counting from 0.
fn param_index(arg: &AttributeArg) -> Option<usize> {
    match arg {
        AttributeArg::Int(n) => usize::try_from(*n).ok()?.checked_sub(1),
        _ => None,
    }
}

/// `alloc_size(i)` or `alloc_size(i, j)`. Whether the parameters are
/// integers is asked where a call is read, which knows the arguments.
fn alloc_size(args: &[AttributeArg]) -> Option<crate::parse::ast::AllocSize> {
    use crate::parse::ast::AllocSize;
    match args {
        [size] => Some(AllocSize {
            size: param_index(size)?,
            count: None,
        }),
        [size, count] => Some(AllocSize {
            size: param_index(size)?,
            count: Some(param_index(count)?),
        }),
        _ => None,
    }
}

/// `access(mode, ref, size)`, when it names a size: the bare
/// `access(mode, ref)` says nothing of one.
fn access_size(args: &[AttributeArg]) -> Option<crate::parse::ast::AccessSize> {
    let [AttributeArg::Ident(mode), ptr, size] = args else {
        return None;
    };
    if !matches!(
        mode.as_str(),
        "read_only" | "write_only" | "read_write" | "none"
    ) {
        return None;
    }
    Some(crate::parse::ast::AccessSize {
        ptr: param_index(ptr)?,
        size: param_index(size)?,
    })
}

/// What gcc's `mode` attribute makes of a machine mode name, on the target
/// at hand: the class decides which declared types it may replace.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
enum MachineModeClass {
    /// An integer mode, this many bits wide.
    Int(u32),
    /// A real binary or decimal floating mode.
    Float,
    /// A complex mode, of floating or integer halves.
    Complex,
    /// A vector mode, which gcc still accepts with a deprecation warning.
    Vector,
    /// A mode the target has but no type can have: a condition-code, block,
    /// one-bit, fixed-point or over-wide integer mode.
    Unemulated,
    /// No mode of this target.
    Unknown,
}

impl MachineModeClass {
    /// The class of the mode gcc 13 spells `name` (its `__` already
    /// stripped) on `arch`. The names are the target's machine modes;
    /// `byte`, `word`, `pointer` and the libgcc names are gcc's aliases for
    /// the integer modes the target picks.
    fn of(name: &str, arch: crate::target::Arch) -> MachineModeClass {
        let x86 = arch == crate::target::Arch::X86_64;
        match name {
            "QI" | "byte" => MachineModeClass::Int(8),
            "HI" => MachineModeClass::Int(16),
            "SI" => MachineModeClass::Int(32),
            "DI" | "word" | "pointer" | "unwind_word" | "libgcc_shift_count" => {
                MachineModeClass::Int(64)
            }
            // What libgcc's comparison routines return: a word on x86-64,
            // and `SImode` on aarch64 (`aarch64_libgcc_cmp_return_mode`).
            "libgcc_cmp_return" => MachineModeClass::Int(if x86 { 64 } else { 32 }),
            "TI" => MachineModeClass::Int(128),
            "HF" | "BF" | "SF" | "DF" | "TF" | "SD" | "DD" | "TD" => MachineModeClass::Float,
            "XF" if x86 => MachineModeClass::Float,
            "HC" | "BC" | "SC" | "DC" | "TC" | "CQI" | "CHI" | "CSI" | "CDI" | "CTI" => {
                MachineModeClass::Complex
            }
            "XC" if x86 => MachineModeClass::Complex,
            "OI" | "XI" | "COI" | "BI" | "BLK" | "CC" | "CCFP" => MachineModeClass::Unemulated,
            _ if is_fixed_point_mode(name) => MachineModeClass::Unemulated,
            // The condition-code modes each target defines: `CCZ` and its
            // kind on x86-64, `CC_NZ` and its kind on aarch64.
            _ if name.len() > 2 && name.starts_with("CC") => {
                let rest = &name[2..];
                let x86_cc = rest.bytes().all(|b| b.is_ascii_uppercase());
                let a64_cc = rest
                    .strip_prefix('_')
                    .is_some_and(|r| !r.is_empty() && r.bytes().all(|b| b.is_ascii_uppercase()))
                    || rest == "FPE";
                if (x86 && x86_cc) || (!x86 && a64_cc) {
                    MachineModeClass::Unemulated
                } else {
                    MachineModeClass::Unknown
                }
            }
            _ if is_vector_mode(name) => MachineModeClass::Vector,
            _ => MachineModeClass::Unknown,
        }
    }
}

/// A fixed-point mode: `QQ`..`TQ` fractional, `HA`..`TA` accumulator, either
/// with a `U` for unsigned.
fn is_fixed_point_mode(name: &str) -> bool {
    let name = name.strip_prefix('U').unwrap_or(name);
    matches!(
        name,
        "QQ" | "HQ" | "SQ" | "DQ" | "TQ" | "HA" | "SA" | "DA" | "TA"
    )
}

/// A vector mode: a power-of-two lane count, then a scalar integer or
/// floating mode -- `V4SI`, `V2DF`.
fn is_vector_mode(name: &str) -> bool {
    let Some(rest) = name.strip_prefix('V') else {
        return false;
    };
    let digits = rest.bytes().take_while(u8::is_ascii_digit).count();
    let (count, lane) = rest.split_at(digits);
    count
        .parse::<u32>()
        .is_ok_and(|n| n >= 2 && n.is_power_of_two())
        && matches!(
            lane,
            "QI" | "HI" | "SI" | "DI" | "TI" | "HF" | "BF" | "SF" | "DF"
        )
}

impl fmt::Display for AttributeList {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        if self.attrs.is_empty() {
            return Ok(());
        }
        write!(f, "__attribute__((")?;
        for (i, attr) in self.attrs.iter().enumerate() {
            if i > 0 {
                write!(f, ", ")?;
            }
            write!(f, "{}", attr)?;
        }
        write!(f, "))")
    }
}

impl Parser<'_> {
    /// Check if current token is __attribute__ or __attribute
    pub(super) fn is_attribute_keyword(&self) -> bool {
        self.current_ident()
            .is_some_and(|id| crate::kw::has_tag(id, crate::kw::ATTR_KW))
    }

    /// Skip to the `,` or `)` that ends the attribute argument at hand,
    /// stepping over nested parentheses. Leaves that token current.
    fn skip_attribute_arg(&mut self) {
        let mut depth = 0usize;
        while !self.is_eof() {
            if self.is_special(b'(') {
                depth += 1;
            } else if self.is_special(b')') {
                if depth == 0 {
                    return;
                }
                depth -= 1;
            } else if self.is_special(b',') && depth == 0 {
                return;
            }
            self.advance();
        }
    }

    /// Whether the current token is a bare identifier standing alone as an
    /// argument: followed by the `,` or `)` that ends it.
    fn at_bare_attribute_name(&self) -> bool {
        self.peek() == TokenType::Ident
            && (self.next_token_is_special(b',') || self.next_token_is_special(b')'))
    }

    /// Read one argument of an attribute c17 recognises.
    ///
    /// gcc's rule: the first argument may be a bare name, and anything else is
    /// an assignment-expression. The expression is folded here, by the same
    /// evaluator array bounds and `case` labels use, so `aligned(0x40)`,
    /// `aligned(A)` for an enumerator and `vector_size(2 * sizeof(int))` all
    /// mean what they say. An integer-valued attribute takes no names at all:
    /// `aligned(A)` is the enumerator's value, never the word `A`.
    ///
    /// `Ok(None)` is an argument of a general attribute that is neither a
    /// name, a string nor a constant -- the declaration `copy(&f)` points at
    /// -- which no c17 consumer reads.
    fn parse_attribute_arg(
        &mut self,
        name: &str,
        grammar: AttrArgs,
        first: bool,
    ) -> Result<Option<AttributeArg>, Diagnosed> {
        if grammar == AttrArgs::Cleanup {
            return self.parse_cleanup_arg(first);
        }
        if grammar == AttrArgs::Expressions {
            return self.parse_expression_arg(name, first);
        }
        if grammar == AttrArgs::Format {
            return self.parse_format_arg(name, first);
        }
        if grammar == AttrArgs::General && first && self.at_bare_attribute_name() {
            let ident = self.get_ident_name(self.current()).ok_or(Diagnosed)?;
            self.advance();
            return Ok(Some(AttributeArg::Ident(ident)));
        }
        let pos = self.current_pos();
        // The expression parser reports an undeclared name and stands `0` in
        // for it; judging the stand-in as well would add a second, wrong
        // complaint -- "requested alignment '0'" for `aligned(foo)`.
        let undeclared = self.at_bare_attribute_name()
            && self
                .current_ident()
                .is_some_and(|id| self.symbols.lookup_id(id, Namespace::Ordinary).is_none());
        let expr = match self.parse_assignment_expr() {
            Ok(expr) => expr,
            Err(e) => {
                diag::error(e.pos, &e.message);
                self.skip_attribute_arg();
                return Err(Diagnosed);
            }
        };
        if undeclared && matches!(expr.kind, ExprKind::IntLit(0)) {
            // `patchable_function_entry` reports the argument as gcc does,
            // after the expression parser's error.
            if grammar == AttrArgs::Values {
                return Ok(Some(AttributeArg::Other {
                    spelled: "<erroneous-expression>".to_string(),
                    typ: String::new(),
                    integral: true,
                }));
            }
            return Err(Diagnosed);
        }
        if let (AttrArgs::General | AttrArgs::Values, ExprKind::StringLit(bytes)) =
            (grammar, &expr.kind)
        {
            return Ok(Some(AttributeArg::String(payload_text(bytes))));
        }
        match (self.eval_const_expr(&expr), grammar) {
            (Some(n), _) => Ok(Some(AttributeArg::Int(n))),
            (None, AttrArgs::Integers(role)) => {
                role.report(name, pos, IntArgFault::NotConstant);
                Err(Diagnosed)
            }
            // Kept, so the count is the arguments written, and reported as
            // gcc reports a value that is no integer constant.
            (None, AttrArgs::Values) => Ok(Some(self.other_arg(&expr))),
            (None, _) => Ok(None),
        }
    }

    /// Read the parenthesised arguments of `name`, the `(` already consumed,
    /// through the closing `)`.
    ///
    /// `Err` when an argument was diagnosed: the attribute is then dropped
    /// rather than applied with a value the source did not give it.
    fn parse_attribute_args(
        &mut self,
        name: &str,
        grammar: AttrArgs,
    ) -> Result<Vec<AttributeArg>, Diagnosed> {
        let pos = self.current_pos();
        let mut args = Vec::new();
        let mut result = Ok(());
        let mut first = true;
        let mut count = 0;
        while !self.is_special(b')') && !self.is_eof() {
            count += 1;
            if grammar == AttrArgs::Unknown {
                // An attribute c17 does not know has a grammar c17 does not
                // know either -- clang's `availability(macos, introduced=10.4)`
                // is no expression list -- and is ignored, so its tokens are
                // stepped over rather than parsed.
                self.skip_attribute_arg();
            } else {
                match self.parse_attribute_arg(name, grammar, first) {
                    Ok(Some(arg)) => args.push(arg),
                    Ok(None) => {}
                    Err(d) => result = Err(d),
                }
            }
            first = false;
            if self.is_special(b',') {
                self.advance();
            } else if !self.is_special(b')') && !self.is_eof() {
                diag::error(
                    self.current_pos(),
                    "expected ',' or ')' in attribute arguments",
                );
                self.skip_attribute_arg();
                result = Err(Diagnosed);
            }
        }
        if self.is_special(b')') {
            self.advance();
        }
        if grammar == AttrArgs::Cleanup && count != 1 && result.is_ok() {
            Self::report_cleanup_arg_count(pos);
            result = Err(Diagnosed);
        }
        if grammar == AttrArgs::Expressions {
            self.malloc_deallocator = None;
            if name.trim_matches('_') == "malloc" && count > 2 {
                diag::error_args(
                    pos,
                    "wrong number of arguments specified for '{0}' attribute",
                    &["malloc"],
                );
                result = Err(Diagnosed);
            }
        }
        result.map(|()| args)
    }

    /// One argument of `malloc` or `copy`: an expression, so an undeclared
    /// name is the expression parser's error, as in gcc. `malloc`'s are
    /// checked as gcc checks them: the first names a deallocation function
    /// taking a pointer first, the second is the number of a pointer
    /// parameter of it. What gcc refuses is an error that drops the
    /// attribute; what it ignores, a `-Wattributes` warning that does too.
    fn parse_expression_arg(
        &mut self,
        name: &str,
        first: bool,
    ) -> Result<Option<AttributeArg>, Diagnosed> {
        let pos = self.current_pos();
        // A builtin function, glibc's `malloc(__builtin_free, 1)`: declared
        // by the compiler, and a keyword here, which no expression is.
        if self.at_bare_attribute_name() {
            let ident = self.get_ident_name(self.current()).ok_or(Diagnosed)?;
            if ident.starts_with("__builtin_") {
                self.advance();
                return Ok(Some(AttributeArg::Ident(ident)));
            }
        }
        let undeclared = self.at_bare_attribute_name()
            && self
                .current_ident()
                .is_some_and(|id| self.symbols.lookup_id(id, Namespace::Ordinary).is_none());
        let expr = match self.parse_assignment_expr() {
            Ok(expr) => expr,
            Err(e) => {
                diag::error(e.pos, &e.message);
                self.skip_attribute_arg();
                return Err(Diagnosed);
            }
        };
        if undeclared {
            return Err(Diagnosed);
        }
        if name.trim_matches('_') != "malloc" {
            return Ok(match &expr.kind {
                ExprKind::Ident(sym) => Some(AttributeArg::Ident(
                    self.str(self.symbols.get(*sym).name).to_string(),
                )),
                _ => None,
            });
        }
        if first {
            return self.malloc_deallocator(&expr, pos).map(Some);
        }
        self.malloc_dealloc_index(&expr, pos)
    }

    /// One argument of `format` or `format_arg`: the archetype's name, or
    /// any expression, kept as an integer, a string or what else it is.
    fn parse_format_arg(
        &mut self,
        name: &str,
        first: bool,
    ) -> Result<Option<AttributeArg>, Diagnosed> {
        if first && name.trim_matches('_') == "format" && self.at_bare_attribute_name() {
            let ident = self.get_ident_name(self.current()).ok_or(Diagnosed)?;
            self.advance();
            return Ok(Some(AttributeArg::Ident(ident)));
        }
        let expr = match self.parse_assignment_expr() {
            Ok(expr) => expr,
            Err(e) => {
                diag::error(e.pos, &e.message);
                self.skip_attribute_arg();
                return Err(Diagnosed);
            }
        };
        if let Some(n) = self.eval_const_expr(&expr) {
            return Ok(Some(AttributeArg::Int(n)));
        }
        Ok(Some(self.other_arg(&expr)))
    }

    /// An argument `expr` that is no integer constant, as gcc reports it.
    fn other_arg(&self, expr: &Expr) -> AttributeArg {
        let typ = expr.typ;
        AttributeArg::Other {
            spelled: self.spell_attribute_expr(expr),
            typ: typ
                .map(|t| self.types.format_type(t, Some(self.idents)))
                .unwrap_or_default(),
            integral: typ.is_some_and(|t| self.types.is_integer(t)),
        }
    }

    /// `expr` as gcc prints an attribute argument: a name, `&name`, or a
    /// floating constant in its `%E` form, `2.0e+0`.
    fn spell_attribute_expr(&self, expr: &Expr) -> String {
        let name = |sym: crate::symbol::SymbolId| self.str(self.symbols.get(sym).name).to_string();
        match &expr.kind {
            ExprKind::Ident(sym) => name(*sym),
            ExprKind::Unary {
                op: UnaryOp::AddrOf,
                operand,
            } => match &operand.kind {
                ExprKind::Ident(sym) => format!("&{}", name(*sym)),
                _ => "<expression>".to_string(),
            },
            ExprKind::FloatLit(v) => {
                let text = format!("{:e}", v.to_f64());
                let (mantissa, exp) = text.split_once('e').unwrap_or((&text, "0"));
                let mantissa = if mantissa.contains('.') {
                    mantissa.to_string()
                } else {
                    format!("{mantissa}.0")
                };
                let exp = if exp.starts_with('-') {
                    exp.to_string()
                } else {
                    format!("+{exp}")
                };
                format!("{mantissa}e{exp}")
            }
            _ => "<expression>".to_string(),
        }
    }

    /// `malloc`'s first argument: the deallocation function, named or
    /// taken the address of, whose first parameter is a pointer.
    fn malloc_deallocator(
        &mut self,
        expr: &Expr,
        pos: Position,
    ) -> Result<AttributeArg, Diagnosed> {
        let named = match &expr.kind {
            ExprKind::Ident(sym) => Some(sym),
            ExprKind::Unary {
                op: UnaryOp::AddrOf,
                operand,
            } => match &operand.kind {
                ExprKind::Ident(sym) => Some(sym),
                _ => None,
            },
            _ => None,
        };
        let func = named
            .copied()
            .filter(|&s| self.types.kind(self.symbols.get(s).typ) == TypeKind::Function);
        let Some(sym) = func else {
            diag::error(
                pos,
                "'malloc' attribute argument 1 does not name a function",
            );
            return Err(Diagnosed);
        };
        let typ = self.symbols.get(sym).typ;
        let first = self
            .types
            .fn_type(typ)
            .and_then(|f| f.params.as_ref())
            .and_then(|p| p.first().copied());
        if let Some(param) = first.filter(|&p| self.types.kind(p) != TypeKind::Pointer) {
            let have = self.types.format_type(param, Some(self.idents));
            diag::error_args(
                pos,
                "'malloc' attribute argument 1 must take a pointer type as its first argument; have '{0}'",
                &[&have],
            );
            return Err(Diagnosed);
        }
        self.malloc_deallocator = Some(typ);
        Ok(AttributeArg::Ident(
            self.str(self.symbols.get(sym).name).to_string(),
        ))
    }

    /// `malloc`'s second argument: which parameter of the deallocation
    /// function, counting from 1, takes the pointer.
    fn malloc_dealloc_index(
        &mut self,
        expr: &Expr,
        pos: Position,
    ) -> Result<Option<AttributeArg>, Diagnosed> {
        let warn = |template: &str, args: &[&str]| {
            diag::group_warning_args(ATTRIBUTE_WARNING, pos, template, args);
            Err(Diagnosed)
        };
        let Some(dealloc) = self.malloc_deallocator.take() else {
            return Ok(None);
        };
        if let ExprKind::StringLit(_) = &expr.kind {
            let have = expr
                .typ
                .map(|t| self.types.format_type(t, Some(self.idents)))
                .unwrap_or_default();
            return warn("'malloc' attribute argument has type '{0}'", &[&have]);
        }
        let Some(n) = self.eval_const_expr(expr) else {
            let spelled = match &expr.kind {
                ExprKind::Ident(sym) => self.str(self.symbols.get(*sym).name).to_string(),
                _ => String::new(),
            };
            return warn(
                "'malloc' attribute argument value '{0}' is not an integer constant",
                &[&spelled],
            );
        };
        let params = self
            .types
            .fn_type(dealloc)
            .and_then(|f| f.params.clone())
            .unwrap_or_default();
        let value = n.to_string();
        if n == 0 {
            return warn(
                "'malloc' attribute argument value '{0}' does not refer to a function parameter",
                &[&value],
            );
        }
        let Some(&param) = usize::try_from(n - 1).ok().and_then(|i| params.get(i)) else {
            return warn(
                "'malloc' attribute argument value '{0}' exceeds the number of function parameters {1}",
                &[&value, &params.len().to_string()],
            );
        };
        if self.types.kind(param) != TypeKind::Pointer {
            let have = self.types.format_type(param, Some(self.idents));
            return warn(
                "'malloc' attribute argument value '{0}' refers to parameter type '{1}'",
                &[&value, &have],
            );
        }
        Ok(Some(AttributeArg::Int(n)))
    }

    /// One argument of `cleanup`. Only the first is read, and it has to be a
    /// bare name; a second is the count error [`Self::parse_attribute_args`]
    /// reports once the list is read.
    fn parse_cleanup_arg(&mut self, first: bool) -> Result<Option<AttributeArg>, Diagnosed> {
        if first && self.at_bare_attribute_name() {
            let ident = self.get_ident_name(self.current()).ok_or(Diagnosed)?;
            self.advance();
            return Ok(Some(AttributeArg::Ident(ident)));
        }
        let pos = self.current_pos();
        self.skip_attribute_arg();
        if first {
            diag::error(pos, &gettext("cleanup argument not an identifier"));
            return Err(Diagnosed);
        }
        Ok(None)
    }

    /// `indirect_branch` and `function_return` take one of the
    /// `-mindirect-branch=` choices, as a string; anything else is dropped
    /// with gcc's warning. `false` drops the attribute.
    fn check_branch_attr(name: &str, args: &[AttributeArg], pos: Position) -> bool {
        let bare = name.trim_matches('_');
        if !matches!(bare, "indirect_branch" | "function_return") {
            return true;
        }
        let warning = match args {
            [AttributeArg::String(s)] if crate::machine::Thunk::from_name(s).is_some() => {
                return true
            }
            [AttributeArg::String(_)] => {
                "argument to '{0}' attribute is not (keep|thunk|thunk-inline|thunk-extern)"
            }
            _ => "'{0}' attribute requires a string constant argument",
        };
        diag::group_warning_args(ATTRIBUTE_WARNING, pos, warning, &[bare]);
        false
    }

    /// `error` and `warning` take one string, the message: any other count
    /// is gcc's error, and an argument that is not a string drops the
    /// attribute with gcc's warning. `false` drops the attribute.
    fn check_call_diagnostic_attr(name: &str, args: &[AttributeArg], pos: Position) -> bool {
        let bare = name.trim_matches('_');
        if !matches!(bare, "error" | "warning") {
            return true;
        }
        match args {
            [AttributeArg::String(_)] => return true,
            [_] => {
                diag::group_warning_args(ATTRIBUTE_WARNING, pos, "'{0}' attribute ignored", &[bare])
            }
            _ => Self::report_one_arg_expected(bare, args, pos),
        }
        false
    }

    /// `tls_model` takes one string naming one of gcc's four models; gcc
    /// refuses anything else. `false` drops the attribute.
    fn check_tls_model_attr(name: &str, args: &[AttributeArg], pos: Position) -> bool {
        if name.trim_matches('_') != "tls_model" {
            return true;
        }
        match args {
            [AttributeArg::String(s)] if crate::target::TlsModel::from_name(s).is_some() => {
                return true
            }
            [AttributeArg::String(_)] => diag::error(
                pos,
                &gettext(
                    "'tls_model' argument must be one of 'local-exec', 'initial-exec', \
                     'local-dynamic', or 'global-dynamic'",
                ),
            ),
            [_] => diag::error(pos, &gettext("'tls_model' argument not a string")),
            _ => Self::report_one_arg_expected("tls_model", args, pos),
        }
        false
    }

    /// `zero_call_used_regs` takes one string naming one of
    /// `-fzero-call-used-regs=`'s choices, and `patchable_function_entry`
    /// one or two counts of nops up to 65535, the second no more than the
    /// first: gcc's diagnostics for anything else. `false` drops the
    /// attribute.
    fn check_shape_attr(name: &str, args: &[AttributeArg], pos: Position) -> bool {
        match name.trim_matches('_') {
            "zero_call_used_regs" => match args {
                [AttributeArg::String(s)] if crate::target::ZeroRegs::from_name(s).is_some() => {
                    true
                }
                [AttributeArg::String(s)] => {
                    diag::error_args(
                        pos,
                        "unrecognized '{0}' attribute argument '{1}'",
                        &["zero_call_used_regs", s],
                    );
                    false
                }
                [_] => {
                    diag::error(pos, &gettext("'zero_call_used_regs' argument not a string"));
                    false
                }
                _ => {
                    Self::report_one_arg_expected("zero_call_used_regs", args, pos);
                    false
                }
            },
            "patchable_function_entry" => Self::check_patchable_entry(args, pos),
            _ => true,
        }
    }

    /// `patchable_function_entry(N[, M])`'s arguments, as gcc 13 checks
    /// them; an `M` above `N` is warned about here and read as 0.
    fn check_patchable_entry(args: &[AttributeArg], pos: Position) -> bool {
        const NAME: &str = "patchable_function_entry";
        if !(1..=2).contains(&args.len()) {
            diag::error_args(
                pos,
                "wrong number of arguments specified for '{0}' attribute",
                &[NAME],
            );
            diag::note_args(
                pos,
                "expected between 1 and 2, found {0}",
                &[&args.len().to_string()],
            );
            return false;
        }
        let mut counts = Vec::with_capacity(2);
        for arg in args {
            let shown = match arg {
                AttributeArg::Int(n) if (0..=65535).contains(n) => {
                    counts.push(*n);
                    continue;
                }
                AttributeArg::Int(n) if *n > 65535 => {
                    diag::group_warning_args(
                        ATTRIBUTE_WARNING,
                        pos,
                        "'{0}' attribute argument '{1}' exceeds 65535",
                        &[NAME, &n.to_string()],
                    );
                    return false;
                }
                AttributeArg::Int(n) => n.to_string(),
                AttributeArg::String(s) => format!("\"{s}\""),
                AttributeArg::Ident(s) => s.clone(),
                AttributeArg::Other { spelled, .. } => spelled.clone(),
            };
            diag::group_warning_args(
                ATTRIBUTE_WARNING,
                pos,
                "'{0}' attribute argument '{1}' is not an integer constant",
                &[NAME, &shown],
            );
            return false;
        }
        if let [total, before] = counts[..] {
            if before > total {
                diag::group_warning_args(
                    ATTRIBUTE_WARNING,
                    pos,
                    "patchable function entry {0} exceeds size {1}",
                    &[&before.to_string(), &total.to_string()],
                );
            }
        }
        true
    }

    /// `no_sanitize("...", ...)` names one or more sanitizers, each string a
    /// comma-separated list of `-fsanitize=`'s names: gcc's error for no
    /// argument or one that is not a string, and its warning -- naming the
    /// sanitizer as if it were an attribute -- for a name it does not know.
    /// c17 inserts no sanitizer, so a known name changes nothing. `false`
    /// drops the attribute.
    fn check_no_sanitize_attr(name: &str, args: &[AttributeArg], pos: Position) -> bool {
        /// gcc 13's sanitizer names.
        const SANITIZERS: &[&str] = &[
            "address",
            "alignment",
            "all",
            "bool",
            "bounds",
            "bounds-strict",
            "builtin",
            "enum",
            "float-cast-overflow",
            "float-divide-by-zero",
            "hwaddress",
            "integer-divide-by-zero",
            "kernel-address",
            "kernel-hwaddress",
            "leak",
            "nonnull-attribute",
            "null",
            "object-size",
            "pointer-compare",
            "pointer-overflow",
            "pointer-subtract",
            "return",
            "returns-nonnull-attribute",
            "shadow-call-stack",
            "shift",
            "shift-base",
            "shift-exponent",
            "signed-integer-overflow",
            "thread",
            "undefined",
            "unreachable",
            "vla-bound",
            "vptr",
        ];
        if name.trim_matches('_') != "no_sanitize" {
            return true;
        }
        if args.is_empty() {
            diag::error_args(
                pos,
                "wrong number of arguments specified for '{0}' attribute",
                &["no_sanitize"],
            );
            diag::note(pos, &gettext("expected 1 or more, found 0"));
            return false;
        }
        for arg in args {
            let AttributeArg::String(list) = arg else {
                diag::error(pos, &gettext("'no_sanitize' argument not a string"));
                return false;
            };
            for unknown in list.split(',').filter(|s| !SANITIZERS.contains(s)) {
                diag::group_warning_args(
                    ATTRIBUTE_WARNING,
                    pos,
                    "'{0}' attribute directive ignored",
                    &[unknown],
                );
            }
        }
        true
    }

    /// gcc's error, and its note, for an attribute that takes exactly one
    /// argument given `args`.
    fn report_one_arg_expected(bare: &str, args: &[AttributeArg], pos: Position) {
        diag::error_args(
            pos,
            "wrong number of arguments specified for '{0}' attribute",
            &[bare],
        );
        diag::note_args(pos, "expected 1, found {0}", &[&args.len().to_string()]);
    }

    /// `cleanup` takes exactly one argument, in gcc's words.
    fn report_cleanup_arg_count(pos: Position) {
        diag::error_args(
            pos,
            "wrong number of arguments specified for '{0}' attribute",
            &["cleanup"],
        );
    }

    /// Check that the name `cleanup(fn)` gives is a function: the name of a
    /// variable, even a pointer to one, is an error, as in gcc. `Err` drops
    /// the attribute.
    fn check_cleanup_function(
        &self,
        args: &[AttributeArg],
        pos: Position,
    ) -> Result<(), Diagnosed> {
        let [AttributeArg::Ident(name)] = args else {
            Self::report_cleanup_arg_count(pos);
            return Err(Diagnosed);
        };
        if self.cleanup_function(name).is_some() {
            return Ok(());
        }
        diag::error(pos, &gettext("cleanup argument not a function"));
        Err(Diagnosed)
    }

    /// The function a `cleanup(name)` names, if `name` is one.
    fn cleanup_function(&self, name: &str) -> Option<crate::symbol::SymbolId> {
        let id = self.idents.lookup(name)?;
        let symbol = self.symbols.lookup_id(id, Namespace::Ordinary)?;
        (self.symbols.get(symbol).kind == crate::symbol::SymbolKind::Function).then_some(symbol)
    }

    /// Check the arguments of an integer-valued attribute against what its
    /// role allows, diagnosing as gcc does. `Err` drops the attribute.
    fn check_integer_args(
        &self,
        name: &str,
        role: IntArgRole,
        args: &[AttributeArg],
        pos: Position,
    ) -> Result<(), Diagnosed> {
        if role == IntArgRole::AssumedAlignment {
            return Self::check_assumed_alignment(name, args, pos);
        }
        let value = match args {
            [] => None,
            [AttributeArg::Int(n)] => Some(*n),
            _ if role == IntArgRole::Unused => return Ok(()),
            _ => {
                role.report(name, pos, IntArgFault::Count);
                return Err(Diagnosed);
            }
        };
        let fault = match (role, value) {
            // Bare `aligned` asks for the largest useful alignment.
            (IntArgRole::Alignment, None) => None,
            (IntArgRole::Alignment, Some(0)) => Some(IntArgFault::Zero),
            (IntArgRole::Alignment, Some(n)) if n < 0 || !(n as u128).is_power_of_two() => {
                Some(IntArgFault::OutOfRange(n))
            }
            (IntArgRole::Alignment, Some(n)) if n > MAX_ATTR_ALIGN => {
                Some(IntArgFault::TooLarge(n))
            }
            (IntArgRole::VectorSize, None) => Some(IntArgFault::Count),
            (IntArgRole::VectorSize, Some(0)) => Some(IntArgFault::Zero),
            (IntArgRole::VectorSize, Some(n)) if n < 0 => Some(IntArgFault::OutOfRange(n)),
            (IntArgRole::Priority, Some(n)) if !(0..=i128::from(u16::MAX)).contains(&n) => {
                Some(IntArgFault::OutOfRange(n))
            }
            _ => None,
        };
        match fault {
            Some(fault) => {
                role.report(name, pos, fault);
                Err(Diagnosed)
            }
            None => Ok(()),
        }
    }

    /// `assume_aligned(N[, M])`: one or two integer constants, `N` a power
    /// of two and `M` below it, as gcc checks them.
    fn check_assumed_alignment(
        name: &str,
        args: &[AttributeArg],
        pos: Position,
    ) -> Result<(), Diagnosed> {
        let role = IntArgRole::AssumedAlignment;
        let fault = match args {
            [] | [_, _, _, ..] => IntArgFault::Count,
            [AttributeArg::Int(n), rest @ ..] => {
                let n = *n;
                match rest {
                    _ if n <= 0 => IntArgFault::OutOfRange(n),
                    _ if !(n as u128).is_power_of_two() => IntArgFault::OutOfRange(n),
                    [] => return Ok(()),
                    [AttributeArg::Int(m)] if (0..n).contains(m) => return Ok(()),
                    [AttributeArg::Int(m)] => IntArgFault::Misalignment(*m, n),
                    _ => IntArgFault::NotConstant,
                }
            }
            _ => IntArgFault::NotConstant,
        };
        role.report(name, pos, fault);
        Err(Diagnosed)
    }

    /// An attribute as `__builtin_has_attribute` names it, a name c17
    /// recognises: read as `__attribute__((...))` reads one, but checked by
    /// nothing and given to no declaration, since a query may leave out the
    /// arguments a declaration must give.
    pub(super) fn parse_attribute_query(&mut self) -> Option<Attribute> {
        let name = self.get_ident_name(self.current())?;
        self.advance();
        let args = if self.is_special(b'(') {
            self.advance();
            let grammar = AttrArgs::of(&name, true);
            self.parse_attribute_args(&name, grammar).ok()?
        } else {
            Vec::new()
        };
        Some(Attribute::with_args(name, args))
    }

    /// Parse a single attribute: name or name(args)
    ///
    /// `None` when there is no attribute here, or when its arguments were
    /// diagnosed and it is dropped.
    fn parse_single_attribute(&mut self) -> Option<Attribute> {
        if self.peek() != TokenType::Ident {
            return None;
        }

        let pos = self.current_pos();
        let id = self.current_ident();
        let name = self.get_ident_name(self.current())?;
        self.advance();

        // Every attribute in the program passes through here exactly once, so
        // this is where an unrecognised one gets said out loud: dropping one
        // in silence is survivable for an attribute that only hints, and is
        // not for one that changes what the type *is*.
        let arch = self.types.target().arch;
        let recognised = id.is_some_and(|id| crate::kw::attribute_supported(id, arch));
        if !recognised {
            diag::group_warning_args(
                ATTRIBUTE_WARNING,
                pos,
                "'{0}' attribute directive ignored",
                &[&name],
            );
        }

        let grammar = AttrArgs::of(&name, recognised);
        let args = if self.is_special(b'(') {
            self.advance();
            self.parse_attribute_args(&name, grammar).ok()?
        } else {
            Vec::new()
        };
        if !recognised {
            return None;
        }
        match grammar {
            AttrArgs::Integers(role) => self.check_integer_args(&name, role, &args, pos).ok()?,
            AttrArgs::Cleanup => self.check_cleanup_function(&args, pos).ok()?,
            _ => {}
        }
        if !(Self::check_branch_attr(&name, &args, pos)
            && Self::check_call_diagnostic_attr(&name, &args, pos)
            && Self::check_tls_model_attr(&name, &args, pos)
            && Self::check_shape_attr(&name, &args, pos)
            && Self::check_no_sanitize_attr(&name, &args, pos))
        {
            return None;
        }
        let target_attr = match name.trim_matches('_') {
            "target" => Some(false),
            "target_clones" => Some(true),
            _ => None,
        };
        if let Some(clones) = target_attr {
            let target = self.types.target();
            if !super::target_attr::check_target_args(clones, &args, pos, target) {
                return None;
            }
        }

        // Validate `mode`'s argument shape here so malformed spellings warn
        // or error immediately and are not stored for application later.
        if name.trim_matches('_') == "mode" {
            match args.as_slice() {
                [AttributeArg::Ident(_)] => {}
                [_] => {
                    diag::group_warning(
                        ATTRIBUTE_WARNING,
                        pos,
                        &gettext("'mode' attribute ignored"),
                    );
                    return None;
                }
                _ => {
                    diag::error(
                        pos,
                        &gettext("wrong number of arguments specified for 'mode' attribute"),
                    );
                    return None;
                }
            }
        }
        Some(Attribute::with_args(name, args))
    }

    /// Parse __attribute__((...)) declarations (GCC extension)
    ///
    /// Syntax: __attribute__((attr1, attr2(args), ...))
    pub(super) fn parse_attributes(&mut self) -> AttributeList {
        let mut result = AttributeList::new();

        while self.is_attribute_keyword() {
            self.advance(); // consume __attribute__

            // Expect first '('
            if !self.is_special(b'(') {
                diag::error(
                    self.current_pos(),
                    &gettext("expected '(' after '__attribute__'"),
                );
                return result;
            }
            self.advance();

            // Expect second '('
            if !self.is_special(b'(') {
                diag::error(
                    self.current_pos(),
                    &gettext("expected '(' in '__attribute__'"),
                );
                return result;
            }
            self.advance();

            // Parse comma-separated list of attributes (empty entries allowed
            // for macro-generated lists such as `__attribute__((, unused))`).
            while !self.is_special(b')') && !self.is_eof() {
                if self.is_special(b',') {
                    self.advance();
                    continue;
                }
                if self.peek() != TokenType::Ident {
                    diag::error(
                        self.current_pos(),
                        &gettext("expected identifier or ')' in '__attribute__'"),
                    );
                    while !self.is_special(b',') && !self.is_special(b')') && !self.is_eof() {
                        self.advance();
                    }
                    continue;
                }
                if let Some(attr) = self.parse_single_attribute() {
                    result.push(attr);
                }
                if self.is_special(b',') {
                    self.advance();
                } else if !self.is_special(b')') {
                    diag::error(
                        self.current_pos(),
                        &gettext("expected ',' or ')' in '__attribute__'"),
                    );
                    while !self.is_special(b',') && !self.is_special(b')') && !self.is_eof() {
                        self.advance();
                    }
                }
            }

            // Consume first ')'
            if self.is_special(b')') {
                self.advance();
            } else {
                diag::error(
                    self.current_pos(),
                    &gettext("expected ')' at end of '__attribute__'"),
                );
                return result;
            }

            // Consume second ')'
            if self.is_special(b')') {
                self.advance();
            } else {
                diag::error(
                    self.current_pos(),
                    &gettext("expected ')' at end of '__attribute__'"),
                );
                return result;
            }
        }

        result
    }

    /// Check if current token is a C11 nullability qualifier
    fn is_nullability_qualifier(&self) -> bool {
        self.current_ident()
            .is_some_and(super::is_nullability_qualifier)
    }
    /// The memory effect pending for the declarator being built, consumed.
    ///
    /// Consumed, exactly as `pending.spec.symbol_attrs` is taken, and for the same
    /// reason: `extern int p(void) __attribute__((pure)), q(void);` writes
    /// the attribute on `p`, and leaving it pending gave it to `q` as well.
    /// A callee wrongly believed to write nothing is a miscompile at the
    /// *call site*, so this fails safe -- a later declarator gets `Unknown`
    /// even where gcc would spread a declaration-level attribute across all
    /// of them, which costs precision and nothing else.
    /// The attributes a declaration's specifiers carry, to hand to each of its
    /// declarators in turn. See [`SpecifierAttrs`].
    pub(super) fn specifier_attrs(&self) -> SpecifierAttrs {
        self.pending.spec.clone()
    }

    /// Start the next declarator of a list: it has the specifiers' attributes
    /// and none of the previous declarator's.
    pub(super) fn begin_declarator(&mut self, spec: &SpecifierAttrs) {
        self.pending = PendingDeclAttrs {
            spec: spec.clone(),
            ..Default::default()
        };
    }

    pub(super) fn take_pending_fn_effect(&mut self) -> crate::parse::ast::MemEffect {
        std::mem::replace(
            &mut self.pending.spec.fn_attrs.effect,
            crate::parse::ast::MemEffect::Unknown,
        )
    }

    /// Accumulate the symbol-emission attributes from one attribute list.
    ///
    /// `cleanup(fn)` is resolved to its function here, as the declaration is
    /// read: gcc looks the name up where the attribute is written, so
    /// `int c __attribute__((cleanup(c)))` names the function, not the
    /// variable being declared.
    pub(super) fn merge_symbol_attrs(&mut self, attrs: &AttributeList) {
        let mut symbol_attrs = attrs.symbol_attrs();
        symbol_attrs.cleanup = attrs.find("cleanup").and_then(|a| match a.args.first() {
            Some(AttributeArg::Ident(name)) => self.cleanup_function(name),
            _ => None,
        });
        self.pending.spec.symbol_attrs.merge(&symbol_attrs);
    }

    /// The symbol attributes pending on a member or a parameter `name`,
    /// which names no symbol, dropped with gcc's diagnostic for each -- as
    /// `cleanup(fn)` is, there being no scope to leave.
    pub(super) fn drop_pending_symbol_attrs(&mut self, name: StringId, pos: Position) {
        self.pending.spec.written_attrs.clear();
        let mut attrs = std::mem::take(&mut self.pending.spec.symbol_attrs);
        if attrs.cleanup.take().is_some() {
            Self::warn_cleanup_ignored(pos);
        }
        Self::drop_ifunc(&mut attrs, pos);
        self.drop_symbol_attrs(&mut attrs, name, pos, false);
    }

    /// gcc's diagnostic for each of `weak`, `used`, `visibility`, `alias`,
    /// `retain`, `section` and `tls_model` in `attrs`, written on `name` at
    /// `pos`, which declares no object or function: a `typedef`, a member or
    /// a parameter. Each is dropped. gcc says nothing of `used` on a typedef.
    pub(super) fn drop_symbol_attrs(
        &self,
        attrs: &mut crate::parse::ast::SymbolAttrs,
        name: StringId,
        pos: Position,
        typedef: bool,
    ) {
        let ignored = [
            (std::mem::take(&mut attrs.weak), "weak"),
            (std::mem::take(&mut attrs.used) && !typedef, "used"),
            (attrs.visibility.take().is_some(), "visibility"),
            (attrs.alias.take().is_some(), "alias"),
            (std::mem::take(&mut attrs.retain), "retain"),
        ];
        for (_, attr) in ignored.iter().filter(|(set, _)| *set) {
            diag::group_warning_args(ATTRIBUTE_WARNING, pos, "'{0}' attribute ignored", &[attr]);
        }
        let spelled = self.idents.get_opt(name).unwrap_or("");
        if attrs.section.take().is_some() {
            diag::error_args(pos, "section attribute not allowed for '{0}'", &[spelled]);
        }
        if attrs.tls_model.take().is_some() {
            NotTheVariable::NotAVariable.warn("tls_model", spelled, pos);
        }
        if std::mem::take(&mut attrs.uninitialized) {
            NotTheVariable::NotAVariable.warn("uninitialized", spelled, pos);
        }
    }

    /// A variable's attribute on a declaration of `name` that is not the
    /// kind of variable it wants is dropped with gcc's warning: `tls_model`
    /// wants a thread-local, `uninitialized` an automatic variable, and a
    /// function is no variable at all.
    pub(super) fn check_variable_attrs(
        &self,
        attrs: &mut crate::parse::ast::SymbolAttrs,
        name: StringId,
        pos: Position,
        is_fn: bool,
        storage: crate::types::StorageClass,
        automatic: bool,
    ) {
        let spelled = self.idents.get_opt(name).unwrap_or("");
        let tls = match (
            is_fn,
            storage.contains(crate::types::StorageClass::THREAD_LOCAL),
        ) {
            (true, _) => Some(NotTheVariable::NotAVariable),
            (false, false) => Some(NotTheVariable::NoThreadStorage),
            (false, true) => None,
        };
        if let Some(why) = tls.filter(|_| attrs.tls_model.is_some()) {
            attrs.tls_model = None;
            why.warn("tls_model", spelled, pos);
        }
        let local = match (is_fn, automatic) {
            (true, _) => Some(NotTheVariable::NotAVariable),
            (false, false) => Some(NotTheVariable::NotLocal),
            (false, true) => None,
        };
        if let Some(why) = local.filter(|_| attrs.uninitialized) {
            attrs.uninitialized = false;
            why.warn("uninitialized", spelled, pos);
        }
    }

    /// gcc's diagnostics for the symbol attributes `attrs` on `name`, an
    /// object or function with `linkage`, which only a name with external
    /// linkage may carry: `weak` is an error, `visibility` is ignored, a
    /// name with no linkage is no `alias` -- and an `automatic` object has
    /// no symbol for `used` and `section` to act on. Each is dropped.
    pub(super) fn check_private_symbol_attrs(
        &self,
        attrs: &mut crate::parse::ast::SymbolAttrs,
        name: StringId,
        pos: Position,
        linkage: crate::symbol::Linkage,
        automatic: bool,
    ) {
        if linkage == crate::symbol::Linkage::External {
            return;
        }
        let spelled = self.idents.get_opt(name).unwrap_or("");
        if std::mem::take(&mut attrs.weak) {
            diag::error_args(pos, "weak declaration of '{0}' must be public", &[spelled]);
        }
        if attrs.visibility.take().is_some() {
            diag::group_warning_args(
                ATTRIBUTE_WARNING,
                pos,
                "'{0}' attribute ignored",
                &["visibility"],
            );
        }
        let ignored = [
            (
                linkage == crate::symbol::Linkage::None && attrs.alias.take().is_some(),
                "alias",
            ),
            (automatic && std::mem::take(&mut attrs.used), "used"),
        ];
        for (_, attr) in ignored.iter().filter(|(set, _)| *set) {
            diag::group_warning_args(ATTRIBUTE_WARNING, pos, "'{0}' attribute ignored", &[attr]);
        }
        if automatic && attrs.section.take().is_some() {
            diag::error(
                pos,
                &gettext("section attribute cannot be specified for local variables"),
            );
        }
    }

    /// `ifunc("resolver")` on anything but a function is dropped with gcc's
    /// warning: only a function can be indirect, and the object is declared
    /// as written.
    pub(super) fn drop_ifunc(attrs: &mut crate::parse::ast::SymbolAttrs, pos: Position) {
        let form = attrs.alias.as_ref().map(|a| a.form);
        if form != Some(crate::parse::ast::AliasForm::Ifunc) {
            return;
        }
        attrs.alias = None;
        diag::group_warning_args(
            ATTRIBUTE_WARNING,
            pos,
            "'{0}' attribute ignored",
            &["ifunc"],
        );
    }

    /// gcc's warning for a `cleanup(fn)` it ignores.
    pub(super) fn warn_cleanup_ignored(pos: Position) {
        diag::group_warning_args(
            ATTRIBUTE_WARNING,
            pos,
            "'{0}' attribute ignored",
            &["cleanup"],
        );
    }

    /// `transparent_union` is a union attribute. gcc warns and ignores it
    /// anywhere else rather than rejecting, and so does c17 -- dropping it in
    /// silence would leave the program believing a rule was in force that was
    /// not.
    ///
    /// Shared by the two routes that can reach the mistake: on the
    /// struct-or-union specifier, and trailing after the declarator.
    pub(super) fn warn_transparent_union_ignored(&self, pos: Position) {
        diag::group_warning_args(
            ATTRIBUTE_WARNING,
            pos,
            "'{0}' attribute ignored",
            &["transparent_union"],
        );
    }

    /// Apply every type attribute held over from the declarator: the machine
    /// mode named by `mode(M)`, then `transparent_union`.
    ///
    /// Both are seen mid-declarator and can only land once the type is final,
    /// so every path that finishes a declarator calls this rather than
    /// remembering which attributes exist.
    pub(super) fn apply_pending_type_attrs(&mut self, typ: TypeId) -> TypeId {
        let typ = self.apply_pending_noreturn_pointer(typ);
        let typ = self.apply_pending_fn_type_attrs(typ);
        let typ = self.apply_pending_mode(typ);
        let typ = self.apply_pending_vector_size(typ);
        if let Some(pos) = self.pending.spec.transparent_union.take() {
            if self.types.kind(typ) == TypeKind::Union {
                self.types.set_transparent_union(typ);
            } else {
                self.warn_transparent_union_ignored(pos);
            }
        }
        typ
    }

    /// `noreturn` on a declarator that declares no function: on a pointer to
    /// a function it makes the function noreturn, as gcc's `volatile`
    /// function type does, so every call through the pointer is one that
    /// does not return. Anywhere else gcc warns and ignores it, as it does
    /// `returns_twice` and `nothrow`, which only a function's declaration
    /// can carry. A function declarator has consumed all three already.
    fn apply_pending_noreturn_pointer(&mut self, typ: TypeId) -> TypeId {
        if self.types.kind(typ) == TypeKind::Function {
            return typ;
        }
        let pointee = self
            .types
            .base_type(typ)
            .filter(|_| self.types.kind(typ) == TypeKind::Pointer)
            .filter(|&f| self.types.kind(f) == TypeKind::Function);
        let typ = match pointee {
            Some(func) if std::mem::take(&mut self.pending.spec.fn_attrs.noreturn) => {
                let mut func = self.types.get(func).clone();
                if let Some(ft) = func.fn_type_mut() {
                    ft.noreturn = true;
                }
                let func = self.types.intern(func);
                let mut ptr = self.types.get(typ).clone();
                ptr.set_base(func);
                self.types.intern(ptr)
            }
            _ => typ,
        };
        self.drop_fn_decl_attrs(typ);
        typ
    }

    /// gcc's diagnostic for each attribute only a function may carry that
    /// is still pending on a declarator of type `typ` that declares no
    /// function -- a typedef of a function type among them -- which drops
    /// them: `noreturn`, `returns_twice` and `nothrow`, then the rest in
    /// the order written.
    pub(super) fn drop_fn_decl_attrs(&mut self, typ: TypeId) {
        self.check_format_uses(typ);
        let pos = self.current_pos();
        let attrs = &mut self.pending.spec.fn_attrs;
        let dropped = [
            (std::mem::take(&mut attrs.noreturn), "noreturn"),
            (std::mem::take(&mut attrs.returns_twice), "returns_twice"),
            (std::mem::take(&mut attrs.nothrow), "nothrow"),
        ];
        let written = std::mem::take(&mut attrs.function_only);
        for (_, name) in dropped.iter().filter(|(set, _)| *set) {
            diag::group_warning_args(ATTRIBUTE_WARNING, pos, "'{0}' attribute ignored", &[name]);
        }
        let points_to_function = self.types.kind(typ) == TypeKind::Pointer
            && self
                .types
                .base_type(typ)
                .is_some_and(|f| self.types.kind(f) == TypeKind::Function);
        let function_type = points_to_function || self.types.kind(typ) == TypeKind::Function;
        for (name, pos) in written {
            let Some((_, verdict)) = function_only(name) else {
                continue;
            };
            match verdict {
                FunctionOnly::Declaration => {}
                FunctionOnly::Const if points_to_function => continue,
                FunctionOnly::Const => {}
                FunctionOnly::FunctionType if function_type => continue,
                FunctionOnly::FunctionType => {
                    diag::group_warning_args(
                        ATTRIBUTE_WARNING,
                        pos,
                        "'{0}' attribute only applies to function types",
                        &[name],
                    );
                    continue;
                }
                FunctionOnly::Malloc => {
                    diag::group_warning(
                        ATTRIBUTE_WARNING,
                        pos,
                        &gettext("'malloc' attribute ignored; valid only for functions"),
                    );
                    continue;
                }
                FunctionOnly::Refused => {
                    diag::error_args(pos, "'{0}' attribute applies only to functions", &[name]);
                    continue;
                }
            }
            diag::group_warning_args(ATTRIBUTE_WARNING, pos, "'{0}' attribute ignored", &[name]);
        }
    }

    /// Fold the function attributes `attrs` carries into those pending for
    /// the declaration being parsed. Of `stack_protect` and
    /// `no_stack_protector`, the first written wins and gcc's warning names
    /// the other -- in the same list or another.
    fn merge_fn_attrs(&mut self, attrs: &AttributeList, pos: Position) {
        let target = self.types.target();
        let mut fn_attrs = attrs.function_attrs(target);
        // An attribute this target does not have was warned about as
        // unknown already.
        fn_attrs.function_only = attrs
            .attrs
            .iter()
            .filter(|a| crate::kw::spelling_exists_on(&a.name, target.arch))
            .filter_map(|a| function_only(&a.name))
            .map(|(name, _)| (name, pos))
            .collect();
        let in_list = attrs.stack_protect().err();
        let across = self
            .pending
            .spec
            .fn_attrs
            .stack_protect
            .combine(fn_attrs.stack_protect)
            .err();
        if let Some(kept) = in_list.or(across) {
            Self::warn_stack_protect_conflict(kept, pos);
        }
        self.pending.spec.fn_attrs.merge(&fn_attrs);
        for attr in &attrs.attrs {
            let name = match attr.name.trim_matches('_') {
                "format" => "format",
                "format_arg" => "format_arg",
                _ => continue,
            };
            self.pending.spec.fn_attrs.format_uses.push(FormatUse {
                name,
                args: attr.args.clone(),
                pos,
            });
        }
    }

    /// Check each pending `format` and `format_arg` attribute against the
    /// function type `typ` -- or the one it points to -- as gcc does, and
    /// drop them: c17 reads them for nothing else. A function without a
    /// prototype is not checked, as gcc does not.
    pub(super) fn check_format_uses(&mut self, typ: TypeId) {
        let uses = std::mem::take(&mut self.pending.spec.fn_attrs.format_uses);
        let func = match self.types.kind(typ) {
            TypeKind::Function => Some(typ),
            TypeKind::Pointer => self
                .types
                .base_type(typ)
                .filter(|&f| self.types.kind(f) == TypeKind::Function),
            _ => None,
        };
        let Some(func) = func else { return };
        let Some(ft) = self.types.fn_type(func).cloned() else {
            return;
        };
        let Some(params) = ft.params else { return };
        for u in uses {
            let want = if u.name == "format" { 3 } else { 1 };
            if u.args.len() != want {
                diag::error_args(
                    u.pos,
                    "wrong number of arguments specified for '{0}' attribute",
                    &[u.name],
                );
                diag::note_args(
                    u.pos,
                    "expected {0}, found {1}",
                    &[&want.to_string(), &u.args.len().to_string()],
                );
                continue;
            }
            if u.name == "format_arg" {
                self.check_format_arg(&u, &params, Some(ft.ret));
            } else {
                self.check_format(&u, &params, ft.variadic);
            }
        }
    }

    /// Whether `typ` is a pointer to plain `char`, however qualified, as a
    /// format string is: not `signed char` or `unsigned char`.
    fn is_char_pointer(&self, typ: TypeId) -> bool {
        self.types.kind(typ) == TypeKind::Pointer
            && self.types.base_type(typ).is_some_and(|c| {
                self.types.kind(c) == TypeKind::Char
                    && !self
                        .types
                        .modifiers(c)
                        .intersects(TypeModifiers::SIGNED | TypeModifiers::UNSIGNED)
            })
    }

    /// The parameter `arg` (argument `argno` of `attr`, numbered as gcc
    /// numbers them, or none for `format_arg`) names, reported in gcc's
    /// words when it names none: `Ok(None)` for 0 where `zero` allows it.
    fn format_position(
        &self,
        attr: &str,
        argno: Option<usize>,
        arg: &AttributeArg,
        params: &[TypeId],
        zero: bool,
        pos: Position,
    ) -> Result<Option<i128>, ()> {
        let which = argno
            .map(|n| format!("argument {n}"))
            .unwrap_or_else(|| "argument".into());
        let warn = |template: &str, value: &str| {
            let msg = template.replace("{w}", &which);
            diag::group_warning_args(ATTRIBUTE_WARNING, pos, &msg, &[attr, value]);
            Err(())
        };
        let n = match arg {
            AttributeArg::Int(n) => *n,
            AttributeArg::Other {
                spelled,
                typ,
                integral,
            } => {
                return if *integral {
                    warn(
                        "'{0}' attribute {w} value '{1}' is not an integer constant",
                        spelled,
                    )
                } else {
                    warn("'{0}' attribute {w} has type '{1}'", typ)
                };
            }
            AttributeArg::String(s) => {
                let typ = format!("char[{}]", s.len() + 1);
                return warn("'{0}' attribute {w} has type '{1}'", &typ);
            }
            AttributeArg::Ident(s) => {
                return warn(
                    "'{0}' attribute {w} value '{1}' is not an integer constant",
                    s,
                );
            }
        };
        if n == 0 {
            return if zero {
                Ok(None)
            } else {
                warn(
                    "'{0}' attribute {w} value '{1}' does not refer to a function parameter",
                    "0",
                )
            };
        }
        if n < 0 || n > params.len() as i128 {
            let msg = format!(
                "'{{0}}' attribute {which} value '{{1}}' exceeds the number of function parameters {}",
                params.len()
            );
            diag::group_warning_args(ATTRIBUTE_WARNING, pos, &msg, &[attr, &n.to_string()]);
            return Err(());
        }
        Ok(Some(n))
    }

    /// `format_arg(n)`: parameter `n` is a format string, and so is what the
    /// function returns.
    fn check_format_arg(&self, u: &FormatUse, params: &[TypeId], ret: Option<TypeId>) {
        let Ok(Some(n)) = self.format_position(u.name, None, &u.args[0], params, false, u.pos)
        else {
            return;
        };
        let param = params[n as usize - 1];
        if !self.is_char_pointer(param) {
            let have = self.types.format_type(param, Some(self.idents));
            diag::error_args(
                u.pos,
                "'format_arg' attribute argument value '{0}' refers to parameter type '{1}'",
                &[&n.to_string(), &have],
            );
            return;
        }
        if !ret.is_some_and(|r| self.is_char_pointer(r)) {
            diag::error(u.pos, "function does not return string type");
        }
    }

    /// `format(archetype, n, m)`: parameter `n` is the format string of the
    /// archetype's kind, and the arguments to format begin at the `...` --
    /// parameter `m` -- or are not checked, for `m` 0.
    fn check_format(&self, u: &FormatUse, params: &[TypeId], variadic: bool) {
        let archetype = match &u.args[0] {
            AttributeArg::Ident(a) => a.trim_matches('_').to_string(),
            _ => {
                diag::error(u.pos, "unrecognized format specifier");
                return;
            }
        };
        const KNOWN: [&str; 14] = [
            "printf",
            "scanf",
            "strftime",
            "strfmon",
            "gnu_printf",
            "gnu_scanf",
            "gnu_strftime",
            "gnu_strfmon",
            "gcc_diag",
            "gcc_tdiag",
            "gcc_cdiag",
            "gcc_cxxdiag",
            "gcc_dump_printf",
            "asm_fprintf",
        ];
        if archetype == "NSString" {
            diag::group_warning_args(
                "format",
                u.pos,
                "'{0}' is only allowed in Objective-C dialects",
                &[&archetype],
            );
            return;
        }
        if !KNOWN.contains(&archetype.as_str()) {
            let spelled = match &u.args[0] {
                AttributeArg::Ident(a) => a.clone(),
                _ => archetype.clone(),
            };
            diag::group_warning_args(
                "format",
                u.pos,
                "'{0}' is an unrecognized format function type",
                &[&spelled],
            );
            return;
        }
        let Ok(Some(n)) = self.format_position(u.name, Some(2), &u.args[1], params, false, u.pos)
        else {
            return;
        };
        let param = params[n as usize - 1];
        if !self.is_char_pointer(param) {
            let have = self.types.format_type(param, Some(self.idents));
            diag::error_args(
                u.pos,
                "'format' attribute argument 2 value '{0}' refers to parameter type '{1}'",
                &[&n.to_string(), &have],
            );
            return;
        }
        let first = match &u.args[2] {
            AttributeArg::Int(m) if *m > 0 && (!variadic || *m <= params.len() as i128) => {
                diag::error_args(
                    u.pos,
                    "'format' attribute argument 3 value '{0}' does not refer to a variable argument list",
                    &[&m.to_string()],
                );
                return;
            }
            AttributeArg::Int(m) if *m > 0 => *m,
            AttributeArg::Int(m) if *m < 0 => {
                let msg = format!(
                    "'{{0}}' attribute argument 3 value '{{1}}' exceeds the number of function parameters {}",
                    params.len()
                );
                diag::group_warning_args(
                    ATTRIBUTE_WARNING,
                    u.pos,
                    &msg,
                    &["format", &m.to_string()],
                );
                return;
            }
            AttributeArg::Int(_) => 0,
            other => {
                let _ = self.format_position(u.name, Some(3), other, params, true, u.pos);
                return;
            }
        };
        if first != 0 && first != params.len() as i128 + 1 {
            diag::error(u.pos, "argument to be formatted is not '...'");
            return;
        }
        if first != 0 && matches!(archetype.as_str(), "strftime" | "gnu_strftime") {
            diag::error(u.pos, "strftime formats cannot format arguments");
        }
    }

    /// gcc's warning for a function given both `stack_protect` and
    /// `no_stack_protector`, which keeps `kept`.
    pub(super) fn warn_stack_protect_conflict(
        kept: crate::parse::ast::StackProtectAttr,
        pos: Position,
    ) {
        use crate::parse::ast::StackProtectAttr;
        let ignored = match kept {
            StackProtectAttr::Protect => StackProtectAttr::Exempt,
            _ => StackProtectAttr::Protect,
        };
        diag::group_warning_args(
            ATTRIBUTE_WARNING,
            pos,
            "ignoring attribute '{0}' because it conflicts with attribute '{1}'",
            &[ignored.name(), kept.name()],
        );
    }

    /// Hold the function-type attributes `attrs` names for the declarator
    /// being parsed: a calling convention, refusing a second one that
    /// disagrees with it -- in the same list or another -- as gcc does;
    /// `nocf_check`, which only branch protection gives a meaning, gcc
    /// warning that it is ignored otherwise; and aarch64's
    /// `aarch64_vector_pcs`.
    fn merge_fn_type_attrs(&mut self, attrs: &AttributeList, pos: Position) {
        if self.types.target().arch == crate::target::Arch::Aarch64 {
            self.merge_vector_pcs(attrs, pos);
        }
        if attrs.has_attr("nocf_check") {
            if self.cf_branch {
                self.pending.spec.fn_type.nocf_check = Some(pos);
            } else {
                diag::group_warning(
                    ATTRIBUTE_WARNING,
                    pos,
                    "'nocf_check' attribute ignored. Use '-fcf-protection' option to enable it",
                );
            }
        }
        if self.types.target().arch != crate::target::Arch::X86_64 {
            return;
        }
        let both = attrs.find("ms_abi").is_some() && attrs.find("sysv_abi").is_some();
        let conflict = match (self.pending.spec.fn_type.conv, attrs.calling_conv()) {
            (Some((held, _)), Some(new)) => held != new,
            _ => false,
        };
        if both || conflict {
            diag::error(pos, "'ms_abi' and 'sysv_abi' attributes are not compatible");
            return;
        }
        if let Some(conv) = attrs.calling_conv() {
            self.pending.spec.fn_type.conv = Some((conv, pos));
        }
    }

    /// Hold `aarch64_vector_pcs` for the declarator being parsed, refusing
    /// an argument as gcc does.
    ///
    /// The AAPCS64 vector procedure call standard differs from the base one
    /// only in what a callee preserves: all 128 bits of v8-v23, where the
    /// base standard preserves the low 64 bits of v8-v15 alone. Arguments
    /// and results travel in the same registers and the same stack slots,
    /// and a caller written for the base standard already assumes every
    /// register the vector one lets a callee change -- v0-v7 and v24-v31 --
    /// changed, and more besides. So a call to such a function is compiled
    /// with the base convention and is correct, merely saving what it need
    /// not; gcc's own calls keep values in v16-v23 across one, which c17's
    /// do not. A *definition* is the side that would have to keep the
    /// stronger promise, and `bind` refuses one.
    fn merge_vector_pcs(&mut self, attrs: &AttributeList, pos: Position) {
        let Some(attr) = attrs.find("aarch64_vector_pcs") else {
            return;
        };
        if !attr.args.is_empty() {
            diag::error_args(
                pos,
                "wrong number of arguments specified for '{0}' attribute",
                &["aarch64_vector_pcs"],
            );
            return;
        }
        self.pending.spec.fn_type.vector_pcs = Some(pos);
    }

    /// Give the declared type the function-type attributes its declaration
    /// names.
    ///
    /// gcc's placement rule for an attribute that needs a function type: a
    /// function takes it, a pointer to a function hands it to the function it
    /// points at -- `__attribute__((ms_abi)) long (*fp)(long)` is a pointer
    /// to an `ms_abi` function -- and anything else, including a pointer to
    /// such a pointer, warns and ignores it. `sysv_abi` names the default,
    /// so it changes nothing but is placed by the same rule.
    fn apply_pending_fn_type_attrs(&mut self, typ: TypeId) -> TypeId {
        let pending = std::mem::take(&mut self.pending.spec.fn_type);
        self.apply_fn_type_attrs(pending, typ)
    }

    /// [`Self::apply_pending_fn_type_attrs`] for the attributes `pending`,
    /// by the same placement rule: what a grouped declarator holds is
    /// placed on the type the group is derived over.
    pub(super) fn apply_fn_type_attrs(&mut self, pending: FnTypeAttrs, typ: TypeId) -> TypeId {
        if pending.conv.is_none() && pending.nocf_check.is_none() && pending.vector_pcs.is_none() {
            return typ;
        }
        let func = match self.types.kind(typ) {
            TypeKind::Function => Some(typ),
            TypeKind::Pointer => self
                .types
                .base_type(typ)
                .filter(|&b| self.types.kind(b) == TypeKind::Function),
            _ => None,
        };
        let Some(func) = func else {
            let conv = pending.conv.map(|(conv, pos)| {
                let name = match conv {
                    crate::abi::CallingConv::Win64 => "ms_abi",
                    crate::abi::CallingConv::C => "sysv_abi",
                };
                (name, pos)
            });
            let nocf = pending.nocf_check.map(|pos| ("nocf_check", pos));
            let vpcs = pending.vector_pcs.map(|pos| ("aarch64_vector_pcs", pos));
            for (name, pos) in conv.into_iter().chain(nocf).chain(vpcs) {
                diag::group_warning_args(
                    ATTRIBUTE_WARNING,
                    pos,
                    "'{0}' attribute only applies to function types",
                    &[name],
                );
            }
            return typ;
        };
        let mut changed = self.types.get(func).clone();
        if let Some(ft) = changed.fn_type_mut() {
            if let Some((conv, _)) = pending.conv {
                ft.conv = conv;
            }
            ft.nocf_check |= pending.nocf_check.is_some();
            ft.vector_pcs |= pending.vector_pcs.is_some();
        }
        let changed = self.types.intern(changed);
        if func == typ {
            return changed;
        }
        let mut ptr = self.types.get(typ).clone();
        ptr.set_base(changed);
        self.types.intern(ptr)
    }

    /// Apply `__attribute__((vector_size(N)))` to a declared type.
    ///
    /// The type becomes a vector of `N / sizeof(element)` elements, laid out
    /// as the array of them gcc lays it out as (see `TypeTable::vector_of`).
    pub(super) fn apply_pending_vector_size(&mut self, typ: TypeId) -> TypeId {
        let Some((bytes, pos)) = self.pending.spec.vector_size.take() else {
            return typ;
        };
        let elem_size = self.types.byte_size(typ).get();
        // A lane is a real number: no complex type, and no `_Bool`.
        let t = &*self.types;
        let lane = (t.is_integer(typ) || t.is_float(typ))
            && !t.is_complex(typ)
            && t.kind(typ) != TypeKind::Bool;
        if elem_size == 0 || !lane {
            diag::error(
                pos,
                &gettext("invalid vector type for attribute 'vector_size'"),
            );
            return typ;
        }
        // The same ceiling `derive_array_type` applies, and for the same
        // reason: this interns an array directly, so nothing else would catch
        // an absurd width. Without it `vector_size(4294967296)` quietly
        // produced a four-gigabyte type, and a width near `u64::MAX` made
        // `next_power_of_two` overflow -- a panic in a debug build.
        let max = self.types.max_object_bytes();
        if bytes > max.get() {
            diag::error_args(
                pos,
                "'vector_size' attribute argument value '{0}' exceeds {1}, the maximum object size",
                &[&bytes.to_string(), &max.to_string()],
            );
            return typ;
        }
        if bytes % elem_size != 0 {
            diag::error(
                pos,
                &gettext("vector size not an integral multiple of component size"),
            );
            return typ;
        }
        // gcc refuses any other lane count at the declaration, so every
        // vector a convention has to pass is one of its widths.
        let count = bytes / elem_size;
        if !count.is_power_of_two() {
            diag::error_args(
                pos,
                "number of vector components {0} not a power of two",
                &[&count.to_string()],
            );
            return typ;
        }
        // An `aligned(n)` written alongside has to be applied here rather
        // than left to the later attribute pass, since an explicit alignment
        // may not reduce one already recorded.
        let written = self.pending.spec.attr_align.take();
        self.types.vector_of(typ, count as usize, written)
    }

    /// Apply `__attribute__((mode(M)))` to a declared type.
    ///
    /// A machine mode names a width, and the attribute replaces the declared
    /// type with the one of that width in the same family -- keeping the
    /// declared signedness, so `typedef unsigned u8 __attribute__((mode(QI)));`
    /// is unsigned and the `int` spelling is signed. glibc's `register_t` is
    /// `__mode__(__word__)`, which is why leaving this unimplemented sized it
    /// 4 bytes against gcc's 8.
    ///
    /// gcc refuses a mode of another class than the declared type -- a
    /// floating mode on an integer type, an integer mode on a floating one,
    /// any mode on `_Bool` or an aggregate -- a pointer mode other than the
    /// pointer width, a non-integer mode on an enumeration, a mode it cannot
    /// emulate and a name that is no mode at all; so does c17, in gcc's
    /// words, and the declared type stays.
    ///
    /// A mode gcc accepts that c17 does not implement -- `V4SF` and the other
    /// vector modes, which need vector types -- keeps the warning, because
    /// ignoring it would silently change what the program computes.
    pub(super) fn apply_pending_mode(&mut self, typ: TypeId) -> TypeId {
        let Some((written, pos)) = self.pending.spec.mode.take() else {
            return typ;
        };
        // gcc strips a `__` on both sides, and only both: `_SI_` and `__SI`
        // name no mode.
        let mode = written
            .strip_prefix("__")
            .and_then(|m| m.strip_suffix("__"))
            .filter(|m| !m.is_empty())
            .unwrap_or(&written)
            .to_string();
        let class = MachineModeClass::of(&mode, self.types.target().arch);
        if !self.mode_fits_type(class, &mode, &written, typ, pos) {
            return typ;
        }
        // A pointer at the pointer width is the type it already is.
        if self.types.kind(typ) == TypeKind::Pointer {
            return typ;
        }
        let unsigned = self.types.is_unsigned(typ);
        let t = &self.types;
        let mapped = match (class, mode.as_str()) {
            // Integer modes, by the width `MachineModeClass::of` gives each
            // name -- `QI` to `TI`, and gcc's aliases for the ones the target
            // picks: `byte`, `word`, `pointer`, `unwind_word` and libgcc's.
            (MachineModeClass::Int(8), _) => Some(if unsigned { t.uchar_id } else { t.schar_id }),
            (MachineModeClass::Int(16), _) => Some(if unsigned { t.ushort_id } else { t.short_id }),
            (MachineModeClass::Int(32), _) => Some(if unsigned { t.uint_id } else { t.int_id }),
            (MachineModeClass::Int(64), _) => Some(if unsigned { t.ulong_id } else { t.long_id }),
            (MachineModeClass::Int(128), _) => {
                Some(if unsigned { t.uint128_id } else { t.int128_id })
            }
            // Floating modes. `XF` is the x87 extended format and `TF` IEEE
            // binary128 -- both sixteen bytes on x86-64 and *not*
            // interchangeable, so they map to their own types rather than to a
            // width.
            //
            // The binary128 modes are offered only where the type is. c17 does
            // not support `_Float128` on macOS and deliberately predefines no
            // `__FLT128_*` family there, so that `<float.h>` cannot advertise a
            // type whose every operation fails to link. Handing the same type
            // back through a mode attribute defeated that: `mode(TF)` on Apple
            // arm64 produced a type needing `__divtf3` and `__multf3`, which
            // that platform has no equivalent of. `has_float128` is the one
            // condition both places ask.
            (_, "HF") => Some(t.float16_id),
            (_, "SF") => Some(t.float_id),
            (_, "DF") => Some(t.double_id),
            (_, "XF") => Some(t.longdouble_id),
            (_, "TF") if t.has_float128() => Some(t.float128_id),
            // Complex modes, named for the format of each half. glibc's
            // <bits/floatn.h> declares `__cfloat128` with `mode(TC)`, which was
            // 285 of the warnings a CPython build produced.
            (_, "HC") => Some(t.complex_float16_id),
            (_, "SC") => Some(t.complex_float_id),
            (_, "DC") => Some(t.complex_double_id),
            (_, "XC") => Some(t.complex_longdouble_id),
            (_, "TC") if t.has_float128() => Some(t.complex_float128_id),
            _ => None,
        };
        match mapped {
            Some(m) => {
                // The declared type's qualifiers survive; only its width and
                // family change.
                let quals = self.types.modifiers(typ)
                    & (TypeModifiers::CONST
                        | TypeModifiers::VOLATILE
                        | TypeModifiers::ATOMIC
                        | crate::types::Type::ADDRESS_SPACES);
                if quals.is_empty() {
                    m
                } else {
                    let mut q = self.types.get(m).clone();
                    q.modifiers |= quals;
                    self.types.intern(q)
                }
            }
            None => {
                diag::group_warning_args(
                    ATTRIBUTE_WARNING,
                    pos,
                    "'mode({0})' is not implemented; the declared type is used unchanged",
                    &[&mode],
                );
                typ
            }
        }
    }

    /// Whether the machine mode `mode` (spelled `written`) of class `class`
    /// may replace the declared type `typ`, reporting at `pos`, in gcc's
    /// words and gcc's order, the reason it may not.
    fn mode_fits_type(
        &self,
        class: MachineModeClass,
        mode: &str,
        written: &str,
        typ: TypeId,
        pos: Position,
    ) -> bool {
        let t = &self.types;
        let refusal = match (class, t.kind(typ)) {
            (MachineModeClass::Unknown, _) => {
                diag::error_args(pos, "unknown machine mode '{0}'", &[written]);
                return false;
            }
            (MachineModeClass::Unemulated, _) => "unable to emulate '{0}'",
            // Left to the warning that it is not implemented.
            (MachineModeClass::Vector, _) => return true,
            (MachineModeClass::Int(bits), TypeKind::Pointer)
                if bits == t.target().pointer_width =>
            {
                return true
            }
            (_, TypeKind::Pointer) => "invalid pointer mode '{0}'",
            (MachineModeClass::Int(_), TypeKind::Enum) => return true,
            (_, TypeKind::Enum) => "cannot use mode '{0}' for enumerated types",
            (MachineModeClass::Int(_), TypeKind::Bool) => {
                "mode '{0}' applied to inappropriate type"
            }
            (MachineModeClass::Int(_), _) if t.is_integer(typ) && !t.is_complex(typ) => {
                return true
            }
            (MachineModeClass::Float, _) if t.is_float(typ) => return true,
            (MachineModeClass::Complex, _) if t.is_complex(typ) => return true,
            _ => "mode '{0}' applied to inappropriate type",
        };
        diag::error_args(pos, refusal, &[mode]);
        false
    }

    /// Apply alignment from __attribute__((aligned(N))) to pending.spec.alignas.
    /// Merges max: multiple aligned attrs → strictest wins.
    fn apply_attribute_alignment(&mut self, attrs: &AttributeList) {
        if let Some(align) = attrs.get_alignment(self.types.biggest_alignment()) {
            self.raise_pending_alignas(align);
        }
    }

    /// Raise the declaration's pending alignment to `align`, ignoring a value
    /// that is not a power of two.
    pub(super) fn raise_pending_alignas(&mut self, align: u32) {
        if align > 0 && align.is_power_of_two() {
            self.pending.spec.alignas =
                Some(self.pending.spec.alignas.map_or(align, |e| e.max(align)));
        }
    }

    /// `skip_extensions` for the position just after a declarator, where an
    /// `aligned` attribute names that declarator alone and an asm label may
    /// appear once.
    pub(super) fn skip_extensions_after_declarator(&mut self) {
        self.skip_extensions_inner(true, true)
    }

    /// `skip_extensions` for the position just before a subsequent declarator
    /// after `,`, where attributes apply to that declarator but no asm label
    /// may appear.
    pub(super) fn skip_extensions_before_declarator(&mut self) {
        self.skip_extensions_inner(true, false)
    }

    /// Parse __attribute__ and nullability extensions, wiring aligned() to
    /// pending.spec.alignas. Does not accept asm labels (valid only after a
    /// complete declarator).
    pub(super) fn skip_extensions(&mut self) {
        self.skip_extensions_inner(false, false)
    }

    fn skip_extensions_inner(&mut self, declarator_scoped: bool, allow_asm: bool) {
        let mut saw_asm = false;
        loop {
            if self.is_attribute_keyword() {
                let pos = self.current_pos();
                let attrs = self.parse_attributes();
                // A struct or union's order is written in its specifier; on
                // a declaration or declarator gcc ignores it, and says so.
                if attrs.find("scalar_storage_order").is_some() {
                    diag::group_warning_args(
                        ATTRIBUTE_WARNING,
                        pos,
                        "'{0}' attribute ignored",
                        &["scalar_storage_order"],
                    );
                }
                self.apply_declaration_attrs(&attrs, pos, declarator_scoped);
            } else if allow_asm && !saw_asm && self.is_asm_keyword() {
                saw_asm = true;
                self.parse_asm_label();
            } else if self.is_nullability_qualifier() {
                self.advance();
            } else {
                break;
            }
        }
    }

    /// Hand an attribute list written in a declaration to the slots of the
    /// declaration being parsed: among its specifiers, or, when
    /// `declarator_scoped`, after one declarator (where `aligned` is that
    /// declarator's alone).
    pub(super) fn apply_declaration_attrs(
        &mut self,
        attrs: &AttributeList,
        pos: Position,
        declarator_scoped: bool,
    ) {
        for attr in &attrs.attrs {
            if attr.is_named("mode") {
                if let Some(AttributeArg::Ident(m)) = attr.args.first() {
                    self.pending.spec.mode = Some((m.clone(), pos));
                }
            } else if attr.is_named("vector_size") {
                if let Some(AttributeArg::Int(n)) = attr.args.first() {
                    self.pending.spec.vector_size =
                        Some((u64::try_from(*n).unwrap_or(u64::MAX), pos));
                }
            } else if attr.is_named("aligned") {
                if let Some(AttributeArg::Int(n)) = attr.args.first() {
                    self.pending.spec.attr_align = Some(*n as u32);
                }
            }
        }
        if declarator_scoped {
            if let Some(align) = attrs.get_alignment(self.types.biggest_alignment()) {
                if align > 0 && align.is_power_of_two() {
                    self.pending.declarator_align = Some(
                        self.pending
                            .declarator_align
                            .map_or(align, |a| a.max(align)),
                    );
                }
            }
        } else {
            self.apply_attribute_alignment(attrs);
        }
        if attrs.has_transparent_union() {
            self.pending.spec.transparent_union = Some(self.current_pos());
        }
        self.pending.spec.packed |= attrs.has_packed();
        self.pending
            .spec
            .written_attrs
            .extend(attrs.attrs.iter().cloned());
        self.merge_symbol_attrs(attrs);
        self.merge_fn_type_attrs(attrs, pos);
        self.merge_fn_attrs(attrs, pos);
    }
}

/// The attributes written among a declaration's specifiers.
///
/// gcc applies those to every declarator in the list -- in
/// `__attribute__((aligned(32))) void f(void), g(void);` both functions are
/// aligned, and in `__attribute__((weak)) int a, b;` both objects are weak --
/// while an attribute written after a declarator belongs to that declarator
/// alone. The parser collects both kinds into the same pending slots, so the
/// specifiers' share is snapshotted before the first declarator and restored
/// for each one after it ([`Parser::begin_declarator`]). Without it a later
/// declarator either lost the specifiers' attributes or inherited the
/// previous declarator's.
#[derive(Clone, Default)]
pub(super) struct SpecifierAttrs {
    /// Explicit alignment from _Alignas in current declaration
    /// Cleared after each declaration is parsed.
    pub(super) alignas: Option<u32>,
    /// Where the `_Alignas` *keyword* was written, when that is what set
    /// `pending.spec.alignas`.
    ///
    /// Kept apart from the value because C11 6.7.5p2 constrains the keyword and
    /// not the GNU `aligned` attribute, which shares the same slot: `aligned`
    /// is legal on a typedef and is the only way to align one, so a check that
    /// could not tell them apart would either miss the constraint or break
    /// every aligned typedef.
    pub(super) alignas_kw: Option<Position>,
    /// The machine mode named by `__attribute__((mode(M)))` on the declaration
    /// being parsed, and where it was written. Held like `pending.spec.alignas`
    /// because the attribute is seen while the declarator is being consumed and
    /// can only be applied once the type is final.
    pub(super) mode: Option<(String, Position)>,
    /// The width in bytes named by `__attribute__((vector_size(N)))` on the
    /// declaration being parsed, and where it was written. Held like
    /// `pending.spec.mode`, and applied at the same point, because it replaces the
    /// declared type.
    pub(super) vector_size: Option<(u64, Position)>,
    /// The alignment written by `__attribute__((aligned(N)))` in the list
    /// being parsed, recorded as it is seen.
    ///
    /// `apply_attribute_alignment` folds the same value into `pending.spec.alignas`
    /// later, which is too late for `vector_size`: a vector aligns to its own
    /// width unless the source says otherwise, and the two are written in one
    /// list -- `__attribute__((vector_size(32), aligned(16)))`.
    pub(super) attr_align: Option<u32>,
    /// `__attribute__((transparent_union))` written *after* the declarator,
    /// which is how glibc spells it -- `typedef union { ... } __SOCKADDR_ARG
    /// __attribute__((__transparent_union__));`. Held for the same reason as
    /// `pending.spec.mode`: the attribute is consumed while the declarator is, and
    /// only the finished type can carry it.
    pub(super) transparent_union: Option<Position>,
    /// `__attribute__((packed))` written on the declaration being parsed.
    /// Only a struct or union member claims it, as half of its
    /// [`crate::types::MemberAlign`]; anywhere else gcc ignores it too, and
    /// the declaration's end clears it.
    pub(super) packed: bool,
    /// `weak`, `used`, `section(...)`, `visibility(...)` seen on the
    /// declaration being parsed. Accumulated like `pending.spec.alignas`, because
    /// an attribute may appear before the declarator, after it, or on the
    /// specifier, and the declarator is built once at the end.
    pub(super) symbol_attrs: crate::parse::ast::SymbolAttrs,
    /// Every attribute written on the declaration being parsed, as written:
    /// what `__builtin_has_attribute` asks of the declaration once it is
    /// bound (`written_attrs`). Carried as `pending.spec.symbol_attrs` is.
    pub(super) written_attrs: Vec<super::attribute::Attribute>,
    /// Emission-affecting function attributes seen so far in the declaration
    /// being parsed. Accumulated like `pending.spec.alignas` because a
    /// `constructor` / `noinline` attribute may appear before the declaration
    /// specifiers, between the type and the declarator, or after the
    /// parameter list. Cleared at the start of each external declaration.
    pub(super) fn_attrs: crate::parse::ast::FunctionAttrs,
    /// The function-type attributes -- `ms_abi`, `sysv_abi`, `nocf_check`
    /// -- awaiting the declarator whose function type they belong to. A
    /// property of the type, so they are applied with the other type
    /// attributes (`apply_pending_type_attrs`) and taken there.
    pub(super) fn_type: super::attribute::FnTypeAttrs,
}

/// The attributes of a function *type* awaiting the declarator they belong
/// to, each with where it was written: placed by
/// [`Parser::apply_pending_fn_type_attrs`].
#[derive(Clone, Copy, Default)]
pub(super) struct FnTypeAttrs {
    /// `ms_abi` or `sysv_abi` (x86-64 only).
    conv: Option<(crate::abi::CallingConv, Position)>,
    /// `nocf_check`, under branch protection.
    nocf_check: Option<Position>,
    /// `aarch64_vector_pcs` (aarch64 only).
    vector_pcs: Option<Position>,
}

impl FnTypeAttrs {
    /// Take on `inner`'s attributes, which a group nested in this
    /// declarator wrote, for the type this level will place them on; one
    /// written here first is kept.
    pub(super) fn absorb(&mut self, inner: FnTypeAttrs) {
        self.conv = self.conv.or(inner.conv);
        self.nocf_check = self.nocf_check.or(inner.nocf_check);
        self.vector_pcs = self.vector_pcs.or(inner.vector_pcs);
    }
}

/// Every slot an attribute list writes for the declaration being parsed.
///
/// A type-name -- in a cast, `sizeof`, `_Alignof`, `typeof`, a compound
/// literal -- can carry attributes of its own, and can sit in the middle of a
/// declaration: `int x = sizeof(long __attribute__((aligned(16))));`. Its
/// attributes go through the same parser and the same slots as a
/// declaration's, so the type-name takes the enclosing declaration's state
/// aside while it is parsed ([`Parser::take_pending_decl_attrs`]) and hands it
/// back afterwards. Otherwise the `aligned(16)` above would align `x`.
#[derive(Default)]
pub(super) struct PendingDeclAttrs {
    pub(super) spec: SpecifierAttrs,
    /// Alignment from an attribute written *after* a declarator.
    ///
    /// Kept apart from `pending.spec.alignas` because the two have different
    /// scope: `_Alignas`, and an attribute in the specifier position, belong
    /// to the whole declaration and reach every declarator, while
    /// `int a, b __attribute__((aligned(64)));` aligns only `b`. Sharing one
    /// slot over-aligned every declarator that followed an attributed one.
    pub(super) declarator_align: Option<u32>,
    /// The GCC asm label seen in the declaration being parsed, awaiting the
    /// declarator it renames. Accumulated like `pending.spec.fn_attrs` because
    /// `__asm__("...")` can appear before or after an `__attribute__` --
    /// glibc's `__REDIRECT_NTH` writes it before `__THROW`.
    pub(super) asm_label: Option<String>,
}

impl Parser<'_> {
    pub(super) fn take_pending_decl_attrs(&mut self) -> PendingDeclAttrs {
        std::mem::take(&mut self.pending)
    }

    pub(super) fn restore_pending_decl_attrs(&mut self, saved: PendingDeclAttrs) {
        self.pending = saved;
    }
}
