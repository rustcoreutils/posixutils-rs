//
// Copyright (c) 2025-2026 Jeff Garzik
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//
// Symbol table for c17 C17 compiler
// Scope-aware symbol management with C99 namespace support
//

use crate::arch::asm_constraints::PinnedGp;
use crate::diag::Position;
use crate::strings::StringId;
use crate::types::{StorageClass, TypeId};
use std::collections::HashMap;

const DEFAULT_SYMBOL_MAP_CAPACITY: usize = 16384;

// Symbol ID

/// Unique identifier for a symbol in the symbol table
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct SymbolId(pub u32);

// Namespace

/// C has multiple namespaces (C99 6.2.3)
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum Namespace {
    /// Ordinary identifiers: variables, functions, typedef names, enum constants
    Ordinary,
    /// Tags: struct, union, enum tags
    Tag,
}

// Linkage

/// The linkage of an identifier (C17 6.2.2): whether its declarations in
/// different scopes, or different translation units, name one entity.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Default)]
pub enum Linkage {
    /// Each declaration is its own entity: a block-scope object, a parameter,
    /// a typedef name, an enumerator, a tag.
    #[default]
    None,
    /// One entity within this translation unit: `static` at file scope.
    Internal,
    /// One entity across the program.
    External,
}

// Symbol Kind

/// What kind of entity this symbol represents
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum SymbolKind {
    /// A variable (local or global)
    Variable,
    /// A function
    Function,
    /// A function parameter
    Parameter,
    /// An enum constant
    EnumConstant,
    /// A struct/union/enum tag
    Tag,
    /// A typedef name
    Typedef,
}

// Symbol

/// A symbol in the symbol table
#[derive(Debug, Clone)]
pub struct Symbol {
    /// The symbol's name (interned StringId)
    pub name: StringId,

    /// What kind of symbol this is
    pub kind: SymbolKind,

    /// Which namespace this symbol belongs to
    pub namespace: Namespace,

    /// The type of this symbol (interned TypeId)
    pub typ: TypeId,

    /// Scope depth where this symbol was declared
    pub scope_depth: u32,

    /// Is this a definition (vs just a declaration)?
    pub defined: bool,

    /// Value for enum constants
    pub enum_value: Option<i128>,

    /// Explicit alignment from _Alignas specifier (C11 6.7.5)
    /// None means use natural alignment for the type
    pub explicit_align: Option<u32>,

    /// The symbol name to emit, from a GCC asm label:
    /// `extern int myfn(int) __asm__("realfn");`
    ///
    /// `name` stays the declared identifier, because that is what source
    /// refers to and what the symbol table is keyed on; this is what reaches
    /// the assembler. Held as a `String` rather than a `StringId` because the
    /// label is not an identifier -- it never needs to be looked up, and the
    /// parser's identifier table is read-only by the time declarations are
    /// parsed.
    ///
    /// glibc's `__REDIRECT` uses this throughout the `_FORTIFY_SOURCE`
    /// headers, so ignoring it makes those headers fail to link.
    pub asm_label: Option<String>,

    /// The register a GNU register variable names: `register long x
    /// asm("r10")`. Not an asm label -- the variable is still the
    /// declared one, not a symbol called `r10`.
    ///
    /// At block scope the variable keeps its storage, and the binding means
    /// one thing: as an inline-asm register operand, the variable is in this
    /// register (glibc's syscall wrappers rely on it). At file scope the
    /// variable has no storage at all and *is* the register (Linux's
    /// `current_stack_pointer`).
    pub hard_register: Option<PinnedGp>,

    /// Whether this symbol's declaration was given size *expressions*, whose
    /// values it recorded -- so that an expression rooted in the symbol has
    /// somewhere to read its variable extents from. The type says which
    /// levels are variable ([`crate::types::ArrayExtent::Variable`]); it
    /// cannot hold their values, since `int[n]` and `int[m]` are one type.
    pub array_is_variably_modified: bool,

    /// Whether *any* file-scope declaration of this name carried `extern`.
    ///
    /// C99 6.7.4p6 makes an `inline` definition an external definition only if
    /// some declaration says `extern`, and that declaration is allowed to come
    /// *after* the definition -- indeed the standard idiom puts it there, one
    /// translation unit repeating `extern int f(int);` to emit the body. So the
    /// question cannot be answered while the definition is being parsed.
    /// Recording it on the symbol defers it: by the time the linearizer runs,
    /// every declaration in the translation unit has been seen.
    pub has_extern_decl: bool,

    /// Whether any file-scope declaration of this name *omitted* `inline`.
    ///
    /// C99 6.7.4p6 makes a definition an inline definition only if **all** the
    /// file-scope declarations include `inline`, so a single bare declaration
    /// is enough to demand an external definition. libmpdec does exactly that
    /// -- `mpdecimal.h` declares `void mpd_set_positive(mpd_t *);` while
    /// `mpdecimal.c` defines it `inline __attribute__((always_inline))` -- and
    /// missing this left CPython's `_decimal` with an undefined symbol.
    pub has_non_inline_decl: bool,

    /// The linkage this declaration gave the identifier.
    pub linkage: Linkage,

    /// Whether this symbol was declared with `__attribute__((weak))`.
    pub is_weak: bool,

    /// Storage-class specifiers of this symbol's declaration (`extern`,
    /// `static`, `register`, `_Thread_local`, etc.).
    pub storage_class: StorageClass,

    /// The declaration a note about this symbol points back at.
    pub declared: DeclaredAt,
}

/// Where a name was declared, for the note that a later diagnostic about it
/// gives: "previous definition of 'x'" or "previous declaration of 'x'", as
/// gcc words it.
///
/// The default is no declaration in the source.
#[derive(Debug, Clone, Copy, Default, PartialEq, Eq)]
pub struct DeclaredAt {
    /// Where the declared name is written; line 0 for a name the compiler
    /// declared itself, which no note points at.
    pub pos: Position,
    /// Whether that declaration is a definition as gcc's notes call one: a
    /// function's with its body, an object's with an initializer, a
    /// parameter's or an enumerator's.
    pub definition: bool,
}

impl DeclaredAt {
    /// The declaration at `pos`, a definition or not.
    pub fn at(pos: Position, definition: bool) -> Self {
        DeclaredAt { pos, definition }
    }

    /// The declaration a note points at after `later` is made: a definition
    /// stays the one, and failing that the latest declaration is, as in gcc.
    pub fn followed_by(self, later: DeclaredAt) -> DeclaredAt {
        if self.definition && !later.definition {
            self
        } else {
            later
        }
    }
}

impl Symbol {
    pub fn variable(name: StringId, typ: TypeId, scope_depth: u32) -> Self {
        Self {
            name,
            kind: SymbolKind::Variable,
            namespace: Namespace::Ordinary,
            typ,
            scope_depth,
            defined: true,
            enum_value: None,
            explicit_align: None,
            asm_label: None,
            hard_register: None,
            array_is_variably_modified: false,
            has_extern_decl: false,
            has_non_inline_decl: false,
            linkage: Linkage::None,
            is_weak: false,
            storage_class: StorageClass::empty(),
            declared: DeclaredAt::default(),
        }
    }

    pub fn function(name: StringId, typ: TypeId, scope_depth: u32) -> Self {
        Self {
            name,
            kind: SymbolKind::Function,
            namespace: Namespace::Ordinary,
            typ,
            scope_depth,
            defined: false, // Functions are declarations until we see the body
            enum_value: None,
            explicit_align: None,
            asm_label: None,
            hard_register: None,
            array_is_variably_modified: false,
            has_extern_decl: false,
            has_non_inline_decl: false,
            linkage: Linkage::None,
            is_weak: false,
            storage_class: StorageClass::empty(),
            declared: DeclaredAt::default(),
        }
    }

    pub fn parameter(name: StringId, typ: TypeId, scope_depth: u32) -> Self {
        Self {
            name,
            kind: SymbolKind::Parameter,
            namespace: Namespace::Ordinary,
            typ,
            scope_depth,
            defined: true,
            enum_value: None,
            explicit_align: None,
            asm_label: None,
            hard_register: None,
            array_is_variably_modified: false,
            has_extern_decl: false,
            has_non_inline_decl: false,
            linkage: Linkage::None,
            is_weak: false,
            storage_class: StorageClass::empty(),
            declared: DeclaredAt::default(),
        }
    }

    /// Create a new enum constant symbol (requires int_id from TypeTable)
    pub fn enum_constant(name: StringId, value: i128, typ: TypeId, scope_depth: u32) -> Self {
        Self {
            name,
            kind: SymbolKind::EnumConstant,
            namespace: Namespace::Ordinary,
            typ,
            scope_depth,
            defined: true,
            enum_value: Some(value),
            explicit_align: None,
            asm_label: None,
            hard_register: None,
            array_is_variably_modified: false,
            has_extern_decl: false,
            has_non_inline_decl: false,
            linkage: Linkage::None,
            is_weak: false,
            storage_class: StorageClass::empty(),
            declared: DeclaredAt::default(),
        }
    }

    /// Create a new tag symbol (struct/union/enum tag)
    pub fn tag(name: StringId, typ: TypeId, scope_depth: u32) -> Self {
        Self {
            name,
            kind: SymbolKind::Tag,
            namespace: Namespace::Tag,
            typ,
            scope_depth,
            defined: true,
            enum_value: None,
            explicit_align: None,
            asm_label: None,
            hard_register: None,
            array_is_variably_modified: false,
            has_extern_decl: false,
            has_non_inline_decl: false,
            linkage: Linkage::None,
            is_weak: false,
            storage_class: StorageClass::empty(),
            declared: DeclaredAt::default(),
        }
    }

    pub fn typedef(name: StringId, typ: TypeId, scope_depth: u32) -> Self {
        Self {
            name,
            kind: SymbolKind::Typedef,
            namespace: Namespace::Ordinary,
            typ,
            scope_depth,
            defined: true,
            enum_value: None,
            explicit_align: None,
            asm_label: None,
            hard_register: None,
            array_is_variably_modified: false,
            has_extern_decl: false,
            has_non_inline_decl: false,
            linkage: Linkage::None,
            is_weak: false,
            storage_class: StorageClass::empty(),
            declared: DeclaredAt::default(),
        }
    }

    /// Record where the symbol was declared; see [`Symbol::declared`].
    pub fn declared_at(mut self, declared: DeclaredAt) -> Self {
        self.declared = declared;
        self
    }

    /// Record the linkage the declaration gave the identifier.
    pub fn with_linkage(mut self, linkage: Linkage) -> Self {
        self.linkage = linkage;
        self
    }

    pub fn with_storage_class(mut self, storage_class: StorageClass) -> Self {
        self.storage_class = storage_class;
        self
    }

    /// Set explicit alignment from _Alignas specifier (C11 6.7.5)
    pub fn with_align(mut self, align: Option<u32>) -> Self {
        self.explicit_align = align;
        self
    }

    /// Record that this array was declared with size expressions, which is
    /// what separates a variably modified array from an incomplete one --
    /// see [`Symbol::array_is_variably_modified`].
    pub fn with_variably_modified_array(mut self, yes: bool) -> Self {
        self.array_is_variably_modified = yes;
        self
    }

    pub fn is_enum_constant(&self) -> bool {
        self.kind == SymbolKind::EnumConstant
    }

    /// The register a file-scope register variable *is*, if this is one: it
    /// has no storage, and a read or write of it is a read or write of the
    /// register.
    pub fn global_register(&self) -> Option<PinnedGp> {
        self.hard_register.filter(|_| self.scope_depth == 0)
    }

    pub fn is_typedef(&self) -> bool {
        self.kind == SymbolKind::Typedef
    }
}

// Scope

/// A scope in the symbol table
#[derive(Debug)]
struct Scope {
    /// Symbol IDs declared in this scope
    symbols: Vec<SymbolId>,
    /// Parent scope (None for global scope)
    parent: Option<u32>,
}

impl Scope {
    fn new(parent: Option<u32>) -> Self {
        Self {
            symbols: Vec::new(),
            parent,
        }
    }
}

// Symbol Table

/// Scope-aware symbol table
///
/// Implements C's scoping rules:
/// - File scope (global)
/// - Function scope (for labels)
/// - Block scope (compound statements)
/// - Function prototype scope (parameters in declarations)
pub struct SymbolTable {
    /// All symbols (indexed by SymbolId)
    symbols: Vec<Symbol>,

    /// All scopes (indexed by scope id)
    scopes: Vec<Scope>,

    /// Current scope id
    current_scope: u32,

    /// Current scope depth
    scope_depth: u32,

    /// Fast lookup: name -> list of symbol IDs with that name
    /// (most recent first, for shadowing)
    name_map: HashMap<(StringId, Namespace), Vec<SymbolId>>,
}

impl SymbolTable {
    /// Create a new symbol table with global scope
    pub fn new() -> Self {
        let mut table = Self {
            symbols: Vec::new(),
            scopes: Vec::new(),
            current_scope: 0,
            scope_depth: 0,
            name_map: HashMap::with_capacity(DEFAULT_SYMBOL_MAP_CAPACITY),
        };
        // Create the global scope
        table.scopes.push(Scope::new(None));
        table
    }

    pub fn enter_scope(&mut self) {
        let new_scope_id = self.scopes.len() as u32;
        self.scopes.push(Scope::new(Some(self.current_scope)));
        self.current_scope = new_scope_id;
        self.scope_depth += 1;
    }

    pub fn leave_scope(&mut self) {
        if let Some(parent) = self.scopes[self.current_scope as usize].parent {
            // Remove symbols from name_map that were in this scope
            let scope = &self.scopes[self.current_scope as usize];
            for &sym_id in &scope.symbols {
                let sym = &self.symbols[sym_id.0 as usize];
                let key = (sym.name, sym.namespace);
                if let Some(ids) = self.name_map.get_mut(&key) {
                    // Remove this symbol from the list
                    ids.retain(|&id| id != sym_id);
                    if ids.is_empty() {
                        self.name_map.remove(&key);
                    }
                }
            }
            self.current_scope = parent;
            self.scope_depth -= 1;
        }
    }

    /// The symbols declared in the current scope so far, oldest first.
    pub fn current_scope_symbols(&self) -> &[SymbolId] {
        &self.scopes[self.current_scope as usize].symbols
    }

    /// Get the current scope depth
    pub fn depth(&self) -> u32 {
        self.scope_depth
    }

    /// Re-declare an existing symbol in the current scope, updating its type.
    ///
    /// A function's parameters are parsed in a temporary scope so that a later
    /// parameter's size expression can name an earlier one (C17 6.9.1p10).
    /// Those expressions are kept and evaluated on entry to the function, so
    /// the function scope has to bind the *same* symbols rather than fresh
    /// ones -- otherwise `int a[n][m]` records an extent read from a slot the
    /// body never writes, and every row stride derived from it is wrong.
    pub fn redeclare(&mut self, id: SymbolId, typ: TypeId) -> SymbolId {
        let depth = self.scope_depth;
        let sym = &mut self.symbols[id.0 as usize];
        sym.scope_depth = depth;
        sym.typ = typ;
        let key = (sym.name, sym.namespace);

        self.scopes[self.current_scope as usize].symbols.push(id);
        // At the front, exactly as `declare` does: `lookup` takes the first
        // entry, so the front is the innermost binding. Appending instead
        // leaves a parameter behind any outer symbol of the same name, and a
        // parameter that fails to shadow a file-scope typedef turns `(name)`
        // into a parenthesized type name.
        self.name_map.entry(key).or_default().insert(0, id);
        id
    }

    /// Declare a symbol in the current scope
    ///
    /// Returns the SymbolId on success, or an error if redefinition
    pub fn declare(&mut self, mut sym: Symbol) -> Result<SymbolId, SymbolError> {
        // Set scope depth
        sym.scope_depth = self.scope_depth;

        // Check for redefinition in the same scope
        let key = (sym.name, sym.namespace);
        if let Some(ids) = self.name_map.get(&key) {
            for &id in ids {
                let existing = &self.symbols[id.0 as usize];
                if existing.scope_depth == self.scope_depth {
                    // Same scope - check for redefinition
                    if existing.defined && sym.defined {
                        return Err(SymbolError::Redefinition(sym.name));
                    }
                }
            }
        }

        // Add the symbol
        let id = SymbolId(self.symbols.len() as u32);
        self.symbols.push(sym.clone());

        // Add to current scope
        self.scopes[self.current_scope as usize].symbols.push(id);

        // Add to name map (at front for shadowing)
        self.name_map.entry(key).or_default().insert(0, id);

        Ok(id)
    }

    /// Look up a symbol by name in the given namespace
    ///
    /// Searches from innermost scope outward
    pub fn lookup(&self, name: StringId, ns: Namespace) -> Option<&Symbol> {
        let key = (name, ns);
        self.name_map
            .get(&key)
            .and_then(|ids| ids.first().map(|id| &self.symbols[id.0 as usize]))
    }

    /// Look up a symbol by name and namespace, returning its ID
    ///
    /// Useful when you need to store the symbol reference in the AST
    pub fn lookup_id(&self, name: StringId, ns: Namespace) -> Option<SymbolId> {
        let key = (name, ns);
        self.name_map.get(&key).and_then(|ids| ids.first().copied())
    }

    pub fn get(&self, id: SymbolId) -> &Symbol {
        &self.symbols[id.0 as usize]
    }

    /// All symbols interned in this table (used by the linearizer to collect
    /// `__asm__("label")` verbatim symbol names).
    pub fn all_symbols(&self) -> &[Symbol] {
        &self.symbols
    }

    pub fn get_mut(&mut self, id: SymbolId) -> &mut Symbol {
        &mut self.symbols[id.0 as usize]
    }

    /// Look up a tag (struct/union/enum) by name
    pub fn lookup_tag(&self, name: StringId) -> Option<&Symbol> {
        self.lookup(name, Namespace::Tag)
    }

    /// The tag of this name declared in the current scope -- the one a
    /// definition here completes (C17 6.7.2.3p5). A tag visible only from an
    /// enclosing scope is not: a definition in an inner scope declares a new
    /// type that hides it, and must not complete the outer one.
    pub fn lookup_tag_in_current_scope(&self, name: StringId) -> Option<&Symbol> {
        self.lookup_tag(name)
            .filter(|sym| sym.scope_depth == self.depth())
    }

    /// Look up a typedef by name, returning its symbol as well as its type.
    ///
    /// A variably modified typedef's array extents cannot live in the
    /// `TypeId` -- `int[n]` and `int[m]` intern to one type --
    /// so they hang off the *symbol*, and resolving one needs its identity
    /// rather than only its type. See C17 6.7.7p3.
    pub fn lookup_typedef_symbol(&self, name: StringId) -> Option<(SymbolId, TypeId)> {
        let id = self.lookup_id(name, Namespace::Ordinary)?;
        let sym = self.get(id);
        if sym.is_typedef() {
            Some((id, sym.typ))
        } else {
            None
        }
    }

    /// Look up a typedef by name
    /// Returns the aliased TypeId if found
    pub fn lookup_typedef(&self, name: StringId) -> Option<TypeId> {
        self.lookup(name, Namespace::Ordinary).and_then(|s| {
            if s.is_typedef() {
                Some(s.typ) // TypeId is Copy
            } else {
                None
            }
        })
    }

    pub fn lookup_enum_constant(&self, name: StringId) -> Option<&Symbol> {
        self.lookup(name, Namespace::Ordinary)
            .filter(|s| s.is_enum_constant())
    }

    #[allow(clippy::len_without_is_empty)]
    pub fn len(&self) -> usize {
        self.symbols.len()
    }
}

impl Default for SymbolTable {
    fn default() -> Self {
        Self::new()
    }
}

// Errors

/// Symbol table errors
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum SymbolError {
    /// Attempted to redefine an existing symbol
    Redefinition(StringId),
}

impl std::fmt::Display for SymbolError {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            SymbolError::Redefinition(name) => write!(f, "redefinition of '{}'", name),
        }
    }
}

impl std::error::Error for SymbolError {}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::strings::StringTable;
    use crate::target::Target;
    use crate::types::{Type, TypeKind, TypeTable};

    #[test]
    fn test_declare_and_lookup() {
        let mut strings = StringTable::new();
        let types = TypeTable::new(&Target::host());
        let mut table = SymbolTable::new();

        let x_id = strings.intern("x");

        // Declare a variable
        let sym = Symbol::variable(x_id, types.int_id, 0);
        let _id = table.declare(sym).unwrap();

        // Look it up
        let found = table.lookup(x_id, Namespace::Ordinary).unwrap();
        assert_eq!(found.name, x_id);
        assert_eq!(found.kind, SymbolKind::Variable);
    }

    #[test]
    fn test_scopes() {
        let mut strings = StringTable::new();
        let types = TypeTable::new(&Target::host());
        let mut table = SymbolTable::new();

        let x_id = strings.intern("x");
        let y_id = strings.intern("y");

        // Declare x in global scope
        let sym1 = Symbol::variable(x_id, types.int_id, 0);
        table.declare(sym1).unwrap();

        // Enter a new scope
        table.enter_scope();

        // Declare y in inner scope
        let sym2 = Symbol::variable(y_id, types.char_id, 0);
        table.declare(sym2).unwrap();

        // Both should be visible
        assert!(table.lookup(x_id, Namespace::Ordinary).is_some());
        assert!(table.lookup(y_id, Namespace::Ordinary).is_some());

        // Leave scope
        table.leave_scope();

        // x should still be visible, y should not
        assert!(table.lookup(x_id, Namespace::Ordinary).is_some());
        assert!(table.lookup(y_id, Namespace::Ordinary).is_none());
    }

    #[test]
    fn test_shadowing() {
        let mut strings = StringTable::new();
        let types = TypeTable::new(&Target::host());
        let mut table = SymbolTable::new();

        let x_id = strings.intern("x");

        // Declare x as int in global scope
        let sym1 = Symbol::variable(x_id, types.int_id, 0);
        table.declare(sym1).unwrap();

        // Enter a new scope
        table.enter_scope();

        // Shadow x with char
        let sym2 = Symbol::variable(x_id, types.char_id, 0);
        table.declare(sym2).unwrap();

        // Should find the inner x (char)
        let found = table.lookup(x_id, Namespace::Ordinary).unwrap();
        assert_eq!(types.kind(found.typ), TypeKind::Char);

        // Leave scope
        table.leave_scope();

        // Should find the outer x (int)
        let found = table.lookup(x_id, Namespace::Ordinary).unwrap();
        assert_eq!(types.kind(found.typ), TypeKind::Int);
    }

    #[test]
    fn test_redefinition_error() {
        let mut strings = StringTable::new();
        let types = TypeTable::new(&Target::host());
        let mut table = SymbolTable::new();

        let x_id = strings.intern("x");

        // Declare x
        let sym1 = Symbol::variable(x_id, types.int_id, 0);
        table.declare(sym1).unwrap();

        // Try to redeclare x in the same scope
        let sym2 = Symbol::variable(x_id, types.char_id, 0);
        let result = table.declare(sym2);

        assert!(matches!(result, Err(SymbolError::Redefinition(_))));
    }

    #[test]
    fn test_scope_depth() {
        let mut table = SymbolTable::new();

        assert_eq!(table.depth(), 0);

        table.enter_scope();
        assert_eq!(table.depth(), 1);

        table.enter_scope();
        assert_eq!(table.depth(), 2);

        table.leave_scope();
        assert_eq!(table.depth(), 1);

        table.leave_scope();
        assert_eq!(table.depth(), 0);
    }

    #[test]
    fn test_function_symbol() {
        let mut strings = StringTable::new();
        let mut types = TypeTable::new(&Target::host());
        let mut table = SymbolTable::new();

        let foo_id = strings.intern("foo");

        // Declare a function
        let func_type = types.intern(Type::function(
            types.int_id,
            vec![types.int_id],
            false,
            false,
        ));
        let func = Symbol::function(foo_id, func_type, 0);
        table.declare(func).unwrap();

        let found = table.lookup(foo_id, Namespace::Ordinary).unwrap();
        assert_eq!(found.kind, SymbolKind::Function);
        assert!(!found.defined); // Not yet defined
    }
}
