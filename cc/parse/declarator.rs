//
// Copyright (c) 2025-2026 Jeff Garzik
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//
// Declarators and parameter lists (C17 6.7.6)
//

use super::ast::Expr;
use super::declaration::SpecContext;
use super::parser::{
    DeclaratorContext, ParamList, ParseError, ParseResult, ParsedDeclarator, Parser, RawParam,
};
use crate::diag;
use crate::strings::StringId;
use crate::symbol::{DeclaredAt, Namespace, Symbol};
use crate::token::lexer::{Position, SpecialToken, TokenType};
use crate::types::{ArrayExtent, Type, TypeId, TypeKind, TypeModifiers};
use gettextrs::gettext;

const DEFAULT_PARAM_CAPACITY: usize = 8;

/// The signature a function declarator's `( ... )` suffix contributes.
enum FuncSignature {
    Prototype {
        param_types: Vec<TypeId>,
        variadic: bool,
    },
    Unprototyped,
}

impl FuncSignature {
    fn from_param_list(list: &ParamList) -> Self {
        match list {
            ParamList::Prototype {
                params, variadic, ..
            } => Self::Prototype {
                param_types: params.iter().map(|p| p.typ).collect(),
                variadic: *variadic,
            },
            ParamList::Identifiers(_) | ParamList::Unspecified => Self::Unprototyped,
        }
    }

    /// The function type this signature makes of a return type.
    fn into_type(self, return_type: TypeId) -> Type {
        match self {
            Self::Prototype {
                param_types,
                variadic,
            } => Type::function(return_type, param_types, variadic, false),
            Self::Unprototyped => Type::function_no_prototype(return_type, false),
        }
    }
}

/// Why a type cannot be an array's element type (C17 6.7.6.2p1), as gcc
/// words it.
enum ElementDefect {
    /// An incomplete object type.
    Incomplete,
    /// `void` or a function type: "array of voids", "array of functions".
    Of(&'static str),
}

/// The identifier a declarator declares and where it is written, which is
/// how gcc names and places a diagnostic about the declared type.
#[derive(Clone, Copy)]
struct DeclSite {
    name: StringId,
    name_pos: Position,
}

impl Parser<'_> {
    /// Consume the type-qualifier run after a `*` in a declarator.
    ///
    /// C17 6.7.6.1 lets any type qualifier appear there, `_Atomic` included:
    /// `int *_Atomic p;` declares an atomic pointer to int. One implementation
    /// for every declarator path, so file scope and block scope agree; missing
    /// `_Atomic` here lets it fall through to the name position and be taken
    /// as the identifier.
    pub(super) fn parse_pointer_qualifiers(&mut self) -> TypeModifiers {
        let mut modifiers = TypeModifiers::empty();
        while let Some(name_id) = self.current_ident() {
            // Every spelling of the three CV qualifiers, and the target's
            // address spaces, from the one shared answer.
            if let Some(m) = super::type_qualifier_modifier(name_id, self.types.target().arch) {
                modifiers |= m;
                self.advance();
                continue;
            }
            match name_id {
                crate::kw::ATOMIC => modifiers |= TypeModifiers::ATOMIC,
                _ if super::is_nullability_qualifier(name_id) => {}
                // An attribute may sit between two `*`s -- `int *
                // __attribute__((aligned(16))) *p;` -- where it qualifies the
                // pointer being declared. Breaking out here left it for the
                // declarator, which at file scope was a parse error and at
                // block scope was worse: `expect_declarator_name` does not
                // treat `__attribute__` as reserved, so it became the
                // declared object's *name*.
                _ if self.is_attribute_keyword() => {
                    self.skip_extensions();
                    continue;
                }
                _ => break,
            }
            self.advance();
        }
        modifiers
    }

    /// Whether the `(` just consumed groups a declarator, looking past any
    /// attribute lists at its start without consuming them.
    ///
    /// Those attributes are what decides nothing: `(__attribute__((x)) *p)`
    /// groups a pointer declarator, while `(__attribute__((mode(SI))) int f)`
    /// opens a parameter list whose first parameter carries them, and only
    /// the token after them tells the two apart.
    fn is_grouped_declarator_after_attributes(&mut self) -> bool {
        let start = self.pos;
        while self.is_attribute_keyword() {
            self.advance();
            let mut depth = 0usize;
            loop {
                if self.is_special(b'(') {
                    depth += 1;
                } else if self.is_special(b')') {
                    depth = depth.saturating_sub(1);
                } else if self.peek() == TokenType::StreamEnd {
                    break;
                }
                self.advance();
                if depth == 0 {
                    break;
                }
            }
        }
        let grouped = self.is_grouped_declarator();
        self.pos = start;
        grouped
    }

    /// Parse a declarator (name and type modifiers)
    ///
    /// C declarators are parsed "inside-out". For example, `int (*p)[3]`:
    /// - `int` is the base type
    /// - `(*p)` means p is a pointer
    /// - `[3]` after the parens means "to array of 3"
    ///   So p is "pointer to array of 3 ints"
    ///
    /// The one declarator parser: every declaration, member, parameter and
    /// type-name reaches its declarator through here, and `ctx` says which it
    /// is. The function parameters it returns include names, for a function
    /// definition to bind.
    pub(crate) fn parse_declarator(
        &mut self,
        base_type_id: TypeId,
        ctx: DeclaratorContext,
    ) -> ParseResult<ParsedDeclarator> {
        self.parse_declarator_level(base_type_id, ctx, false)
    }

    /// One level of [`Self::parse_declarator`]. A grouped declarator's inner
    /// level is parsed over a `void` placeholder (`placeholder`) that the
    /// outer level substitutes once its own suffix is known, so an array
    /// directly over the placeholder has its element checked there.
    fn parse_declarator_level(
        &mut self,
        base_type_id: TypeId,
        ctx: DeclaratorContext,
        placeholder: bool,
    ) -> ParseResult<ParsedDeclarator> {
        let start = self.current_pos();
        // Collect pointer modifiers (they bind tighter than array/function)
        let mut pointer_modifiers: Vec<TypeModifiers> = Vec::new();
        while self.is_special(b'*') {
            self.advance();
            let mut ptr_modifiers = TypeModifiers::empty();

            ptr_modifiers |= self.parse_pointer_qualifiers();
            pointer_modifiers.push(ptr_modifiers);
        }

        // Check for parenthesized declarator: int (*p)[3]
        // The paren comes AFTER pointers, e.g. int *(*p)[3] = pointer to (pointer to array of 3 ints)
        let mut name_pos = self.current_pos();
        let mut group_attributed = false;
        // The function-type attributes written inside a group, which are
        // the type's the group is derived over -- see below.
        let mut group_fn_type = super::attribute::FnTypeAttrs::default();
        let (name, inner) = if self.is_special(b'(') {
            // Check if this looks like a function parameter list or a grouped declarator
            // A grouped declarator will have * or identifier immediately after (
            let saved_pos = self.pos;
            self.advance(); // consume '('

            if self.is_grouped_declarator_after_attributes() {
                // An attribute opening the group -- `long (__attribute__
                // ((ms_abi)) *fp)(long)`, the spelling every Windows
                // calling-convention macro expands to -- belongs to this
                // declaration.
                let group_start = self.pos;
                let outer_fn_type = std::mem::take(&mut self.pending_fn_type);
                self.skip_extensions();
                group_attributed = self.pos != group_start;
                // For int (*p)[3]: we're now at *p), base_type is int
                let group_pos = self.current_pos();
                let inner = self.with_nesting_guard(group_pos, |p| {
                    p.parse_declarator_level(p.types.void_id, ctx, true)
                });
                group_fn_type = std::mem::replace(&mut self.pending_fn_type, outer_fn_type);
                let inner = inner?;
                self.expect_special(b')')?;
                name_pos = inner.name_pos;
                (inner.name, Some(inner))
            } else {
                // The `(` opens a parameter list, so this declarator is
                // abstract: `int (size_t)` names a function type, and there is
                // no identifier to find. Rewind to the `(` and let the
                // function-suffix loop below consume the parameter list.
                self.pos = saved_pos;
                if ctx.requires_name() {
                    // A declaration has to declare something: `int (void);`
                    // is the abstract form where only a declarator may go.
                    (self.expect_declarator_name()?, None)
                } else {
                    (StringId::EMPTY, None)
                }
            }
        } else if self.peek() == TokenType::Ident || ctx.requires_name() {
            (self.expect_declarator_name()?, None)
        } else {
            // An abstract declarator has no identifier by construction
            // (C17 6.7.7): `void (*)(int)`, or a parameter written as a bare
            // type. Whether that is allowed is the caller's question, not a
            // guess from the next token: any token may follow, and
            // `_Generic(1, int: 11)` ends its type-name at a `:`.
            (StringId::EMPTY, None)
        };

        // The inner declarator is the outer level, so its extents come first:
        // `int (*p[n])` is an array of `n` pointers. Dropping them left that
        // array incomplete.
        let mut vla_pos = inner.as_ref().and_then(|i| i.vla_pos);
        let mut vla_exprs: Vec<Expr> = inner.as_ref().map(|i| i.vla.clone()).unwrap_or_default();

        // Only the parameter's own array type, the first `[]` written after a
        // plain name, may carry `static` or qualifiers: `int (*p)[static 3]`
        // and `int a[3][const 4]` qualify something that is not adjusted to a
        // pointer. A name in parentheses, `int (a)[static 3]`, is still a
        // plain name; one grouped with an attribute is not, to gcc.
        let plain_inner = inner.as_ref().is_none_or(|i| i.plain_name) && !group_attributed;

        // Handle array declarators - collect all dimensions first
        let mut dimensions: Vec<(ArrayExtent, Position)> = Vec::new();
        let mut param_array_quals = inner
            .as_ref()
            .map_or(TypeModifiers::empty(), |i| i.param_array_quals);
        while self.is_special(b'[') {
            let dim_pos = self.current_pos();
            self.advance();
            let outermost = dimensions.is_empty() && plain_inner;
            let (extent, quals) = self.parse_array_extent(
                name,
                dim_pos,
                ctx,
                outermost,
                &mut vla_exprs,
                &mut vla_pos,
            )?;
            if outermost && ctx.is_parameter() {
                param_array_quals |= quals;
            }
            self.expect_special(b']')?;
            dimensions.push((extent, dim_pos));
        }

        // Handle function declarators: void (*fp)(int, char)
        // This parses the parameter list after a grouped declarator
        // We keep both the TypeIds (for building the type) and raw params (for function defs)
        let (func_params, full_func_params): (Option<FuncSignature>, Option<ParamList>) =
            if self.is_special(b'(') {
                self.advance();
                let list = self.parse_parameter_list()?;
                self.expect_special(b')')?;
                if ctx != DeclaratorContext::Declaration {
                    self.reject_identifier_list(Some(&list));
                }
                let sig = FuncSignature::from_param_list(&list);
                (Some(sig), Some(list))
            } else {
                (None, None)
            };

        let plain_name = plain_inner
            && pointer_modifiers.is_empty()
            && dimensions.is_empty()
            && func_params.is_none();

        // Build the type from the base type
        let mut result_type_id = base_type_id;

        // Apply pointer modifiers to base type first
        // Note: Forward iteration is correct - qualifiers after each * apply to that pointer level
        for modifiers in pointer_modifiers.into_iter() {
            let ptr_type = Type {
                kind: TypeKind::Pointer,
                modifiers,
                base: Some(result_type_id),
                ..Default::default()
            };
            result_type_id = self.types.intern(ptr_type);
        }

        // Outer pointers (before any parens) apply to the base type first.
        // A suffix then reads left to right from the identifier, so
        // `a[2](void)` is an array of functions: the function suffix after
        // the extents forms the element type they are derived over.
        //
        // For struct node *(*fp)(int): Pointer(struct node)
        //   -> Function(Pointer(struct node), [int])
        if let Some(sig) = func_params {
            let func_type = sig.into_type(result_type_id);
            result_type_id = self.types.intern(func_type);
        }
        // An abstract declarator is placed at its start, as gcc places it.
        if name == StringId::EMPTY {
            name_pos = start;
        }
        let site = DeclSite { name, name_pos };
        let over_placeholder = placeholder && result_type_id == base_type_id;
        result_type_id =
            self.derive_suffix_arrays(result_type_id, dimensions, site, over_placeholder)?;

        if let Some(inner) = &inner {
            // A function-type attribute written inside the group belongs to
            // the type the group's declarator is derived over, as in gcc:
            // `long (__attribute__((ms_abi)) *getfp(long))(long, long)`
            // returns a pointer to an `ms_abi` function and is not one
            // itself. Over a placeholder -- a group inside a group -- that
            // type is the enclosing level's to supply, so they go up to it.
            if placeholder && result_type_id == base_type_id {
                self.pending_fn_type.absorb(group_fn_type);
            } else {
                result_type_id = self.apply_fn_type_attrs(group_fn_type, result_type_id);
            }
            // Grouped declarator: int (*p)[3] or void (*fp)(int) or int *(*q)[3].
            // Substitute the result type into the inner declarator: for
            // `int (*p)[3]`, Pointer(Void) and Array(3, int) compose into
            // Pointer(Array(3, int)).
            if self.array_over_placeholder(inner.typ) {
                self.check_array_element(result_type_id, site);
            }
            result_type_id = self.substitute_base_type(inner.typ, result_type_id);
        }

        // The inner declarator's parameters win when it has them, as in
        // `int (*get_op(int which))(int)`; otherwise the outer suffix's do.
        let params = match inner {
            Some(ParsedDeclarator {
                params: Some(params),
                ..
            }) => {
                // The outer suffix belongs to the return type, not to the
                // declarator being defined, so an identifier list there is
                // never part of a function definition (C17 6.7.6.3p3).
                self.reject_identifier_list(full_func_params.as_ref());
                Some(params)
            }
            _ => full_func_params,
        };

        Ok(ParsedDeclarator {
            name,
            pos: start,
            name_pos,
            typ: self.carry_storage_class(base_type_id, result_type_id),
            vla: vla_exprs,
            vla_pos,
            params,
            plain_name,
            param_array_quals,
        })
    }

    /// The extent inside one `[ ]` of an array declarator, after the `[`.
    ///
    /// A run-time extent's expression is appended to `vla`. Also returns any
    /// type qualifiers written inside the brackets so a parameter's outermost
    /// array transfers them to its adjusted pointer type (C17 6.7.6.3p7).
    fn parse_array_extent(
        &mut self,
        name: StringId,
        dim_pos: Position,
        ctx: DeclaratorContext,
        outermost: bool,
        vla: &mut Vec<Expr>,
        vla_pos: &mut Option<Position>,
    ) -> ParseResult<(ArrayExtent, TypeModifiers)> {
        // C17 6.7.6.2p1: the optional type qualifiers and `static` belong to
        // the declaration of a function parameter -- `_Atomic` among them.
        let mut qualified = false;
        let mut saw_static = false;
        let mut array_quals = TypeModifiers::empty();
        while let Some(name_id) = self.current_ident() {
            match name_id {
                crate::kw::STATIC => {
                    if saw_static {
                        diag::error(
                            self.current_pos(),
                            &gettext("duplicate 'static' in array declarator"),
                        );
                    }
                    saw_static = true;
                }
                crate::kw::ATOMIC => array_quals |= TypeModifiers::ATOMIC,
                _ => {
                    if let Some(m) =
                        super::type_qualifier_modifier(name_id, self.types.target().arch)
                    {
                        array_quals |= m;
                    } else {
                        break;
                    }
                }
            }
            qualified = true;
            self.advance();
        }
        if qualified && !(ctx.is_parameter() && outermost) {
            diag::error(
                dim_pos,
                "static or type qualifiers in non-parameter array declarator",
            );
        }

        if self.is_special(b']') {
            if saw_static {
                diag::error(
                    self.current_pos(),
                    &gettext("expected expression before ']' token after 'static'"),
                );
            }
            return Ok((ArrayExtent::Unknown, array_quals));
        }
        // `[*]`: a variable length array of unspecified size, which only a
        // prototype can declare (C17 6.7.6.2p4). `[*p]` is an expression.
        if self.is_special(b'*') && self.next_token_is_special(b']') {
            self.advance();
            if !ctx.is_prototype_scope() {
                diag::error(
                    dim_pos,
                    "'[*]' not allowed in other than function prototype scope",
                );
            } else {
                // Allowed only if no body follows this list, which is not
                // known yet.
                self.star_in_params.get_or_insert(dim_pos);
            }
            return Ok((ArrayExtent::Variable, array_quals));
        }

        // Parse constant expression for array size (C99 6.7.5.2)
        let size_pos = self.current_pos();
        let expr = self.parse_assignment_expr()?;
        match self.eval_array_bound(&expr) {
            Some(n) if n >= 0 => {
                // Reject extents that cannot fit in `u64` (prevents silent
                // truncation such as `(__int128)1 << 64 | 3`); values that fit
                // in `u64` past `PTRDIFF_MAX` are diagnosed with exact byte
                // limits in `derive_array_type`.
                let Ok(extent) = u64::try_from(n) else {
                    return Err(ParseError::new(
                        if name == StringId::EMPTY {
                            "size of unnamed array is too large".to_string()
                        } else {
                            format!("size of array '{}' is too large", self.idents.get(name))
                        },
                        size_pos,
                    ));
                };
                Ok((
                    ArrayExtent::Known(crate::units::ElemCount::new(extent)),
                    array_quals,
                ))
            }
            // C17 6.7.6.2p1: the size shall be greater than zero. Zero itself
            // is a GNU extension gcc accepts, so only a negative size is
            // refused here.
            Some(_) => {
                // gcc distinguishes the two, and the abstract case is the one
                // a type-name reaches: `sizeof(char[-1])` says "unnamed",
                // `char a[-1];` names `a`.
                Err(ParseError::new(
                    if name == StringId::EMPTY {
                        "size of unnamed array is negative".to_string()
                    } else {
                        format!("size of array '{}' is negative", self.idents.get(name))
                    },
                    size_pos,
                ))
            }
            None => {
                // Non-constant (VLA) - save expression for VLA handling
                self.check_array_size_type(&expr, size_pos)?;
                vla.push(expr);
                vla_pos.get_or_insert(size_pos);
                Ok((ArrayExtent::Variable, array_quals))
            }
        }
    }

    /// Derive a declarator's array suffix over `elem`, the innermost extent
    /// first, checking each level's element as it is formed. `over_placeholder`
    /// says `elem` is a grouped inner level's placeholder, whose real type --
    /// and so its check -- is the outer level's.
    fn derive_suffix_arrays(
        &mut self,
        elem: TypeId,
        dimensions: Vec<(ArrayExtent, Position)>,
        site: DeclSite,
        over_placeholder: bool,
    ) -> ParseResult<TypeId> {
        let mut typ = elem;
        for (i, (extent, pos)) in dimensions.into_iter().rev().enumerate() {
            if i > 0 || !over_placeholder {
                self.check_array_element(typ, site);
            }
            typ = self.derive_array_type(typ, extent, pos)?;
        }
        Ok(typ)
    }

    /// Whether a grouped inner declarator's type puts an array directly over
    /// its placeholder, as `(a[2])` does and `(*a[2])` does not.
    fn array_over_placeholder(&self, inner: TypeId) -> bool {
        let mut cur = inner;
        let mut over_array = false;
        while let TypeKind::Pointer | TypeKind::Array | TypeKind::Function = self.types.kind(cur) {
            over_array = self.types.kind(cur) == TypeKind::Array;
            match self.types.base_type(cur) {
                Some(base) => cur = base,
                None => break,
            }
        }
        over_array
    }

    /// C17 6.7.6.2p1 (constraint): an array's element type shall be neither
    /// incomplete nor a function type. The element's size is the array's
    /// stride, so this holds wherever an array type is formed -- an `extern`
    /// declaration, a typedef, a parameter that adjusts to a pointer, a
    /// pointer to the array, a type-name -- and gcc does not wait for a tag
    /// completed further down. An element that is itself an array of unknown
    /// size is incomplete; one of variable length is not. Reported, not
    /// fatal: the type is still formed, so the declaration binds and nothing
    /// cascades. An abstract declarator's `site` is its start, where gcc
    /// points too.
    fn check_array_element(&self, elem: TypeId, site: DeclSite) {
        if let Some(defect) = self.array_element_defect(elem) {
            if self.report_sve_use(elem, super::target_types::SveUse::Element, site.name_pos) {
                return;
            }
            let msg = match defect {
                ElementDefect::Incomplete => format!(
                    "array type has incomplete element type '{}'",
                    self.types.format_type(elem, Some(self.idents))
                ),
                ElementDefect::Of(what) if site.name == StringId::EMPTY => {
                    format!("declaration of type name as array of {what}")
                }
                ElementDefect::Of(what) => format!(
                    "declaration of '{}' as array of {what}",
                    self.idents.get(site.name)
                ),
            };
            diag::error(site.name_pos, &msg);
            return;
        }
        // An array's stride is the element's size, so an over-aligned element
        // whose alignment exceeds its non-zero size cannot be properly aligned
        // at consecutive indices (matches GCC).
        let elem_size = self.types.byte_size(elem).get();
        let elem_align = self.types.align(elem).bytes();
        if elem_size > 0 && elem_align > elem_size {
            diag::error(
                site.name_pos,
                &gettext("alignment of array elements is greater than element size"),
            );
        }
    }

    /// What, if anything, keeps `elem` from being an array's element type.
    fn array_element_defect(&self, elem: TypeId) -> Option<ElementDefect> {
        match self.types.kind(elem) {
            TypeKind::Void => Some(ElementDefect::Of("voids")),
            TypeKind::Function => Some(ElementDefect::Of("functions")),
            _ => self
                .type_name_is_incomplete(elem)
                .then_some(ElementDefect::Incomplete),
        }
    }

    /// Carry the specifiers' storage class onto a type derived from them.
    ///
    /// Storage class is not part of a type, but the declaration binders read
    /// it off the declarator's type -- `extern int *p` needs `EXTERN` on the
    /// pointer, `typedef int a[3]` `TYPEDEF` on the array. A function type
    /// stays bare, and so does its return type: a function definition's
    /// storage class is its `FunctionDef::storage_class`, since a struct
    /// return type -- the tag's one shared type -- could never carry it.
    fn carry_storage_class(&mut self, base: TypeId, derived: TypeId) -> TypeId {
        let storage = self.types.modifiers(base) & Type::STORAGE_CLASS;
        if storage.is_empty() || derived == base || self.types.kind(derived) == TypeKind::Function {
            return derived;
        }
        let mut typ = self.types.get(derived).clone();
        typ.modifiers |= storage;
        self.types.intern(typ)
    }

    /// Substitute the actual base type into a declarator parsed with a placeholder
    /// For int (*p)[3]: inner_decl is Pointer(Void), actual_base is Array(3, int)
    /// Result should be Pointer(Array(3, int))
    fn substitute_base_type(&mut self, decl_type_id: TypeId, actual_base_id: TypeId) -> TypeId {
        let decl_type = self.types.get(decl_type_id);
        match decl_type.kind {
            TypeKind::Void => actual_base_id,
            TypeKind::Pointer => {
                let inner_base_id = decl_type.base.unwrap();
                let decl_modifiers = decl_type.modifiers;
                let new_base_id = self.substitute_base_type(inner_base_id, actual_base_id);
                let ptr_type = Type {
                    kind: TypeKind::Pointer,
                    modifiers: decl_modifiers,
                    base: Some(new_base_id),
                    ..Default::default()
                };
                self.types.intern(ptr_type)
            }
            TypeKind::Array => {
                let inner_base_id = decl_type.base.unwrap();
                let decl_modifiers = decl_type.modifiers;
                let decl_extent = decl_type.extent;
                let new_base_id = self.substitute_base_type(inner_base_id, actual_base_id);
                let arr_type = Type {
                    kind: TypeKind::Array,
                    modifiers: decl_modifiers,
                    base: Some(new_base_id),
                    extent: decl_extent,
                    ..Default::default()
                };
                self.types.intern(arr_type)
            }
            TypeKind::Function => {
                // For function declarators like int (*get_op(int))(int, int)
                // The inner declarator is Function(Pointer(Void), [int])
                // We need to substitute Void with the actual return type
                let inner_base_id = decl_type.base.unwrap(); // return type (placeholder)
                let mut func_type = Type {
                    kind: TypeKind::Function,
                    params: decl_type.params.clone(),
                    variadic: decl_type.variadic,
                    noreturn: decl_type.noreturn,
                    returns_twice: decl_type.returns_twice,
                    nothrow: decl_type.nothrow,
                    conv: decl_type.conv,
                    nocf_check: decl_type.nocf_check,
                    vector_pcs: decl_type.vector_pcs,
                    ..Default::default()
                };
                func_type.base = Some(self.substitute_base_type(inner_base_id, actual_base_id));
                self.types.intern(func_type)
            }
            _ => decl_type_id, // Other types don't need substitution
        }
    }

    /// Parameters are declared in a temporary scope during parsing so that
    /// VLA sizes like `arr[n]` can reference earlier parameters like `n`.
    /// The scope is exited at the end; callers re-declare parameters as needed.
    /// Parse `( parameters )`.
    ///
    /// The enclosing declaration's alignment specifier is hidden for the
    /// duration and restored afterwards, however the inner parse exits. Without
    /// that, `_Alignas(64) void (*fp)(int);` -- a legal pointer-to-function
    /// *object* -- saw the outer `_Alignas` while parsing `(int)` and reported
    /// it as an alignment on a parameter.
    ///
    /// The parameter scope is bracketed here for the same reason, and so are
    /// the pending function and symbol attributes: an attribute written on a
    /// parameter is the parameter's, and `void f(void (*cb)(void)
    /// __attribute__((noreturn)));` does not make `f` noreturn.
    /// C17 6.7.6.3p3: an identifier list in a function declarator that is not
    /// part of a definition of that function shall be empty.
    pub(super) fn reject_identifier_list(&self, params: Option<&ParamList>) {
        if let Some(pos) = params.and_then(ParamList::identifier_list_pos) {
            diag::error(
                pos,
                &gettext("parameter names (without types) in function declaration"),
            );
        }
    }

    /// Refuse `__attribute__((aligned(...)))` on a parameter declaration
    /// (`_Alignas` is already rejected via `reject_alignas_in`).
    pub(super) fn reject_parameter_alignment(&mut self, param_name: StringId, pos: Position) {
        let had_align =
            self.pending_alignas.take().is_some() | self.pending_declarator_align.take().is_some();
        let _ = self.pending_alignas_kw.take();
        if had_align {
            if param_name == StringId::EMPTY {
                diag::error(
                    pos,
                    &gettext("alignment may not be specified for parameter"),
                );
            } else {
                let spelled = self.idents.get_opt(param_name).unwrap_or("").to_string();
                diag::error_args(pos, "alignment may not be specified for '{0}'", &[&spelled]);
            }
        }
    }

    pub(crate) fn parse_parameter_list(&mut self) -> ParseResult<ParamList> {
        let saved_decl_attrs = self.take_pending_decl_attrs();
        // The parameter scope is opened and closed here rather than inside, so
        // that it is balanced however the inner parse exits. It used to be left
        // open on the `?` paths and on the trailing-comma `return Err`.
        self.symbols.enter_scope();
        self.param_list_depth += 1;
        // A nested list -- a parameter that is a pointer to a function --
        // keeps its `[*]` to itself.
        let enclosing_star = self.star_in_params.take();
        let result = self.parse_parameter_list_inner().map(|mut list| {
            if let ParamList::Prototype { star, .. } = &mut list {
                *star = self.star_in_params;
            }
            list
        });
        self.star_in_params = enclosing_star;
        self.param_list_depth -= 1;
        self.symbols.leave_scope();
        self.restore_pending_decl_attrs(saved_decl_attrs);
        result
    }

    /// Parse a K&R identifier list: `a, b, ...` (C17 6.7.6p1).
    fn parse_identifier_list(&mut self) -> ParseResult<ParamList> {
        let mut ids: Vec<(StringId, Position)> = Vec::with_capacity(DEFAULT_PARAM_CAPACITY);
        loop {
            let pos = self.current_pos();
            let Some(id) = self.current_ident() else {
                return Err(ParseError::new(
                    gettext("expected identifier in parameter list"),
                    pos,
                ));
            };
            if self.is_declaration_start() || crate::kw::has_tag(id, crate::kw::RESERVED_NAME) {
                let spelled = self.str(id).to_string();
                return Err(ParseError::new(
                    format!("expected ')' before '{spelled}'"),
                    pos,
                ));
            }
            self.advance();
            if ids.iter().any(|(prev, _)| *prev == id) {
                let spelled = self.idents.get_opt(id).unwrap_or("").to_string();
                diag::error_args(pos, "redefinition of parameter '{0}'", &[&spelled]);
            } else {
                ids.push((id, pos));
            }
            if self.is_special(b',') {
                self.advance();
            } else {
                break;
            }
        }
        Ok(ParamList::Identifiers(ids))
    }

    fn parse_parameter_list_inner(&mut self) -> ParseResult<ParamList> {
        let mut params: Vec<RawParam> = Vec::with_capacity(DEFAULT_PARAM_CAPACITY);
        let mut variadic = false;

        // Enter a temporary scope for parameter parsing (C99 6.9.1p9)
        // This allows VLA sizes to reference earlier parameters

        // `()` -- an empty identifier list, which is not a prototype.
        if self.is_special(b')') {
            return Ok(ParamList::Unspecified);
        }

        // Check for (void)
        if self.is_keyword(crate::kw::VOID) {
            let saved_pos = self.pos;
            self.advance();
            if self.is_special(b')') {
                return Ok(ParamList::Prototype {
                    params,
                    variadic,
                    star: None,
                });
            }
            // Not just void, backtrack
            self.pos = saved_pos;
        }

        // C17 6.7.6p1: an identifier that is not a declaration specifier or
        // typedef name, followed directly by `,` or `)`, opens an
        // identifier-list; anything else opens a parameter-type-list.
        let starts_identifier_list = self.current_ident().is_some_and(|id| {
            !self.is_declaration_start()
                && !crate::kw::has_tag(id, crate::kw::RESERVED_NAME)
                && (self.next_token_is_special(b',') || self.next_token_is_special(b')'))
        });
        if starts_identifier_list {
            return self.parse_identifier_list();
        }

        loop {
            // Check for ellipsis
            if self.is_special_token(SpecialToken::Ellipsis) {
                // C17 6.7.6p1's grammar has a parameter before `, ...`, but
                // gcc accepts `int f(...)` as an extension (C23 adopted it)
                // and objects only under `-pedantic`.
                if params.is_empty() {
                    diag::pedwarn(
                        self.current_pos(),
                        &gettext("ISO C requires a named argument before '...' before C2X"),
                    );
                }
                self.advance();
                variadic = true;
                break;
            }

            // Parse parameter type
            let param_pos = self.current_pos();
            let before_specs = self.pos;
            let param_specs = self.parse_declaration_specifiers(SpecContext::Parameter)?;
            self.ignore_written_storage_order(param_specs.written_order);
            let param_type = param_specs.ty;
            // C11 6.7.5p2: not on a parameter.
            self.reject_alignas_in("a parameter");
            // In a parameter-type-list, every parameter declaration must have
            // declaration specifiers naming a type. If none were written at
            // all, an unrecognized identifier is an unknown type name (e.g.
            // missing `#include <stddef.h>` for `size_t`), not an implicit
            // `int` parameter named `size_t`.
            if !param_specs.explicit {
                if self.pos == before_specs {
                    if let Some(id) = self.current_ident() {
                        if !crate::kw::has_tag(id, crate::kw::RESERVED_NAME) {
                            let spelled = self.str(id).to_string();
                            diag::error_args(param_pos, "unknown type name '{0}'", &[&spelled]);
                            self.advance();
                        } else {
                            return Err(ParseError::new(
                                gettext("expected declaration specifiers or '...'"),
                                param_pos,
                            ));
                        }
                    } else {
                        return Err(ParseError::new(
                            gettext("expected declaration specifiers or '...'"),
                            param_pos,
                        ));
                    }
                } else {
                    self.check_implicit_int(param_specs.explicit, param_pos);
                }
            }
            // For struct/union types with tags, use existing TypeId to preserve forward declarations
            let base_type_id = self.intern_type_with_tag(&param_type);

            // Use parse_declarator to handle all declarator forms including:
            // - Simple pointers: void *, int *
            // - Grouped declarators: void (*)(int), int (*)[10]
            // - Arrays: int arr[], int arr[10]
            let ParsedDeclarator {
                name: param_name,
                name_pos: param_name_pos,
                typ: mut typ_id,
                vla: mut vla_sizes,
                param_array_quals,
                ..
            } = self.parse_declarator(base_type_id, DeclaratorContext::Parameter)?;
            // The specifiers' extents are the innermost levels, as in any
            // other declaration: `typeof(a) b` beside `int (*a)[n]`.
            vla_sizes.extend(param_specs.vm_dims);
            self.check_parameter_specifiers(param_type.modifiers, param_name, param_pos);
            self.reject_address_space(typ_id, "parameter", param_name, param_pos);

            // Skip any __attribute__ after parameter declarator
            self.skip_extensions();
            self.drop_pending_symbol_attrs(param_name, param_pos);
            self.reject_parameter_alignment(param_name, param_pos);

            // A parameter's type attributes are the parameter's, and are
            // applied before the array-to-pointer adjustment below so a mode
            // names the declared type rather than the adjusted one. Nothing
            // consumed them here, so `int x __attribute__((mode(QI)))` was
            // silently an `int`.
            typ_id = self.apply_pending_type_attrs(typ_id);

            // C99 6.7.5.3: Array and function parameters are adjusted to pointers
            // -- but a vector parameter is passed by value, and is no array.
            // - Array T[] becomes pointer to T
            // - Function type becomes pointer to function type
            let typ = self.types.get(typ_id);
            if typ.kind == TypeKind::Array && !self.types.is_vector(typ_id) {
                // Convert array to pointer to element type, keeping any
                // qualifiers written inside the outermost `[]` (C17 6.7.6.3p7).
                let element_type = typ.base.unwrap_or(self.types.void_id);
                let ptr_type = Type {
                    kind: TypeKind::Pointer,
                    modifiers: param_array_quals,
                    base: Some(element_type),
                    ..Default::default()
                };
                typ_id = self.types.intern(ptr_type);
            } else if typ.kind == TypeKind::Function {
                // Convert function type to pointer to function type
                // e.g., `int fn(int)` becomes `int (*)(int)`
                let ptr_type = Type {
                    kind: TypeKind::Pointer,
                    base: Some(typ_id),
                    ..Default::default()
                };
                typ_id = self.types.intern(ptr_type);
            }

            // A by-value parameter that runs out of registers gets a
            // stacked-argument slot, addressed exactly as a local is, so the
            // same bound applies. Asked *after* the 6.7.5.3 adjustment above,
            // which is what keeps `int f(char a[3000000000])` legal: that
            // parameter is a `char *`.
            //
            // Asked of a prototype as well as a definition, because neither
            // backend can call or define such a function, so the declaration is
            // the earliest honest place to say so -- and it is the one place
            // every prototyped parameter list, named or not, at any scope,
            // passes through. gcc reaches the same conclusion later, as
            // "sorry, unimplemented: passing too large argument on stack".
            self.check_stack_object_size(typ_id, self.current_pos(), "a by-value parameter")?;

            let name_opt = if param_name == StringId::EMPTY {
                None
            } else {
                Some(param_name)
            };

            let (vm_dims, discarded_dims) = self.split_param_vm_dims(typ_id, &vla_sizes);

            // C17 6.7.6.3p10: `void` may appear as a parameter only as the
            // unnamed sole item in the list -- and then it means the function
            // takes none. The literal `(void)` is recognised earlier, on the
            // token; this is the same thing reached through a typedef, as in
            // `typedef void V; int f(V);`, which must not become a
            // one-parameter prototype.
            if self.types.kind(typ_id) == TypeKind::Void {
                if name_opt.is_none() && params.is_empty() && self.is_special(b')') {
                    // ... and unqualified (6.7.6.3p10): `void f(const void)`.
                    if self.types.modifiers(typ_id).intersects(Type::QUALIFIERS) {
                        diag::error(
                            self.current_pos(),
                            &gettext("'void' as only parameter may not be qualified"),
                        );
                    }
                    return Ok(ParamList::Prototype {
                        params,
                        variadic,
                        star: None,
                    });
                }
                // An unnamed `void` among other parameters is no parameter
                // at all, which gcc rejects; a named one it only warns about.
                if name_opt.is_none() {
                    diag::error(
                        self.current_pos(),
                        &gettext("'void' must be the only parameter"),
                    );
                } else {
                    diag::warning_args(
                        self.current_pos(),
                        "parameter {0} has void type",
                        &[&(params.len() + 1).to_string()],
                    );
                }
            }

            params.push(RawParam {
                name: name_opt,
                // gcc's place for a parameter: its name, or for an unnamed
                // one the start of its specifiers.
                pos: if name_opt.is_some() {
                    param_name_pos
                } else {
                    param_pos
                },
                typ: typ_id,
                vm_dims,
                discarded_dims,
                symbol: None,
            });

            // Declare parameter in temporary scope so later params can reference it
            // (C99 6.9.1p9: parameters are in scope for VLA sizes)
            if let Some(name) = name_opt {
                let sym = Symbol::parameter(name, typ_id, self.symbols.depth())
                    .with_variably_modified_array(!vla_sizes.is_empty())
                    .declared_at(DeclaredAt::at(param_name_pos, true));
                // 6.9.1p5: no two parameters may share a name. `declare`
                // reports it and the `Err` was dropped, leaving the second
                // parameter with no symbol at all -- so the function compiled
                // and every use of the name reached the first one.
                match self.symbols.declare(sym) {
                    Ok(sym_id) => {
                        if let Some(last) = params.last_mut() {
                            last.symbol = Some(sym_id);
                        }
                    }
                    Err(_) => {
                        let spelled = self.idents.get_opt(name).unwrap_or("").to_string();
                        diag::error_args(
                            param_name_pos,
                            "redefinition of parameter '{0}'",
                            &[&spelled],
                        );
                        if let Some(first) = self.symbols.lookup_id(name, Namespace::Ordinary) {
                            self.note_previous_symbol(first);
                        }
                    }
                }
            }

            if self.is_special(b',') {
                self.advance();
                // C17 6.7.6.3: a parameter-type-list is a comma-separated list
                // of parameter declarations, optionally followed by `, ...`.
                // Nothing else may follow the comma: falling through would let
                // the specifier parser supply an implicit `int` and make
                // `void g(int, );` a two-parameter prototype. (C23 permits the
                // trailing comma; this compiler is C17.)
                if self.is_special(b')') {
                    return Err(ParseError::new(
                        "expected a declaration specifier or '...' after ','".to_string(),
                        self.current_pos(),
                    ));
                }
            } else {
                break;
            }
        }

        // Leave temporary parameter scope

        Ok(ParamList::Prototype {
            params,
            variadic,
            star: None,
        })
    }

    /// Split a parameter's declarator VLA extents into `(vm_dims, discarded_dims)`
    /// after array-to-pointer adjustment: trailing dimensions belong to the
    /// pointed-to variably modified type, while leading dimensions removed by
    /// array adjustment are kept in `discarded_dims` for their side effects.
    pub(super) fn split_param_vm_dims(
        &self,
        adjusted_typ: TypeId,
        vla_sizes: &[Expr],
    ) -> (Vec<Expr>, Vec<Expr>) {
        let mut target = adjusted_typ;
        while self.types.kind(target) == TypeKind::Pointer {
            let Some(next) = self.types.get(target).base else {
                break;
            };
            target = next;
        }
        if target != adjusted_typ {
            let want = self.types.total_vm_variable_levels(target);
            let skip = vla_sizes.len().saturating_sub(want);
            (vla_sizes[skip..].to_vec(), vla_sizes[..skip].to_vec())
        } else {
            (Vec::new(), vla_sizes.to_vec())
        }
    }
}
