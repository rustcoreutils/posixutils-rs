//
// Copyright (c) 2025-2026 Jeff Garzik
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//
// Additional unit tests for linearize.rs
//

// Allow approximate float constants in tests - we're testing literal parsing, not using PI
#![allow(clippy::approx_constant)]

use super::*;
use crate::parse::ast::{
    AssignOp, BinaryOp, BlockItem, Declaration, ExprKind, ExternalDecl, ForInit, FunctionDef,
    InitDeclarator, InitElement, ParamStyle, Parameter, Stmt,
};
use crate::strings::StringTable;
use crate::symbol::Symbol;
use crate::target::Target;
use crate::types::{MemberAlign, RecordDef, StructMember, TypeTable};
use crate::units::ByteSize;

/// Create a default position for test code
pub(super) fn test_pos() -> Position {
    Position::new(0, 1, 1)
}

/// Test context that provides StringTable, TypeTable, and SymbolTable for tests.
/// This makes it easy to create test symbols without boilerplate.
pub(super) struct TestContext {
    pub(super) strings: StringTable,
    pub(super) types: TypeTable,
    pub(super) symbols: SymbolTable,
}

impl TestContext {
    pub(super) fn new() -> Self {
        Self {
            strings: StringTable::new(),
            types: TypeTable::new(&Target::host()),
            symbols: SymbolTable::new(),
        }
    }

    /// Intern a string and create a variable symbol for it, returning the SymbolId.
    pub(super) fn var(&mut self, name: &str, typ: TypeId) -> SymbolId {
        let name_id = self.strings.intern(name);
        let sym = Symbol::variable(name_id, typ, self.symbols.depth());
        self.symbols.declare(sym).unwrap()
    }

    /// Intern a string and return the StringId (for function names etc.)
    pub(super) fn str(&mut self, name: &str) -> StringId {
        self.strings.intern(name)
    }

    pub(super) fn int_type(&self) -> TypeId {
        self.types.int_id
    }

    /// Create a pointer type
    pub(super) fn ptr(&self, pointee: TypeId) -> TypeId {
        self.types.pointer_to_or_void(pointee)
    }

    /// Linearize with this context
    pub(super) fn linearize(&self, tu: &TranslationUnit) -> Module {
        let target = Target::host();
        linearize(
            tu,
            &self.symbols,
            &self.types,
            &self.strings,
            &target,
            Default::default(),
        )
    }
}

/// Whether any instruction of `module` is one of `ops`: the structural form
/// of asking a dump whether an opcode's name appears in it, which a longer
/// name or an operand containing it would also answer.
pub(super) fn has_op(module: &Module, ops: &[Opcode]) -> bool {
    module
        .functions
        .iter()
        .flat_map(|f| &f.blocks)
        .flat_map(|b| &b.insns)
        .any(|i| ops.contains(&i.op))
}

pub(super) fn test_linearize(
    tu: &TranslationUnit,
    types: &TypeTable,
    strings: &StringTable,
) -> Module {
    let symbols = SymbolTable::new();
    let target = Target::host();
    linearize(tu, &symbols, types, strings, &target, Default::default())
}

pub(super) fn make_simple_func(name: StringId, body: Stmt, types: &TypeTable) -> FunctionDef {
    FunctionDef {
        attrs: Default::default(),
        return_type: types.int_id,
        name,
        params: vec![],
        body,
        pos: test_pos(),
        is_static: false,
        storage_class: crate::types::StorageClass::empty(),
        calling_conv: crate::abi::CallingConv::default(),
        param_style: ParamStyle::Prototype,
    }
}

#[test]
fn test_parameter_stored_to_local() {
    // Test that scalar parameters are stored to local storage for SSA correctness.
    // This ensures that if a parameter is reassigned inside a branch, phi nodes
    // can be properly inserted at merge points.
    let mut ctx = TestContext::new();
    let test_id = ctx.str("test");
    let int_type = ctx.int_type();

    // Create symbol for parameter x
    let x_sym = ctx.var("x", int_type);

    // Function: int test(int x) { return x; }
    let func = FunctionDef {
        attrs: Default::default(),
        return_type: int_type,
        name: test_id,
        params: vec![Parameter {
            symbol: Some(x_sym),
            typ: int_type,
            vm_dims: vec![],
            discarded_dims: vec![],
        }],
        body: Stmt::Return(Some(Expr::var_typed(x_sym, int_type))),
        pos: test_pos(),
        is_static: false,
        storage_class: crate::types::StorageClass::empty(),
        calling_conv: crate::abi::CallingConv::default(),
        param_style: ParamStyle::Prototype,
    };
    let tu = TranslationUnit {
        items: vec![ExternalDecl::FunctionDef(func)],
    };

    // Observed before SSA conversion: the store into the parameter's local is the linearizer's job; SSA then promotes it away.
    let module = linearize_no_ssa(&tu, &ctx.types, &ctx.strings, &ctx.symbols);
    let ir = format!("{}", module.display(&ctx.types));

    // The parameter should be stored to a local variable
    // Look for store instruction in the entry block
    assert!(
        has_op(&module, &[Opcode::Store]),
        "Parameter should be stored to local for SSA: {}",
        ir
    );
}

#[test]
fn test_function_with_many_params() {
    // Test that functions with many parameters (> 6 integer args)
    // are correctly handled, including stack-passed arguments.
    let mut ctx = TestContext::new();
    let test_id = ctx.str("test");
    let int_type = ctx.int_type();

    // Create 8 parameters: a, b, c, d, e, f, g, h
    let param_syms: Vec<SymbolId> = (b'a'..=b'h')
        .map(|c| ctx.var(&(c as char).to_string(), int_type))
        .collect();

    let params: Vec<Parameter> = param_syms
        .iter()
        .map(|&sym| Parameter {
            symbol: Some(sym),
            typ: int_type,
            vm_dims: vec![],
            discarded_dims: vec![],
        })
        .collect();

    // Return a + h (first and last params)
    let func = FunctionDef {
        attrs: Default::default(),
        return_type: int_type,
        name: test_id,
        params,
        body: Stmt::Return(Some(Expr::binary(
            BinaryOp::Add,
            Expr::var_typed(param_syms[0], int_type),
            Expr::var_typed(param_syms[7], int_type),
            &ctx.types,
        ))),
        pos: test_pos(),
        is_static: false,
        storage_class: crate::types::StorageClass::empty(),
        calling_conv: crate::abi::CallingConv::default(),
        param_style: ParamStyle::Prototype,
    };
    let tu = TranslationUnit {
        items: vec![ExternalDecl::FunctionDef(func)],
    };

    let module = ctx.linearize(&tu);
    let ir = format!("{}", module.display(&ctx.types));

    // The IR should contain references to both parameters
    assert!(ir.contains("%a"), "IR should have first param: {}", ir);
    assert!(ir.contains("%h"), "IR should have last param: {}", ir);
    // Should have add operation for a + h
    assert!(
        has_op(&module, &[Opcode::Add]),
        "IR should have add for a + h: {}",
        ir
    );
}

// Core linearization tests (moved from linearize.rs)

#[test]
fn test_linearize_empty_function() {
    let mut strings = StringTable::new();
    let types = TypeTable::new(&Target::host());
    let test_id = strings.intern("test");
    let func = make_simple_func(test_id, Stmt::Block(vec![]), &types);
    let tu = TranslationUnit {
        items: vec![ExternalDecl::FunctionDef(func)],
    };

    let module = test_linearize(&tu, &types, &strings);
    assert_eq!(module.functions.len(), 1);
    assert_eq!(module.functions[0].name, "test");
    assert!(!module.functions[0].blocks.is_empty());
}

#[test]
fn test_linearize_return() {
    let mut strings = StringTable::new();
    let types = TypeTable::new(&Target::host());
    let test_id = strings.intern("test");
    let func = make_simple_func(test_id, Stmt::Return(Some(Expr::int(42, &types))), &types);
    let tu = TranslationUnit {
        items: vec![ExternalDecl::FunctionDef(func)],
    };

    let module = test_linearize(&tu, &types, &strings);
    assert!(has_op(&module, &[Opcode::Ret]));
}

#[test]
fn test_linearize_if() {
    let mut strings = StringTable::new();
    let types = TypeTable::new(&Target::host());
    let test_id = strings.intern("test");
    let func = make_simple_func(
        test_id,
        Stmt::If {
            cond: Expr::int(1, &types),
            then_stmt: Box::new(Stmt::Return(Some(Expr::int(1, &types)))),
            else_stmt: Some(Box::new(Stmt::Return(Some(Expr::int(0, &types))))),
        },
        &types,
    );
    let tu = TranslationUnit {
        items: vec![ExternalDecl::FunctionDef(func)],
    };

    // A constant condition jumps straight to the arm it selects, and the
    // other arm is not emitted at all.
    let module = test_linearize(&tu, &types, &strings);
    let ir = format!("{}", module.display(&types));
    assert!(!has_op(&module, &[Opcode::Cbr]), "{ir}");
    let rets = module.functions[0]
        .blocks
        .iter()
        .flat_map(|bb| bb.insns.iter())
        .filter(|i| i.op == Opcode::Ret)
        .count();
    assert_eq!(rets, 1, "only the taken arm's return is emitted\n{ir}");
}

#[test]
fn test_linearize_while() {
    let mut strings = StringTable::new();
    let types = TypeTable::new(&Target::host());
    let test_id = strings.intern("test");
    let func = make_simple_func(
        test_id,
        Stmt::While {
            cond: Expr::int(1, &types),
            body: Box::new(Stmt::Break(test_pos())),
        },
        &types,
    );
    let tu = TranslationUnit {
        items: vec![ExternalDecl::FunctionDef(func)],
    };

    let module = test_linearize(&tu, &types, &strings);
    assert!(module.functions[0].blocks.len() >= 3); // cond, body, exit
}

#[test]
fn test_linearize_for() {
    let mut ctx = TestContext::new();
    let test_id = ctx.str("test");
    let int_type = ctx.int_type();
    let i_sym = ctx.var("i", int_type);
    // for (int i = 0; i < 10; i++) { }
    let i_var = Expr::var_typed(i_sym, int_type);
    let func = make_simple_func(
        test_id,
        Stmt::For {
            init: Some(ForInit::Declaration(Declaration {
                declarators: vec![crate::parse::ast::InitDeclarator {
                    fn_effect: Default::default(),
                    cleanup: None,
                    symbol_attrs: Default::default(),
                    pos: Position::default(),
                    symbol: i_sym,
                    typ: int_type,
                    storage_class: crate::types::StorageClass::empty(),
                    init: Some(Expr::int(0, &ctx.types)),
                    vla_sizes: vec![],
                    explicit_align: None,
                }],
            })),
            cond: Some(Expr::binary(
                BinaryOp::Lt,
                i_var.clone(),
                Expr::int(10, &ctx.types),
                &ctx.types,
            )),
            post: Some(Expr::typed(
                ExprKind::PostInc(Box::new(i_var)),
                int_type,
                test_pos(),
            )),
            body: Box::new(Stmt::Empty),
        },
        &ctx.types,
    );
    let tu = TranslationUnit {
        items: vec![ExternalDecl::FunctionDef(func)],
    };

    let module = ctx.linearize(&tu);
    assert!(module.functions[0].blocks.len() >= 4); // entry, cond, body, post, exit
}

#[test]
fn test_linearize_binary_expr() {
    let mut strings = StringTable::new();
    let types = TypeTable::new(&Target::host());
    let test_id = strings.intern("test");
    // return 1 + 2 * 3;
    let func = make_simple_func(
        test_id,
        Stmt::Return(Some(Expr::binary(
            BinaryOp::Add,
            Expr::int(1, &types),
            Expr::binary(
                BinaryOp::Mul,
                Expr::int(2, &types),
                Expr::int(3, &types),
                &types,
            ),
            &types,
        ))),
        &types,
    );
    let tu = TranslationUnit {
        items: vec![ExternalDecl::FunctionDef(func)],
    };

    let module = test_linearize(&tu, &types, &strings);
    assert!(has_op(&module, &[Opcode::Mul]));
    assert!(has_op(&module, &[Opcode::Add]));
}

#[test]
fn test_linearize_function_with_params() {
    let mut ctx = TestContext::new();
    let add_id = ctx.str("add");
    let int_type = ctx.int_type();
    let a_sym = ctx.var("a", int_type);
    let b_sym = ctx.var("b", int_type);
    let func = FunctionDef {
        attrs: Default::default(),
        return_type: int_type,
        name: add_id,
        params: vec![
            Parameter {
                symbol: Some(a_sym),
                typ: int_type,
                vm_dims: vec![],
                discarded_dims: vec![],
            },
            Parameter {
                symbol: Some(b_sym),
                typ: int_type,
                vm_dims: vec![],
                discarded_dims: vec![],
            },
        ],
        body: Stmt::Return(Some(Expr::binary(
            BinaryOp::Add,
            Expr::var_typed(a_sym, int_type),
            Expr::var_typed(b_sym, int_type),
            &ctx.types,
        ))),
        pos: test_pos(),
        is_static: false,
        storage_class: crate::types::StorageClass::empty(),
        calling_conv: crate::abi::CallingConv::default(),
        param_style: ParamStyle::Prototype,
    };
    let tu = TranslationUnit {
        items: vec![ExternalDecl::FunctionDef(func)],
    };

    let module = ctx.linearize(&tu);
    let ir = format!("{}", module.display(&ctx.types));
    assert!(has_op(&module, &[Opcode::Add]));
    assert!(ir.contains("%a"));
    assert!(ir.contains("%b"));
}

#[test]
fn test_linearize_call() {
    let mut ctx = TestContext::new();
    let test_id = ctx.str("test");
    let int_type = ctx.int_type();
    // Create a function type for foo
    let func_type = ctx
        .types
        .intern(crate::types::Type::function(int_type, vec![], false, false));
    let foo_sym = ctx.var("foo", func_type);
    let func = make_simple_func(
        test_id,
        Stmt::Return(Some(Expr::call(
            Expr::var(foo_sym),
            vec![Expr::int(1, &ctx.types), Expr::int(2, &ctx.types)],
            &ctx.types,
        ))),
        &ctx.types,
    );
    let tu = TranslationUnit {
        items: vec![ExternalDecl::FunctionDef(func)],
    };

    let module = ctx.linearize(&tu);
    let ir = format!("{}", module.display(&ctx.types));
    assert!(has_op(&module, &[Opcode::Call]));
    assert!(ir.contains("foo"));
}

#[test]
fn test_linearize_comparison() {
    let mut strings = StringTable::new();
    let types = TypeTable::new(&Target::host());
    let test_id = strings.intern("test");
    let func = make_simple_func(
        test_id,
        Stmt::Return(Some(Expr::binary(
            BinaryOp::Lt,
            Expr::int(1, &types),
            Expr::int(2, &types),
            &types,
        ))),
        &types,
    );
    let tu = TranslationUnit {
        items: vec![ExternalDecl::FunctionDef(func)],
    };

    let module = test_linearize(&tu, &types, &strings);
    assert!(has_op(&module, &[Opcode::SetLt]));
}

#[test]
fn test_linearize_unsigned_comparison() {
    let mut strings = StringTable::new();
    let types = TypeTable::new(&Target::host());
    let test_id = strings.intern("test");

    // Create unsigned comparison: (unsigned)1 < (unsigned)2
    let uint_type = types.uint_id;
    let mut left = Expr::int(1, &types);
    left.typ = Some(uint_type);
    let mut right = Expr::int(2, &types);
    right.typ = Some(uint_type);
    let mut cmp = Expr::binary(BinaryOp::Lt, left, right, &types);
    cmp.typ = Some(types.int_id);

    let func = make_simple_func(test_id, Stmt::Return(Some(cmp)), &types);
    let tu = TranslationUnit {
        items: vec![ExternalDecl::FunctionDef(func)],
    };

    let module = test_linearize(&tu, &types, &strings);
    let ir = format!("{}", module.display(&types));
    // Should use unsigned comparison opcode (setb = set if below)
    assert!(
        has_op(&module, &[Opcode::SetB]),
        "Expected 'setb' for unsigned comparison, got:\n{}",
        ir
    );
}

#[test]
fn test_display_module() {
    let mut strings = StringTable::new();
    let types = TypeTable::new(&Target::host());
    let main_id = strings.intern("main");
    let func = make_simple_func(main_id, Stmt::Return(Some(Expr::int(0, &types))), &types);
    let tu = TranslationUnit {
        items: vec![ExternalDecl::FunctionDef(func)],
    };

    let module = test_linearize(&tu, &types, &strings);
    let ir = format!("{}", module.display(&types));

    // Should have proper structure
    assert!(ir.contains("define"));
    assert!(ir.contains("main"));
    assert!(ir.contains(".L0:")); // Entry block label
    assert!(has_op(&module, &[Opcode::Ret]));
}

#[test]
fn test_type_propagation_expr_type() {
    let strings = StringTable::new();
    let types = TypeTable::new(&Target::host());

    // Create an expression with a type annotation
    let mut expr = Expr::int(42, &types);
    // Simulate type evaluation having set the type
    expr.typ = Some(types.int_id);

    // Create linearizer and test that expr_type reads from the expression
    let symbols = SymbolTable::new();
    let target = Target::host();
    let linearizer = Linearizer::new(&symbols, &types, &strings, &target);
    let typ = linearizer.expr_type(&expr);
    assert_eq!(types.kind(typ), TypeKind::Int);

    // Test with unsigned type
    let mut unsigned_expr = Expr::int(42, &types);
    unsigned_expr.typ = Some(types.uint_id);
    let typ = linearizer.expr_type(&unsigned_expr);
    assert!(types.is_unsigned(typ));
}

#[test]
fn test_type_propagation_double_literal() {
    let strings = StringTable::new();
    let types = TypeTable::new(&Target::host());

    // Create a double literal
    let mut expr = Expr::new(ExprKind::FloatLit(FloatVal::from_f64(3.14)), test_pos());
    expr.typ = Some(types.double_id);

    let symbols = SymbolTable::new();
    let target = Target::host();
    let linearizer = Linearizer::new(&symbols, &types, &strings, &target);
    let typ = linearizer.expr_type(&expr);
    assert_eq!(types.kind(typ), TypeKind::Double);
}

// SSA Conversion Tests

/// Helper to linearize without SSA conversion (for comparing before/after)
pub(super) fn linearize_no_ssa(
    tu: &TranslationUnit,
    types: &TypeTable,
    strings: &StringTable,
    symbols: &SymbolTable,
) -> Module {
    let target = Target::host();
    let mut linearizer = Linearizer::new_no_ssa(symbols, types, strings, &target);
    linearizer.linearize(tu)
}

#[test]
fn test_local_var_emits_load_store() {
    let mut ctx = TestContext::new();
    let test_id = ctx.str("test");
    let int_type = ctx.int_type();
    let x_sym = ctx.var("x", int_type);
    // int test() { int x = 1; return x; }
    let func = FunctionDef {
        attrs: Default::default(),
        return_type: int_type,
        name: test_id,
        params: vec![],
        body: Stmt::Block(vec![
            BlockItem::Declaration(Declaration {
                declarators: vec![crate::parse::ast::InitDeclarator {
                    fn_effect: Default::default(),
                    cleanup: None,
                    symbol_attrs: Default::default(),
                    pos: Position::default(),
                    symbol: x_sym,
                    typ: int_type,
                    storage_class: crate::types::StorageClass::empty(),
                    init: Some(Expr::int(1, &ctx.types)),
                    vla_sizes: vec![],
                    explicit_align: None,
                }],
            }),
            BlockItem::Statement(Box::new(Stmt::Return(Some(Expr::var_typed(
                x_sym, int_type,
            ))))),
        ]),
        pos: test_pos(),
        is_static: false,
        storage_class: crate::types::StorageClass::empty(),
        calling_conv: crate::abi::CallingConv::default(),
        param_style: ParamStyle::Prototype,
    };
    let tu = TranslationUnit {
        items: vec![ExternalDecl::FunctionDef(func)],
    };

    // Without SSA, should have store and load
    let module = linearize_no_ssa(&tu, &ctx.types, &ctx.strings, &ctx.symbols);
    let ir = format!("{}", module.display(&ctx.types));
    assert!(
        has_op(&module, &[Opcode::Store]),
        "Should have store instruction before SSA: {}",
        ir
    );
    assert!(
        has_op(&module, &[Opcode::Load]),
        "Should have load instruction before SSA: {}",
        ir
    );
}

#[test]
fn test_ssa_converts_local_to_phi() {
    let mut ctx = TestContext::new();
    let test_id = ctx.str("test");
    let int_type = ctx.int_type();
    let cond_sym = ctx.var("cond", int_type);
    let x_sym = ctx.var("x", int_type);
    // int test(int cond) {
    //     int x = 1;
    //     if (cond) x = 2;
    //     return x;
    // }

    let func = FunctionDef {
        attrs: Default::default(),
        return_type: int_type,
        name: test_id,
        params: vec![Parameter {
            symbol: Some(cond_sym),
            typ: int_type,
            vm_dims: vec![],
            discarded_dims: vec![],
        }],
        body: Stmt::Block(vec![
            // int x = 1;
            BlockItem::Declaration(Declaration {
                declarators: vec![crate::parse::ast::InitDeclarator {
                    fn_effect: Default::default(),
                    cleanup: None,
                    symbol_attrs: Default::default(),
                    pos: Position::default(),
                    symbol: x_sym,
                    typ: int_type,
                    storage_class: crate::types::StorageClass::empty(),
                    init: Some(Expr::int(1, &ctx.types)),
                    vla_sizes: vec![],
                    explicit_align: None,
                }],
            }),
            // if (cond) x = 2;
            BlockItem::Statement(Box::new(Stmt::If {
                cond: Expr::var_typed(cond_sym, int_type),
                then_stmt: Box::new(Stmt::Expr(Expr::assign(
                    Expr::var_typed(x_sym, int_type),
                    Expr::int(2, &ctx.types),
                    &ctx.types,
                ))),
                else_stmt: None,
            })),
            // return x;
            BlockItem::Statement(Box::new(Stmt::Return(Some(Expr::var_typed(
                x_sym, int_type,
            ))))),
        ]),
        pos: test_pos(),
        is_static: false,
        storage_class: crate::types::StorageClass::empty(),
        calling_conv: crate::abi::CallingConv::default(),
        param_style: ParamStyle::Prototype,
    };
    let tu = TranslationUnit {
        items: vec![ExternalDecl::FunctionDef(func)],
    };

    // With SSA, should have phi node at merge point
    let module = ctx.linearize(&tu);
    let ir = format!("{}", module.display(&ctx.types));

    // Should have a phi instruction
    assert!(
        has_op(&module, &[Opcode::Phi]),
        "SSA should insert phi node at merge point: {}",
        ir
    );
}

#[test]
fn test_ssa_loop_variable() {
    let mut ctx = TestContext::new();
    let test_id = ctx.str("test");
    let int_type = ctx.int_type();
    let i_sym = ctx.var("i", int_type);
    // int test() {
    //     int i = 0;
    //     while (i < 10) { i = i + 1; }
    //     return i;
    // }

    let i_var = || Expr::var_typed(i_sym, int_type);

    let func = FunctionDef {
        attrs: Default::default(),
        return_type: int_type,
        name: test_id,
        params: vec![],
        body: Stmt::Block(vec![
            // int i = 0;
            BlockItem::Declaration(Declaration {
                declarators: vec![crate::parse::ast::InitDeclarator {
                    fn_effect: Default::default(),
                    cleanup: None,
                    symbol_attrs: Default::default(),
                    pos: Position::default(),
                    symbol: i_sym,
                    typ: int_type,
                    storage_class: crate::types::StorageClass::empty(),
                    init: Some(Expr::int(0, &ctx.types)),
                    vla_sizes: vec![],
                    explicit_align: None,
                }],
            }),
            // while (i < 10) { i = i + 1; }
            BlockItem::Statement(Box::new(Stmt::While {
                cond: Expr::binary(BinaryOp::Lt, i_var(), Expr::int(10, &ctx.types), &ctx.types),
                body: Box::new(Stmt::Expr(Expr::assign(
                    i_var(),
                    Expr::binary(BinaryOp::Add, i_var(), Expr::int(1, &ctx.types), &ctx.types),
                    &ctx.types,
                ))),
            })),
            // return i;
            BlockItem::Statement(Box::new(Stmt::Return(Some(i_var())))),
        ]),
        pos: test_pos(),
        is_static: false,
        storage_class: crate::types::StorageClass::empty(),
        calling_conv: crate::abi::CallingConv::default(),
        param_style: ParamStyle::Prototype,
    };
    let tu = TranslationUnit {
        items: vec![ExternalDecl::FunctionDef(func)],
    };

    // With SSA, should have phi node at loop header
    let module = ctx.linearize(&tu);
    let ir = format!("{}", module.display(&ctx.types));

    // Loop should have a phi at the condition block
    assert!(
        has_op(&module, &[Opcode::Phi]),
        "Loop should have phi node: {}",
        ir
    );
}

#[test]
fn test_short_circuit_and() {
    let mut ctx = TestContext::new();
    let test_id = ctx.str("test");
    let int_type = ctx.int_type();
    let a_sym = ctx.var("a", int_type);
    let b_sym = ctx.var("b", int_type);
    // int test(int a, int b) {
    //     return a && b;
    // }
    // Short-circuit: if a is false, don't evaluate b

    let func = FunctionDef {
        attrs: Default::default(),
        return_type: int_type,
        name: test_id,
        params: vec![
            Parameter {
                symbol: Some(a_sym),
                typ: int_type,
                vm_dims: vec![],
                discarded_dims: vec![],
            },
            Parameter {
                symbol: Some(b_sym),
                typ: int_type,
                vm_dims: vec![],
                discarded_dims: vec![],
            },
        ],
        body: Stmt::Return(Some(Expr::binary(
            BinaryOp::LogAnd,
            Expr::var_typed(a_sym, int_type),
            Expr::var_typed(b_sym, int_type),
            &ctx.types,
        ))),
        pos: test_pos(),
        is_static: false,
        storage_class: crate::types::StorageClass::empty(),
        calling_conv: crate::abi::CallingConv::default(),
        param_style: ParamStyle::Prototype,
    };
    let tu = TranslationUnit {
        items: vec![ExternalDecl::FunctionDef(func)],
    };

    let module = ctx.linearize(&tu);
    let ir = format!("{}", module.display(&ctx.types));

    // Short-circuit AND should have:
    // 1. A conditional branch (cbr) to skip evaluation of b if a is false
    // 2. A phi node to merge the result
    assert!(
        has_op(&module, &[Opcode::Cbr]),
        "Short-circuit AND should have conditional branch: {}",
        ir
    );
    assert!(
        has_op(&module, &[Opcode::Phi]),
        "Short-circuit AND should have phi node: {}",
        ir
    );
}

#[test]
fn test_short_circuit_or() {
    let mut ctx = TestContext::new();
    let test_id = ctx.str("test");
    let int_type = ctx.int_type();
    let a_sym = ctx.var("a", int_type);
    let b_sym = ctx.var("b", int_type);
    // int test(int a, int b) {
    //     return a || b;
    // }
    // Short-circuit: if a is true, don't evaluate b

    let func = FunctionDef {
        attrs: Default::default(),
        return_type: int_type,
        name: test_id,
        params: vec![
            Parameter {
                symbol: Some(a_sym),
                typ: int_type,
                vm_dims: vec![],
                discarded_dims: vec![],
            },
            Parameter {
                symbol: Some(b_sym),
                typ: int_type,
                vm_dims: vec![],
                discarded_dims: vec![],
            },
        ],
        body: Stmt::Return(Some(Expr::binary(
            BinaryOp::LogOr,
            Expr::var_typed(a_sym, int_type),
            Expr::var_typed(b_sym, int_type),
            &ctx.types,
        ))),
        pos: test_pos(),
        is_static: false,
        storage_class: crate::types::StorageClass::empty(),
        calling_conv: crate::abi::CallingConv::default(),
        param_style: ParamStyle::Prototype,
    };
    let tu = TranslationUnit {
        items: vec![ExternalDecl::FunctionDef(func)],
    };

    let module = ctx.linearize(&tu);
    let ir = format!("{}", module.display(&ctx.types));

    // Short-circuit OR should have:
    // 1. A conditional branch (cbr) to skip evaluation of b if a is true
    // 2. A phi node to merge the result
    assert!(
        has_op(&module, &[Opcode::Cbr]),
        "Short-circuit OR should have conditional branch: {}",
        ir
    );
    assert!(
        has_op(&module, &[Opcode::Phi]),
        "Short-circuit OR should have phi node: {}",
        ir
    );
}

#[test]
fn test_ternary_pure_uses_select() {
    let mut ctx = TestContext::new();
    let test_id = ctx.str("test");
    let int_type = ctx.int_type();
    let a_sym = ctx.var("a", int_type);
    let b_sym = ctx.var("b", int_type);
    // int test(int a, int b) {
    //     return a > b ? a : b;  // pure ternary -> should use select
    // }

    // Build ternary: (a > b) ? a : b
    let cond = Expr::binary(
        BinaryOp::Gt,
        Expr::var_typed(a_sym, int_type),
        Expr::var_typed(b_sym, int_type),
        &ctx.types,
    );
    let ternary = Expr::typed(
        ExprKind::Conditional {
            cond: Box::new(cond),
            then_expr: Box::new(Expr::var_typed(a_sym, int_type)),
            else_expr: Box::new(Expr::var_typed(b_sym, int_type)),
            vm_sym: None,
        },
        int_type,
        test_pos(),
    );

    let func = FunctionDef {
        attrs: Default::default(),
        return_type: int_type,
        name: test_id,
        params: vec![
            Parameter {
                symbol: Some(a_sym),
                typ: int_type,
                vm_dims: vec![],
                discarded_dims: vec![],
            },
            Parameter {
                symbol: Some(b_sym),
                typ: int_type,
                vm_dims: vec![],
                discarded_dims: vec![],
            },
        ],
        body: Stmt::Return(Some(ternary)),
        pos: test_pos(),
        is_static: false,
        storage_class: crate::types::StorageClass::empty(),
        calling_conv: crate::abi::CallingConv::default(),
        param_style: ParamStyle::Prototype,
    };
    let tu = TranslationUnit {
        items: vec![ExternalDecl::FunctionDef(func)],
    };

    let module = ctx.linearize(&tu);
    let ir = format!("{}", module.display(&ctx.types));

    // Pure ternary should use select instruction (enables cmov/csel)
    // Note: IR displays as "sel" not "select"
    assert!(
        has_op(&module, &[Opcode::Select]),
        "Pure ternary should use select instruction: {}",
        ir
    );
    // Should NOT have phi (that's for impure ternary)
    assert!(
        !has_op(&module, &[Opcode::Phi]),
        "Pure ternary should NOT use phi node: {}",
        ir
    );
}

#[test]
fn test_ternary_impure_uses_phi() {
    let mut ctx = TestContext::new();
    let test_id = ctx.str("test");
    let int_type = ctx.int_type();
    let a_sym = ctx.var("a", int_type);
    let foo_sym = ctx.var("foo", int_type);
    let bar_sym = ctx.var("bar", int_type);
    // int test(int a) {
    //     return a ? foo() : bar();  // impure ternary -> should use phi
    // }

    // Build ternary with function calls (impure)
    let foo_call = Expr::typed(
        ExprKind::Call {
            func: Box::new(Expr::var_typed(foo_sym, int_type)),
            args: vec![],
            binding: Default::default(),
            known: None,
        },
        int_type,
        test_pos(),
    );
    let bar_call = Expr::typed(
        ExprKind::Call {
            func: Box::new(Expr::var_typed(bar_sym, int_type)),
            args: vec![],
            binding: Default::default(),
            known: None,
        },
        int_type,
        test_pos(),
    );
    let ternary = Expr::typed(
        ExprKind::Conditional {
            cond: Box::new(Expr::var_typed(a_sym, int_type)),
            then_expr: Box::new(foo_call),
            else_expr: Box::new(bar_call),
            vm_sym: None,
        },
        int_type,
        test_pos(),
    );

    let func = FunctionDef {
        attrs: Default::default(),
        return_type: int_type,
        name: test_id,
        params: vec![Parameter {
            symbol: Some(a_sym),
            typ: int_type,
            vm_dims: vec![],
            discarded_dims: vec![],
        }],
        body: Stmt::Return(Some(ternary)),
        pos: test_pos(),
        is_static: false,
        storage_class: crate::types::StorageClass::empty(),
        calling_conv: crate::abi::CallingConv::default(),
        param_style: ParamStyle::Prototype,
    };
    let tu = TranslationUnit {
        items: vec![ExternalDecl::FunctionDef(func)],
    };

    let module = ctx.linearize(&tu);
    let ir = format!("{}", module.display(&ctx.types));

    // Impure ternary should use phi (for proper short-circuit evaluation)
    assert!(
        has_op(&module, &[Opcode::Phi]),
        "Impure ternary should use phi node: {}",
        ir
    );
    // Should have conditional branch
    assert!(
        has_op(&module, &[Opcode::Cbr]),
        "Impure ternary should use conditional branch: {}",
        ir
    );
    // Should NOT use select (that's for pure ternary)
    assert!(
        !has_op(&module, &[Opcode::Select]),
        "Impure ternary should NOT use select instruction: {}",
        ir
    );
}

#[test]
fn test_ternary_with_assignment_uses_phi() {
    let mut ctx = TestContext::new();
    let test_id = ctx.str("test");
    let int_type = ctx.int_type();
    let a_sym = ctx.var("a", int_type);
    let b_sym = ctx.var("b", int_type);
    // int test(int a, int b) {
    //     return a ? (b = 1) : (b = 2);  // assignment is impure
    // }

    // Build ternary with assignments (impure)
    let assign1 = Expr::typed(
        ExprKind::Assign {
            op: AssignOp::Assign,
            target: Box::new(Expr::var_typed(b_sym, int_type)),
            value: Box::new(Expr::int(1, &ctx.types)),
        },
        int_type,
        test_pos(),
    );
    let assign2 = Expr::typed(
        ExprKind::Assign {
            op: AssignOp::Assign,
            target: Box::new(Expr::var_typed(b_sym, int_type)),
            value: Box::new(Expr::int(2, &ctx.types)),
        },
        int_type,
        test_pos(),
    );
    let ternary = Expr::typed(
        ExprKind::Conditional {
            cond: Box::new(Expr::var_typed(a_sym, int_type)),
            then_expr: Box::new(assign1),
            else_expr: Box::new(assign2),
            vm_sym: None,
        },
        int_type,
        test_pos(),
    );

    let func = FunctionDef {
        attrs: Default::default(),
        return_type: int_type,
        name: test_id,
        params: vec![
            Parameter {
                symbol: Some(a_sym),
                typ: int_type,
                vm_dims: vec![],
                discarded_dims: vec![],
            },
            Parameter {
                symbol: Some(b_sym),
                typ: int_type,
                vm_dims: vec![],
                discarded_dims: vec![],
            },
        ],
        body: Stmt::Return(Some(ternary)),
        pos: test_pos(),
        is_static: false,
        storage_class: crate::types::StorageClass::empty(),
        calling_conv: crate::abi::CallingConv::default(),
        param_style: ParamStyle::Prototype,
    };
    let tu = TranslationUnit {
        items: vec![ExternalDecl::FunctionDef(func)],
    };

    let module = ctx.linearize(&tu);
    let ir = format!("{}", module.display(&ctx.types));

    // Assignment is impure, so should use phi
    assert!(
        has_op(&module, &[Opcode::Phi]),
        "Ternary with assignment should use phi: {}",
        ir
    );
    assert!(
        !has_op(&module, &[Opcode::Select]),
        "Ternary with assignment should NOT use select: {}",
        ir
    );
}

#[test]
fn test_ternary_with_post_increment_uses_phi() {
    let mut ctx = TestContext::new();
    let test_id = ctx.str("test");
    let int_type = ctx.int_type();
    let a_sym = ctx.var("a", int_type);
    let b_sym = ctx.var("b", int_type);
    // int test(int a, int b) {
    //     return a ? b++ : b--;  // post-inc/dec is impure
    // }

    // Build ternary with post-inc/dec (impure)
    let post_inc = Expr::typed(
        ExprKind::PostInc(Box::new(Expr::var_typed(b_sym, int_type))),
        int_type,
        test_pos(),
    );
    let post_dec = Expr::typed(
        ExprKind::PostDec(Box::new(Expr::var_typed(b_sym, int_type))),
        int_type,
        test_pos(),
    );
    let ternary = Expr::typed(
        ExprKind::Conditional {
            cond: Box::new(Expr::var_typed(a_sym, int_type)),
            then_expr: Box::new(post_inc),
            else_expr: Box::new(post_dec),
            vm_sym: None,
        },
        int_type,
        test_pos(),
    );

    let func = FunctionDef {
        attrs: Default::default(),
        return_type: int_type,
        name: test_id,
        params: vec![
            Parameter {
                symbol: Some(a_sym),
                typ: int_type,
                vm_dims: vec![],
                discarded_dims: vec![],
            },
            Parameter {
                symbol: Some(b_sym),
                typ: int_type,
                vm_dims: vec![],
                discarded_dims: vec![],
            },
        ],
        body: Stmt::Return(Some(ternary)),
        pos: test_pos(),
        is_static: false,
        storage_class: crate::types::StorageClass::empty(),
        calling_conv: crate::abi::CallingConv::default(),
        param_style: ParamStyle::Prototype,
    };
    let tu = TranslationUnit {
        items: vec![ExternalDecl::FunctionDef(func)],
    };

    let module = ctx.linearize(&tu);
    let ir = format!("{}", module.display(&ctx.types));

    // Post-increment/decrement is impure, so should use phi
    assert!(
        has_op(&module, &[Opcode::Phi]),
        "Ternary with post-inc/dec should use phi: {}",
        ir
    );
    assert!(
        !has_op(&module, &[Opcode::Select]),
        "Ternary with post-inc/dec should NOT use select: {}",
        ir
    );
}

// Incomplete struct type resolution, through a forward declaration.

/// Helper to linearize with a custom symbol table (for testing struct resolution)
fn test_linearize_with_symbols(
    tu: &TranslationUnit,
    symbols: &SymbolTable,
    types: &TypeTable,
    strings: &StringTable,
) -> Module {
    let target = Target::host();
    linearize(tu, symbols, types, strings, &target, Default::default())
}

#[test]
fn test_incomplete_struct_type_resolution() {
    // A typedef made through a forward reference names the tag's own type,
    // which the definition completes in place; the linearizer sees the
    // complete struct through that same type, with no lookup by tag name.
    //
    //   typedef struct foo foo_t;  // incomplete at this point
    //   struct foo { int x; int y; };  // completes the same type
    //   foo_t f = {1, 2};  // uses the complete struct's size (8 bytes), not 0
    //
    let mut ctx = TestContext::new();
    let test_id = ctx.str("test");
    let foo_tag = ctx.str("foo");
    let x_id = ctx.str("x");
    let y_id = ctx.str("y");
    let int_type = ctx.int_type();

    let incomplete_struct_type = ctx
        .types
        .intern_struct(RecordDef::incomplete(Some(foo_tag)));
    let f_sym = ctx.var("f", incomplete_struct_type);
    assert_eq!(
        ctx.types.byte_size(incomplete_struct_type),
        ByteSize::ZERO,
        "Incomplete struct should have size 0"
    );

    // The definition: struct foo { int x; int y; }
    let member = |name, offset| StructMember {
        name,
        typ: int_type,
        offset,
        bitfield: None,
        align: MemberAlign::NATURAL,
    };
    let complete_composite = RecordDef {
        tag: Some(foo_tag),
        members: vec![member(x_id, ByteSize::ZERO), member(y_id, ByteSize::new(4))],
        size: ByteSize::new(8),
        align: crate::units::Align::of_bytes(4),
        member_align: crate::units::Align::of_bytes(4),
        user_align: None,
        is_complete: true,
        transparent: false,
        reverse_order: false,
    };
    ctx.types
        .complete_struct(incomplete_struct_type, complete_composite);
    assert_eq!(
        ctx.types.byte_size(incomplete_struct_type),
        ByteSize::new(8)
    );

    // Create an initializer list: {1, 2}
    let init_list = Expr::typed_unpositioned(
        ExprKind::InitList {
            elements: vec![
                InitElement {
                    designators: vec![],
                    value: Box::new(Expr::int(1, &ctx.types)),
                },
                InitElement {
                    designators: vec![],
                    value: Box::new(Expr::int(2, &ctx.types)),
                },
            ],
        },
        incomplete_struct_type,
    );

    // Create function: void test() { foo_t f = {1, 2}; }
    // Using the incomplete struct type for the declaration
    let func = FunctionDef {
        attrs: Default::default(),
        return_type: ctx.types.void_id,
        name: test_id,
        params: vec![],
        body: Stmt::Block(vec![BlockItem::Declaration(Declaration {
            declarators: vec![InitDeclarator {
                fn_effect: Default::default(),
                cleanup: None,
                symbol_attrs: Default::default(),
                pos: Position::default(),
                symbol: f_sym,
                typ: incomplete_struct_type,
                storage_class: crate::types::StorageClass::empty(),
                init: Some(init_list),
                vla_sizes: vec![],
                explicit_align: None,
            }],
        })]),
        pos: test_pos(),
        is_static: false,
        storage_class: crate::types::StorageClass::empty(),
        calling_conv: crate::abi::CallingConv::default(),
        param_style: ParamStyle::Prototype,
    };
    let tu = TranslationUnit {
        items: vec![ExternalDecl::FunctionDef(func)],
    };

    let module = test_linearize_with_symbols(&tu, &ctx.symbols, &ctx.types, &ctx.strings);
    let ir = format!("{}", module.display(&ctx.types));

    // The IR should show stores to the struct fields at proper offsets
    assert!(
        has_op(&module, &[Opcode::Store]),
        "Struct initializer should generate store instructions. \
         This would fail if the forward reference were not completed. IR:\n{}",
        ir
    );

    // Should have at least 2 stores (one for each field: x and y)
    let store_count = ir.matches("store").count();
    assert!(
        store_count >= 2,
        "Should have at least 2 stores for struct fields (x, y), got {}: {}",
        store_count,
        ir
    );
}

/// A function's `aligned` attribute reaches the IR function the backends emit.
#[test]
fn test_function_alignment_reaches_the_ir() {
    let mut ctx = TestContext::new();
    let test_id = ctx.str("test");
    let mut func = make_simple_func(
        test_id,
        Stmt::Return(Some(Expr::int(0, &ctx.types))),
        &ctx.types,
    );
    func.attrs.align = Some(64);
    let tu = TranslationUnit {
        items: vec![ExternalDecl::FunctionDef(func)],
    };
    let module = ctx.linearize(&tu);
    assert_eq!(module.functions[0].align, Some(64));
}

/// Parse `src` and linearize it for `target`.
pub(crate) fn linearize_source(src: &str, target: &Target) -> Module {
    linearize_source_with_types(src, target).0
}

/// [`linearize_source`], also handing back the type table the module's type
/// ids index.
pub(crate) fn linearize_source_with_types(src: &str, target: &Target) -> (Module, TypeTable) {
    linearize_source_under(src, target, Default::default())
}

/// [`linearize_source_with_types`], with library builtins evaluated as
/// `policy` says.
pub(super) fn linearize_source_under(
    src: &str,
    target: &Target,
    policy: crate::parse::LibraryCallPolicy,
) -> (Module, TypeTable) {
    linearize_source_trapping(src, target, policy, true)
}

/// [`linearize_source_under`], with `-f[no-]trapping-math` as given.
pub(super) fn linearize_source_trapping(
    src: &str,
    target: &Target,
    policy: crate::parse::LibraryCallPolicy,
    trapping_math: bool,
) -> (Module, TypeTable) {
    linearize_source_with(src, target, policy, trapping_math, false)
}

/// [`linearize_source`] under `-fexceptions`.
pub(crate) fn linearize_source_eh(src: &str, target: &Target) -> Module {
    linearize_source_with(src, target, Default::default(), true, true).0
}

/// Linearize `src` for `target` with each option as given.
fn linearize_source_with(
    src: &str,
    target: &Target,
    policy: crate::parse::LibraryCallPolicy,
    trapping_math: bool,
    exceptions: bool,
) -> (Module, TypeTable) {
    let mut strings = StringTable::new();
    let mut tokenizer = crate::token::lexer::Tokenizer::new(src.as_bytes(), 0, &mut strings);
    let tokens = tokenizer.tokenize();
    let mut symbols = crate::symbol::SymbolTable::new();
    let mut types = TypeTable::new(target);
    let tu = {
        let mut parser =
            crate::parse::Parser::new(&tokens, &strings, &mut symbols, &mut types, Vec::new());
        parser.set_library_call_policy(policy);
        parser.parse_translation_unit().expect("parse")
    };
    let module = linearize(
        &tu,
        &symbols,
        &types,
        &strings,
        target,
        super::LinearizeOptions {
            debug: false,
            trapping_math,
            fp_rounding: Default::default(),
            exceptions,
            ..Default::default()
        },
    );
    (module, types)
}

/// Every instruction of the function `name` in `module`.
pub(super) fn insns_of<'m>(module: &'m Module, name: &str) -> Vec<&'m Instruction> {
    let f = module.functions.iter().find(|f| f.name == name).unwrap();
    f.blocks.iter().flat_map(|bb| bb.insns.iter()).collect()
}

/// Inlining `__builtin_va_arg_pack_len()` replaces the pseudo standing for
/// it with a constant. The inliner did that with `pseudos.retain` and never
/// rebuilt `pseudo_idx`, so every caller pseudo after the removed placeholder
/// was looked up at its neighbour's position -- `get_pseudo` answered a
/// different pseudo's kind until `prune_locals` happened to rebuild the index.
#[test]
fn test_inlining_va_arg_pack_len_keeps_the_pseudo_index() {
    let src = "extern inline __attribute__((always_inline, gnu_inline))\n\
               int count(int a, ...) { int k = a * 3; return __builtin_va_arg_pack_len() + k; }\n\
               int caller(int x) { int y = x + 1; return count(y, 1, 2, 3) + count(x) * 7 + y; }\n";
    let target = Target::host();
    let (mut module, types) = linearize_source_with_types(src, &target);
    let opt = crate::opt::Optimization::from_flag("2").unwrap();
    crate::ir::inline::run(&mut module, &types, opt);
    let caller = module
        .functions
        .iter()
        .find(|f| f.name == "caller")
        .expect("caller");
    assert!(
        caller
            .blocks
            .iter()
            .flat_map(|b| b.insns.iter())
            .all(|i| i.op != Opcode::Call),
        "count should have been inlined"
    );
    let mut errors = Vec::new();
    crate::ir::validate::check_pseudo_index(caller, &mut errors);
    assert!(errors.is_empty(), "{errors:?}");
}

/// Collapsing the inner diamond of `a && b && c` is what makes the outer one
/// recognizable, so `ifconv` has to revisit the blocks that branch to a
/// collapsed predecessor. It does so from a worklist now, not by rescanning
/// the function after every collapse; this pins that the whole chain still
/// folds to straight-line code, and that many sequential diamonds all do.
#[test]
fn test_ifconv_collapses_nested_and_sequential_diamonds() {
    let chain = |src: &str, name: &str| -> usize {
        let mut module = linearize_source(src, &Target::host());
        let func = module
            .functions
            .iter_mut()
            .find(|f| f.name == name)
            .expect("function");
        assert!(crate::ir::ifconv::run(
            func,
            &TypeTable::new(&Target::host())
        ));
        let mut errors = Vec::new();
        crate::ir::validate::check_pseudo_index(func, &mut errors);
        assert!(errors.is_empty(), "{errors:?}");
        func.blocks
            .iter()
            .flat_map(|b| b.insns.iter())
            .filter(|i| i.op == Opcode::Cbr)
            .count()
    };
    assert_eq!(
        chain(
            "int f(int a, int b, int c, int d) { return a > 0 && b > 0 && c > 0 && d > 0; }",
            "f"
        ),
        0
    );
    let many: String = (0..200)
        .map(|i| format!("  if (x > {i}) s += {};\n", i % 7))
        .collect();
    let src = format!("int g(int x) {{\n  int s = 0;\n{many}  return s;\n}}\n");
    assert_eq!(chain(&src, "g"), 0);
}

/// An `alias` declaration becomes a `SymbolAlias` -- not a definition, and
/// not an external reference, even when an ordinary redeclaration of the
/// same name follows it or the target is defined only afterwards. An alias
/// of an alias names the alias it was written against.
#[test]
fn test_alias_declarations_become_symbol_aliases() {
    let src = "extern int b[4] __attribute__((alias(\"a\")));\n\
               extern int b[4];\n\
               int a[4];\n\
               static int s;\n\
               static int t __attribute__((alias(\"s\")));\n\
               int f(void) { return 0; }\n\
               int g(void) __attribute__((alias(\"f\"), visibility(\"hidden\")));\n\
               int h(void) __attribute__((weak, alias(\"g\")));\n\
               int use(void) { return b[0] + g(); }\n";
    // An ELF target: Mach-O has no aliases, and a Darwin host would reject
    // every one of these before recording it.
    let target = Target::new(crate::target::Arch::X86_64, crate::target::Os::Linux);
    let module = linearize_source(src, &target);
    let alias = |name: &str, target: &str, is_static: bool, weak: bool, vis: Option<&str>| {
        crate::ir::SymbolAlias {
            name: name.to_string(),
            target: target.to_string(),
            form: crate::parse::ast::AliasForm::Alias,
            is_static,
            weak,
            visibility: vis.and_then(crate::token::preprocess::SymbolVisibility::from_word),
        }
    };
    assert_eq!(
        module.aliases,
        [
            alias("b", "a", false, false, None),
            alias("t", "s", true, false, None),
            alias("g", "f", false, false, Some("hidden")),
            alias("h", "g", false, true, None),
        ]
    );
    for name in ["b", "t", "g", "h"] {
        assert!(
            !module.extern_symbols.contains(name),
            "{name} is not extern"
        );
        assert!(
            !module.globals.iter().any(|g| g.name == name),
            "{name} has no storage"
        );
        assert!(
            !module.functions.iter().any(|f| f.name == name),
            "{name} has no body"
        );
    }
}

/// glibc's `libc_hidden_weak` over a function <bits/stdio.h> also gives a
/// `gnu_inline` body: the hidden asm name `__GI_g` is both that body's name
/// and an alias of `__g`, and the public `g` an alias of `__GI_g`. The body
/// emits no symbol, so the alias is what `__GI_g` names and `g` resolves
/// through it -- it was "aliased to external symbol '__GI_g'". A body with
/// no alias behind it is still an external target.
#[test]
fn test_alias_through_a_name_with_an_inline_body() {
    let src = "extern __inline __attribute__((__gnu_inline__)) int g(int x) { return x + 1; }\n\
               extern __typeof(g) g __asm__(\"__GI_g\") __attribute__((visibility(\"hidden\")));\n\
               int __g(int x) { return x + 1; }\n\
               extern __typeof(__g) g __attribute__((weak, alias(\"__g\")));\n\
               extern __typeof(g) __EI_g __asm__(\"g\");\n\
               extern __typeof(g) __EI_g __attribute__((alias(\"__GI_g\"))) __attribute__((weak));\n\
               int use(int x) { return g(x); }\n";
    let target = Target::new(crate::target::Arch::X86_64, crate::target::Os::Linux);
    let errors = crate::diag::error_count();
    let module = linearize_source(src, &target);
    assert_eq!(crate::diag::error_count(), errors, "rejected");
    let found: Vec<(&str, &str, bool, Option<&str>)> = module
        .aliases
        .iter()
        .map(|a| {
            let vis = a.visibility.map(|v| v.spelling());
            (a.name.as_str(), a.target.as_str(), a.weak, vis)
        })
        .collect();
    // `__GI_g` is hidden by its earlier declaration, as gcc makes it.
    assert_eq!(
        found,
        [
            ("__GI_g", "__g", true, Some("hidden")),
            ("g", "__GI_g", true, None)
        ]
    );

    let lone = "extern __inline __attribute__((__gnu_inline__)) int k(int x) { return x; }\n\
                int a(int) __attribute__((alias(\"k\")));\n";
    let errors = crate::diag::error_count();
    let module = linearize_source(lone, &target);
    assert!(
        crate::diag::error_count() > errors,
        "an inline body alone accepted"
    );
    assert!(module.aliases.is_empty());
}

/// An `ifunc` declaration becomes a `SymbolAlias` of the `Ifunc` form naming
/// its resolver -- not a definition, and not the resolver: a call to it is a
/// call to an external symbol, reached through the GOT, which is where the
/// binding the resolver chose is stored. An ordinary redeclaration does not
/// make it a second record.
#[test]
fn test_ifunc_declarations_become_indirect_functions() {
    use crate::parse::ast::AliasForm;
    let src = "static int impl(int x) { return x; }\n\
               static void *res(void) { return (void *)impl; }\n\
               int f(int) __attribute__((ifunc(\"res\"), visibility(\"hidden\")));\n\
               int f(int);\n\
               static int g(int) __attribute__((ifunc(\"res\")));\n\
               int use(void) { return f(1) + g(2); }\n";
    let target = Target::new(crate::target::Arch::X86_64, crate::target::Os::Linux);
    let module = linearize_source(src, &target);
    let ifunc = |name: &str, is_static: bool, vis: Option<&str>| crate::ir::SymbolAlias {
        name: name.to_string(),
        target: "res".to_string(),
        form: AliasForm::Ifunc,
        is_static,
        weak: false,
        visibility: vis.and_then(crate::token::preprocess::SymbolVisibility::from_word),
    };
    assert_eq!(
        module.aliases,
        [ifunc("f", false, Some("hidden")), ifunc("g", true, None)]
    );
    for name in ["f", "g"] {
        assert!(
            module.extern_symbols.contains(name),
            "{name} is reached via the GOT"
        );
        assert!(
            !module.functions.iter().any(|f| f.name == name),
            "{name} has no body"
        );
    }
}

/// A gnu_inline `extern inline` body followed by the real definition of the
/// same name leaves one function under that name in the module: the real
/// one, emitted. Two entries let the inliner take the first by name -- the
/// inline-only body -- while the emitted symbol was the second.
///
/// A plain `inline` gnu_inline definition after an `extern` declaration is
/// the real one too: only the definition's own `extern` makes it
/// inline-only.
#[test]
fn test_real_definition_replaces_gnu_inline_body() {
    let src = "int one(void);\nint zero(void);\n\
               extern inline __attribute__((gnu_inline)) int f(void) { return one(); }\n\
               int f(void) { return zero(); }\n\
               extern int h(void);\n\
               inline __attribute__((gnu_inline)) int h(void) { return zero(); }\n";
    for arch in [crate::target::Arch::X86_64, crate::target::Arch::Aarch64] {
        let target = Target::new(arch, crate::target::Os::Linux);
        let module = linearize_source(src, &target);
        for name in ["f", "h"] {
            let found: Vec<&Function> =
                module.functions.iter().filter(|f| f.name == name).collect();
            assert_eq!(found.len(), 1, "{arch}: one `{name}` in the module");
            let func = found[0];
            assert!(func.emit, "{arch}: `{name}` is the emitted definition");
            let callees: Vec<&str> = func
                .blocks
                .iter()
                .flat_map(|b| &b.insns)
                .filter_map(|i| i.local_callee())
                .collect();
            assert_eq!(callees, ["zero"], "{arch}: `{name}` is the real body");
        }
    }
}

/// A `static` definition after a gnu_inline `extern inline` body is the one
/// function of its name, emitted and local. A gnu_inline `extern inline`
/// body after a `static` declaration has internal linkage, so it is no
/// inline-only body: it is emitted, local, as gcc emits it.
#[test]
fn test_static_definition_after_gnu_inline_body() {
    let src = "int one(void);\nint zero(void);\n\
               extern inline __attribute__((gnu_inline)) int f(void) { return one(); }\n\
               static int f(void) { return zero(); }\n\
               static int h(void);\n\
               extern inline __attribute__((gnu_inline)) int h(void) { return zero(); }\n\
               int (*fp)(void) = f;\nint (*hp)(void) = h;\n";
    for arch in [crate::target::Arch::X86_64, crate::target::Arch::Aarch64] {
        let target = Target::new(arch, crate::target::Os::Linux);
        let module = linearize_source(src, &target);
        for name in ["f", "h"] {
            let found: Vec<&Function> =
                module.functions.iter().filter(|f| f.name == name).collect();
            assert_eq!(found.len(), 1, "{arch}: one `{name}` in the module");
            let func = found[0];
            assert!(func.emit, "{arch}: `{name}` is emitted");
            assert!(func.is_static, "{arch}: `{name}` is local");
            let callees: Vec<&str> = func
                .blocks
                .iter()
                .flat_map(|b| &b.insns)
                .filter_map(|i| i.local_callee())
                .collect();
            assert_eq!(callees, ["zero"], "{arch}: `{name}` is the static body");
        }
    }
}

/// Whether a definition is emitted, and with which linkage, follows from its
/// own specifiers whatever it returns. The storage class was read off the
/// return type, and a struct specifier names the tag's one shared type, which
/// carries none: a gnu_inline `extern inline` returning a struct, a pointer
/// to one or a typedef of one lost its `extern` and was emitted -- glibc's
/// `__cmsg_nxthdr`, defined in every object that includes `<sys/socket.h>`.
#[test]
fn test_function_storage_class_is_the_definitions_own() {
    const GNU: &str = "__attribute__((gnu_inline))";
    // (specifiers, emitted, local)
    let cases: [(String, bool, bool); 5] = [
        (format!("extern inline {GNU}"), false, false),
        (format!("inline {GNU}"), true, false),
        ("extern inline".to_string(), true, false),
        ("inline".to_string(), false, false),
        ("static inline".to_string(), true, true),
    ];
    let target = Target::new(crate::target::Arch::X86_64, crate::target::Os::Linux);
    for ret in ["int", "int *", "struct S", "struct S *", "T", "T *"] {
        for (specs, emitted, local) in &cases {
            let src = format!(
                "struct S {{ int b; }};\ntypedef struct S T;\n\
                 {specs} {ret} f(void) {{ {ret} r = {{0}}; return r; }}\n\
                 {ret} (*use)(void) = f;\n"
            );
            let module = linearize_source(&src, &target);
            let found: Vec<&Function> = module.functions.iter().filter(|f| f.name == "f").collect();
            assert_eq!(found.len(), 1, "{src}");
            assert_eq!(found[0].emit, *emitted, "emitted: {src}");
            assert_eq!(found[0].is_static, *local, "local: {src}");
        }
    }
}

/// x86-64 Linux, whose x87 `long double` holds `0x1p62L + 1.0L` exactly --
/// a test about that names the target rather than taking the host's, since
/// on an arm64 Mac `long double` is `double`.
pub(super) fn x86_64_linux() -> Target {
    Target::new(crate::target::Arch::X86_64, crate::target::Os::Linux)
}

/// A `target_clones` function becomes its versions -- local, each compiled
/// for its ISA, sharing one copy of each static local -- a resolver, and an
/// indirect function of its own name bound to the resolver. A `target`
/// function is compiled for its ISA, and its neighbours for the unit's.
#[test]
fn test_target_clones_become_versions_and_a_resolver() {
    use crate::parse::ast::AliasForm;
    use crate::target::{X86Isa, X86Simd};
    let src = "__attribute__((target_clones(\"sse4.2\", \"default\")))\n\
               int sum(int x) { static int calls; calls++; return x + calls; }\n\
               __attribute__((target(\"ssse3\"))) int t(int x) { return x; }\n\
               int plain(int x) { return sum(x); }\n";
    let target = Target::new(crate::target::Arch::X86_64, crate::target::Os::Linux);
    let module = linearize_source(src, &target);
    let func = |name: &str| {
        module
            .functions
            .iter()
            .find(|f| f.name == name)
            .unwrap_or_else(|| panic!("no {name}"))
    };
    let sse42 = X86Isa::from_flags(&["-msse4.2".to_string()]);
    assert!(func("sum.default").is_static);
    assert_eq!(func("sum.default").isa, X86Isa::default());
    assert!(func("sum.sse4_2").is_static);
    assert_eq!(func("sum.sse4_2").isa, sse42);
    assert!(!func("sum.resolver").is_static);
    assert!(func("sum.resolver").symbol_attrs.weak);
    assert_eq!(func("t").isa.simd(), X86Simd::Ssse3);
    assert_eq!(func("plain").isa, X86Isa::default());
    assert!(module.functions.iter().all(|f| f.name != "sum"));
    let alias = module.aliases.iter().find(|a| a.name == "sum").unwrap();
    assert_eq!(alias.target, "sum.resolver");
    assert_eq!(alias.form, AliasForm::Ifunc);
    assert!(module.extern_symbols.contains("sum"));
    let statics: Vec<_> = module
        .globals
        .iter()
        .filter(|g| g.name.contains("calls"))
        .collect();
    assert_eq!(statics.len(), 1, "one static shared by both versions");
}

/// A `target_clones` function's attributes divide among its symbols as gcc
/// divides them: `constructor` and `destructor`, priority and all, register
/// the default version; `section` reaches every version but the default one,
/// `used` every version and the resolver; `visibility` and `weak` go nowhere,
/// so a `hidden` function's name is exported, as gcc 13 exports it.
#[test]
fn test_target_clones_divide_attributes_as_gcc() {
    let src = "__attribute__((target_clones(\"sse4.2\", \"default\"), constructor(101), \
               destructor, used, weak, section(\".text.hot\"), visibility(\"hidden\")))\n\
               void init(void) { }\n";
    let module = linearize_source(src, &x86_64_linux());
    let func = |name: &str| {
        module
            .functions
            .iter()
            .find(|f| f.name == name)
            .unwrap_or_else(|| panic!("no {name}"))
    };
    let default = func("init.default");
    assert_eq!(default.constructor, Some(Some(101)));
    assert_eq!(default.destructor, Some(None));
    let other = func("init.sse4_2");
    assert_eq!((other.constructor, other.destructor), (None, None));
    for version in [default, other] {
        assert!(version.symbol_attrs.used, "{}", version.name);
        assert!(!version.symbol_attrs.weak, "{}", version.name);
        assert_eq!(version.symbol_attrs.visibility, None, "{}", version.name);
    }
    assert_eq!(default.symbol_attrs.section, None);
    assert_eq!(other.symbol_attrs.section.as_deref(), Some(".text.hot"));
    let resolver = func("init.resolver");
    assert!(resolver.symbol_attrs.used);
    assert_eq!((resolver.constructor, resolver.destructor), (None, None));
    let alias = module.aliases.iter().find(|a| a.name == "init").unwrap();
    assert_eq!(alias.visibility, None);
    assert!(!alias.weak);
}

/// A file-scope `extern` declaration with an initializer is an external
/// definition (C17 6.9.2p1), defined exactly once whatever declares the name
/// before or after it: a later tentative or plain declaration refers to it,
/// and after a `static` declaration it has internal linkage (6.2.2p4).
#[test]
fn test_initialized_extern_declaration_is_a_definition() {
    let src = "extern int y = 5;\nint y;\nextern int y;\nint *p = &y;\n\
               static int x;\nextern int x = 7;\n\
               int u;\nextern int u = 3;\n\
               extern const char s[] = \"hi\";\n\
               extern struct { int a, b; } pt = {1, 2};\n\
               extern _Thread_local int t = 1;\n";
    for arch in [crate::target::Arch::X86_64, crate::target::Arch::Aarch64] {
        let target = Target::new(arch, crate::target::Os::Linux);
        let module = linearize_source(src, &target);
        let only = |name: &str| {
            let found: Vec<&crate::ir::GlobalDef> =
                module.globals.iter().filter(|g| g.name == name).collect();
            assert_eq!(found.len(), 1, "{arch}: one `{name}` in the module");
            assert!(
                !module.extern_symbols.contains(name),
                "{arch}: `{name}` is defined, not external"
            );
            found[0]
        };
        for (name, value, local) in [("y", 5, false), ("x", 7, true), ("u", 3, false)] {
            let g = only(name);
            assert!(
                matches!(g.init, Initializer::Int(v) if v == value),
                "{arch}: `{name}` = {value}, got {:?}",
                g.init
            );
            assert_eq!(g.is_static, local, "{arch}: `{name}` linkage");
        }
        let s = only("s");
        assert!(
            matches!(&s.init, Initializer::String(v) if v.starts_with("hi")),
            "{arch}: `s` = \"hi\", got {:?}",
            s.init
        );
        assert!(s.is_const && !s.is_static, "{arch}: `s` is const, external");
        assert!(!only("pt").is_static, "{arch}: `pt` is external");
        let t = only("t");
        assert!(
            t.is_thread_local && !t.is_static && matches!(t.init, Initializer::Int(1)),
            "{arch}: `t` is an external thread-local = 1"
        );
        assert!(
            !module.extern_tls_symbols.contains("t"),
            "{arch}: `t` is defined"
        );
        assert!(
            matches!(only("p").init, Initializer::SymAddr(ref n) if n == "y"),
            "{arch}: `p` = &y"
        );
    }
}

/// A global's type is its object type alone, whichever declaration spelled
/// which storage class: `static int x; extern int x = 7;` reached
/// `define_global` once as `static int` and once as `extern int`, two type
/// ids for one object. Qualifiers stay -- `const` routes the object to
/// read-only data -- and a later declaration that completes the type gives
/// the global the completed one.
#[test]
fn test_global_type_is_the_object_type_alone() {
    let src = "extern int y = 5;\nint y;\nextern int y;\n\
               static int x;\nextern int x = 7;\n\
               int u;\nextern int u = 3;\n\
               static const int c;\nextern const int c = 4;\n\
               static volatile int v;\nextern volatile int v = 1;\n\
               static int a[3];\nextern int a[3] = {1, 2, 3};\n\
               static int e[];\nextern int e[3] = {1, 2, 3};\n\
               int (*q)[];\nint (*q)[3] = 0;\n\
               static int *ptr;\nextern int *ptr = &u;\n\
               static _Thread_local int t;\nextern _Thread_local int t = 2;\n\
               extern struct { int a, b; } pt = {1, 2};\n\
               int f(void) { static int n; static const int k = 3; return ++n + k; }\n";
    for arch in [crate::target::Arch::X86_64, crate::target::Arch::Aarch64] {
        let target = Target::new(arch, crate::target::Os::Linux);
        let (module, types) = linearize_source_with_types(src, &target);
        let only = |name: &str| {
            let found: Vec<&crate::ir::GlobalDef> =
                module.globals.iter().filter(|g| g.name == name).collect();
            assert_eq!(found.len(), 1, "{arch}: one `{name}` in the module");
            found[0]
        };
        let spelled = |name: &str| types.format_type(only(name).typ, None);
        for name in ["y", "x", "u"] {
            assert_eq!(spelled(name), "int", "{arch}: `{name}`");
        }
        assert_eq!(spelled("c"), "const int", "{arch}: `c`");
        assert!(only("c").is_const, "{arch}: `c` is read-only");
        assert_eq!(spelled("v"), "volatile int", "{arch}: `v`");
        assert!(!only("v").is_const, "{arch}: `v` is writable");
        assert_eq!(spelled("a"), "int[3]", "{arch}: `a`");
        assert_eq!(spelled("e"), "int[3]", "{arch}: `e` completed");
        assert_eq!(spelled("q"), "int (*)[3]", "{arch}: `q` completed");
        assert_eq!(spelled("ptr"), "int *", "{arch}: `ptr`");
        assert_eq!(spelled("t"), "int", "{arch}: `t`");
        assert!(
            only("t").is_thread_local && only("t").is_static,
            "{arch}: `t`"
        );
        assert!(
            only("x").is_static && !only("u").is_static,
            "{arch}: linkage"
        );
    }
}

/// GNU `&&a - &&b` in a static initializer is a label difference at the
/// object's width, with any constant around it folded into one addend, in
/// bytes: a `void *` difference counts bytes, and an integer added to a
/// `void *` or `char *` does too. A label cancelled against itself is the
/// constant gcc folds it to, and a function whose labels a static names is
/// marked so the inliner never copies it.
#[test]
fn test_label_difference_initializers() {
    let src = "int f(int i) {\n\
               static const int t[] = {&&a - &&a, &&b - &&a, &&b - &&a + 3};\n\
               static const short s = -(&&a - &&b) - 2;\n\
               static const long w = (&&b + 4) - &&a;\n\
               static const char c = (char *)&&a - (char *)&&b;\n\
               static const long l = (long)&&b - (long)&&a;\n\
               goto *(&&a + t[i] + s + w + c + l);\n\
               a: return 1;\n\
               b: return 2;\n\
               }\n";
    for arch in [crate::target::Arch::X86_64, crate::target::Arch::Aarch64] {
        let target = Target::new(arch, crate::target::Os::Linux);
        let module = linearize_source(src, &target);
        let init = |name: &str| {
            &module
                .globals
                .iter()
                .find(|g| g.name == name)
                .unwrap_or_else(|| panic!("{arch}: no `{name}`"))
                .init
        };
        let diff = |init: &Initializer| match init {
            Initializer::LabelDiff { end, start, addend } => (end.clone(), start.clone(), *addend),
            other => panic!("{arch}: not a label difference: {other:?}"),
        };
        let Initializer::Array {
            elem_size,
            elements,
            ..
        } = init("f.t.0")
        else {
            panic!("{arch}: `t` is an array");
        };
        assert_eq!(*elem_size, ByteSize::new(4));
        assert!(
            matches!(elements[0].1, Initializer::Int(0)),
            "{arch}: &&a - &&a"
        );
        let (b, a, k) = diff(&elements[1].1);
        assert!(
            a.starts_with(".Lf_") && b.starts_with(".Lf_") && a != b,
            "{arch}"
        );
        assert_eq!(k, 0);
        assert_eq!(diff(&elements[2].1), (b.clone(), a.clone(), 3));
        assert_eq!(diff(init("f.s.1")), (b.clone(), a.clone(), -2));
        assert_eq!(diff(init("f.w.2")), (b.clone(), a.clone(), 4));
        assert_eq!(diff(init("f.c.3")), (a.clone(), b.clone(), 0));
        assert_eq!(diff(init("f.l.4")), (b, a, 0));
        let f = module.functions.iter().find(|f| f.name == "f").unwrap();
        assert!(f.saves_label_in_static, "{arch}: `f` saves its labels");
    }
}

/// A function's `stack_protect` / `no_stack_protector` reaches its IR, where
/// the back end decides about the canary after inlining.
#[test]
fn test_stack_protect_attribute_reaches_the_function() {
    use crate::parse::ast::StackProtectAttr;
    let module = linearize_source(
        "__attribute__((stack_protect)) int p(void) { return 0; }\n\
         __attribute__((no_stack_protector)) int n(void) { return 0; }\n\
         int d(void) { return 0; }\n",
        &Target::host(),
    );
    let attr = |name: &str| {
        module
            .functions
            .iter()
            .find(|f| f.name == name)
            .unwrap()
            .stack_protect
    };
    assert_eq!(attr("p"), StackProtectAttr::Protect);
    assert_eq!(attr("n"), StackProtectAttr::Exempt);
    assert_eq!(attr("d"), StackProtectAttr::Unspecified);
}

/// A file-scope object records where it was first declared, for `-g`'s
/// `DW_TAG_variable` -- a tentative definition completed later keeps the
/// first line -- and a block-scope `static` records nothing, having no
/// file-scope DIE.
#[test]
fn test_file_scope_objects_record_their_declaration() {
    let src = "int a;\n\nstatic int b = 1;\nint a = 2;\nint f(void) { static int c; return c; }\n";
    let module = linearize_source(src, &Target::host());
    let line = |name: &str| {
        module
            .globals
            .iter()
            .find(|g| g.name == name || g.name.contains(&format!("{name}.")))
            .unwrap_or_else(|| panic!("no global {name}"))
            .decl_pos
            .map(|p| p.line)
    };
    assert_eq!(line("a"), Some(1));
    assert_eq!(line("b"), Some(3));
    assert_eq!(line("c"), None);
}

/// The line table numbers files, not preprocessor streams: a header
/// included twice is one `.file`, and a synthetic stream -- the predefined
/// macros, the command-line `-D`s -- is none.
#[test]
fn test_source_files_number_each_file_once() {
    let names = [
        "t.c",
        "<built-in>",
        "h.h",
        "",
        "g.h",
        "h.h",
        "<command-line>",
    ];
    let files = SourceFiles::from_stream_names(names.iter().map(|n| n.to_string()));
    assert_eq!(files.paths, ["t.c", "h.h", "g.h"]);
    let numbered: Vec<Option<u32>> = (0..names.len() as u32 + 1)
        .map(|s| files.file_of(s))
        .collect();
    assert_eq!(
        numbered,
        [Some(1), None, Some(2), None, Some(3), Some(2), None, None]
    );
}

#[test]
fn test_vla_pointer_to_pointer_sizeof_emits_multiply() {
    let src = "unsigned long f(int n, int (**row)[n]) { return sizeof **row; }\n";
    let module = linearize_source(src, &Target::host());
    let insns = insns_of(&module, "f");
    assert!(
        insns.iter().any(|i| i.op == Opcode::Mul),
        "sizeof **row on int (**row)[n] should multiply runtime extent n by sizeof(int), got: {:?}",
        insns.iter().map(|i| i.op).collect::<Vec<_>>()
    );
}

#[test]
fn test_knr_float_with_prototype_does_not_narrow_from_double() {
    let src = "\
float with_proto(float a);
float with_proto(a) float a; { return a; }
float without_proto(a) float a; { return a; }
float with_double_proto(double a);
float with_double_proto(a) float a; { return a; }
";
    for target in Target::all_supported() {
        let module = linearize_source(src, &target);
        assert!(
            !insns_of(&module, "with_proto")
                .iter()
                .any(|i| i.op == Opcode::FCvtF),
            "{target:?}: prototyped K&R float parameter should arrive as float, not double"
        );
        assert!(
            insns_of(&module, "without_proto")
                .iter()
                .any(|i| i.op == Opcode::FCvtF),
            "{target:?}: unprototyped K&R float parameter should narrow from double"
        );
        assert!(
            insns_of(&module, "with_double_proto")
                .iter()
                .any(|i| i.op == Opcode::FCvtF),
            "{target:?}: K&R float parameter matching a double prototype should narrow from double"
        );
    }
}

#[test]
fn test_linearize_core_constructs_across_all_supported_targets() {
    let src = r#"
struct Pair { int a; long b; };
struct Bits { int s : 5; unsigned u : 11; };

long sum_pair(struct Pair p) { return p.a + p.b; }
int read_bits(struct Bits b) { return b.s + (int)b.u; }
long double ld_add(long double a, long double b) { return a + b; }
double _Complex c_add(double _Complex a, double _Complex b) { return a + b; }
int dispatch(int x) {
    switch (x) {
    case 0: return 10;
    case 1: return 20;
    case 2: return 30;
    default: return -1;
    }
}
int atomic_inc(_Atomic int *p) { return __c11_atomic_fetch_add(p, 1, 5); }
"#;
    for target in Target::all_supported() {
        let module = linearize_source(src, &target);
        assert_eq!(module.functions.len(), 6, "{target:?}");
        for func in &module.functions {
            assert!(
                !func.blocks.is_empty(),
                "{target:?}: empty function {}",
                func.name
            );
        }
        // long double is IEEE binary64 (64-bit) on Apple ARM64 vs >64-bit elsewhere
        let ld_fadd = insns_of(&module, "ld_add")
            .into_iter()
            .find(|i| i.op == Opcode::FAdd)
            .unwrap_or_else(|| panic!("{target:?}: ld_add missing FAdd"));
        if target.arch == crate::target::Arch::Aarch64 && target.os == crate::target::Os::MacOS {
            assert_eq!(ld_fadd.size, Bits::new(64), "{target:?}");
        } else {
            assert!(
                ld_fadd.size > Bits::new(64),
                "{target:?}: {:?}",
                ld_fadd.size
            );
        }
        // Complex double addition lowers to two FAdd instructions (real + imag)
        let c_fadds = insns_of(&module, "c_add")
            .into_iter()
            .filter(|i| i.op == Opcode::FAdd)
            .count();
        assert_eq!(c_fadds, 2, "{target:?}: expected 2 FAdds for complex add");
        // Switch lowers to Opcode::Switch
        assert!(
            insns_of(&module, "dispatch")
                .iter()
                .any(|i| i.op == Opcode::Switch),
            "{target:?}: dispatch missing Switch"
        );
        // C11 atomic fetch-add lowers to Opcode::AtomicFetchAdd
        assert!(
            insns_of(&module, "atomic_inc")
                .iter()
                .any(|i| i.op == Opcode::AtomicFetchAdd),
            "{target:?}: atomic_inc missing AtomicFetchAdd"
        );
    }
}

#[test]
fn fenv_access_is_local_to_definitions_and_survives_inlining() {
    use crate::float::FpRounding::{Dynamic, ToNearest};
    use crate::token::preprocess::{extract_pragma_directives, preprocess_collecting};
    let src = br#"
#pragma STDC FENV_ACCESS ON
static inline __attribute__((always_inline)) double add(double x) { return x + 0x1p-54; }
#pragma STDC FENV_ACCESS OFF
double caller(void) { return add(1.0); }
void nested(void) {
    {
        _Pragma("STDC FENV_ACCESS ON")
        double x = 0.1;
    }
}
void next(void) {}
#pragma STDC FENV_ACCESS ON
#pragma STDC FENV_ACCESS DEFAULT
void reset(void) {}
"#;
    let target = Target::host();
    let mut strings = StringTable::new();
    let tokens = crate::token::lexer::Tokenizer::new(src, 0, &mut strings).tokenize();
    let (mut tokens, _) =
        preprocess_collecting(tokens, &target, &mut strings, "fenv.c", &Default::default());
    let pragmas = extract_pragma_directives(&mut tokens);
    let mut symbols = SymbolTable::new();
    let mut types = TypeTable::new(&target);
    let ast = crate::parse::Parser::new(&tokens, &strings, &mut symbols, &mut types, pragmas)
        .parse_translation_unit()
        .unwrap();
    let mut module = linearize(
        &ast,
        &symbols,
        &types,
        &strings,
        &target,
        Default::default(),
    );
    let modes: Vec<_> = module
        .functions
        .iter()
        .map(|f| (f.name.as_str(), f.fp_rounding))
        .collect();
    assert_eq!(
        modes,
        [
            ("add", Dynamic),
            ("caller", ToNearest),
            ("nested", Dynamic),
            ("next", ToNearest),
            ("reset", ToNearest)
        ]
    );
    let opt = crate::opt::Optimization::from_flag("2").unwrap();
    crate::opt::optimize_module(&mut module, &types, opt, &target);
    let caller = module
        .functions
        .iter()
        .find(|f| f.name == "caller")
        .unwrap();
    assert_eq!(caller.fp_rounding, Dynamic);
}
