//
// Copyright (c) 2025-2026 Jeff Garzik
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//
// Declaration constraints: linkage (C17 6.2.2), redeclaration in one scope
// (6.7p3), one definition (6.9p3, p5), tags (6.7.2.3), storage-class and
// function specifiers (6.7.1, 6.7.4, 6.9p2), and the types a declarator may
// derive (6.7.3p2, 6.7.6.3p1). Every rejection here once compiled, most of
// them silently: the duplicate definitions were caught only by the assembler,
// and a block-scope redeclaration simply bound nothing.
//

use posixutils_cc::test_compile::{
    compile, compile_accepted, compile_expect_error, compile_expect_no_diagnostic,
    compile_expect_ok, compile_expect_warning,
};

/// Each case must be rejected with a diagnostic naming the given text.
fn rejects(cases: &[(&str, &str, &str)]) {
    for (name, src, expected) in cases {
        compile_expect_error(name, src, expected);
    }
}

#[test]
fn redefinitions_are_rejected() {
    rejects(&[
        (
            "rd_block",
            "int f(void) { int x = 1; int x = 2; return x; }\n",
            "redefinition of 'x'",
        ),
        (
            "rd_block_static",
            "void f(void) { static int s; static int s; }\n",
            "redeclaration of 's' with no linkage",
        ),
        (
            "rd_param",
            "void f(int a) { int a; }\n",
            "'a' redeclared as different kind of symbol",
        ),
        (
            "rd_object",
            "int i = 1;\nint i = 2;\n",
            "redefinition of 'i'",
        ),
        (
            "rd_function",
            "void f(void) {}\nvoid f(void) {}\n",
            "redefinition of 'f'",
        ),
        (
            "rd_extern_then_two",
            "extern int k;\nint k = 1;\nint k = 2;\n",
            "redefinition of 'k'",
        ),
    ]);
}

#[test]
fn linkage_conflicts_are_rejected() {
    rejects(&[
        (
            "lk_static_after_plain",
            "int i;\nstatic int i;\n",
            "static declaration of 'i' follows non-static declaration",
        ),
        (
            "lk_static_after_extern",
            "extern int i;\nstatic int i;\n",
            "static declaration of 'i' follows non-static declaration",
        ),
        (
            "lk_static_fn_after",
            "void f(void);\nstatic void f(void) {}\n",
            "static declaration of 'f' follows non-static declaration",
        ),
        (
            "lk_plain_after_static",
            "static int j;\nint j;\n",
            "non-static declaration of 'j' follows static declaration",
        ),
        (
            "lk_extern_after_local",
            "void f(void) { int y; extern int y; }\n",
            "extern declaration of 'y' follows declaration with no linkage",
        ),
        (
            "lk_local_after_extern",
            "void f(void) { extern int y; int y; }\n",
            "declaration of 'y' with no linkage follows extern declaration",
        ),
        (
            "lk_block_static_fn",
            "void f(void) { static void g(void); }\n",
            "invalid storage class for function 'g'",
        ),
    ]);
}

/// Every declaration of one entity has a compatible type (6.2.7p2), in
/// whatever scope it is written.
#[test]
fn types_agree_across_scopes() {
    rejects(&[
        (
            "ty_block_vs_file",
            "int x;\nvoid f(void) { extern long x; }\n",
            "conflicting types for 'x'",
        ),
        (
            "ty_block_vs_block",
            "void f(void) { extern int x; }\nvoid g(void) { extern long x; }\n",
            "conflicting types for 'x'",
        ),
    ]);
}

#[test]
fn tags_are_declared_once_and_of_one_kind() {
    rejects(&[
        (
            "tag_struct_redef",
            "struct S { int x; };\nstruct S { long y; };\n",
            "redefinition of 'struct S'",
        ),
        (
            "tag_enum_redef",
            "enum E { A };\nenum E { B };\n",
            "redeclaration of 'enum E'",
        ),
        (
            "tag_kind",
            "struct S;\nunion S *p;\n",
            "'S' defined as wrong kind of tag",
        ),
        (
            "tag_kind_def",
            "struct S { int a; };\nunion S { int a; };\n",
            "'S' defined as wrong kind of tag",
        ),
        (
            "tag_kind_enum",
            "struct T { int a; };\nenum T e;\n",
            "'T' defined as wrong kind of tag",
        ),
    ]);
    // An inner scope's tag is a new one.
    compile_expect_ok(
        "tag_shadow",
        "struct S { int x; };\nvoid f(void) { struct S { long y; } s; union U { int a; } u; (void)s; (void)u; }\n",
    );
}

#[test]
fn storage_classes_where_they_belong() {
    rejects(&[
        (
            "sc_tl_function",
            "_Thread_local void f(void);\n",
            "invalid storage class for function 'f'",
        ),
        (
            "sc_tl_typedef",
            "typedef _Thread_local int T;\n",
            "_Thread_local cannot be combined with typedef",
        ),
        (
            "sc_tl_block",
            "void f(void) { _Thread_local int d; (void)d; }\n",
            "function-scope 'd' implicitly auto and declared '_Thread_local'",
        ),
        (
            "sc_register_file",
            "register int x;\n",
            "register name not specified for 'x'",
        ),
        (
            "sc_auto_file",
            "auto int x;\n",
            "file-scope declaration of 'x' specifies 'auto'",
        ),
        (
            "sc_for_typedef",
            "void f(void) { for (typedef int T;;) break; }\n",
            "declaration of non-variable 'T' in 'for' loop initial declaration",
        ),
        (
            "sc_for_struct",
            "void f(void) { for (struct S { int a; } s = {0};;) break; }\n",
            "'struct S' declared in 'for' loop initial declaration",
        ),
        // C17 6.8.5p3: a function is not an object, however its type is
        // spelled -- a declarator, a parenthesized one, a typedef, or an old
        // style list -- nor is an enumeration constant.
        (
            "sc_for_function",
            "void f(void) { for (int g(void);;) break; }\n",
            "declaration of non-variable 'g' in 'for' loop initial declaration",
        ),
        (
            "sc_for_function_second",
            "void f(void) { for (int a = 0, g(void);;) break; }\n",
            "declaration of non-variable 'g' in 'for' loop initial declaration",
        ),
        (
            "sc_for_function_paren",
            "void f(void) { for (int (g)(void);;) break; }\n",
            "declaration of non-variable 'g' in 'for' loop initial declaration",
        ),
        (
            "sc_for_function_typedef",
            "typedef int F(void);\nvoid f(void) { for (F g;;) break; }\n",
            "declaration of non-variable 'g' in 'for' loop initial declaration",
        ),
        (
            "sc_for_function_knr",
            "void f(void) { for (int g();;) break; }\n",
            "declaration of non-variable 'g' in 'for' loop initial declaration",
        ),
        (
            "sc_for_enumerator",
            "void f(void) { for (enum { A, B } e = A;;) break; }\n",
            "declaration of non-variable 'B' in 'for' loop initial declaration",
        ),
        (
            "vm_typedef_redef",
            "void f(int n) { typedef int T[n]; typedef int T[n]; }\n",
            "redefinition of typedef 'T' with variably modified type",
        ),
    ]);
    compile_expect_ok(
        "sc_ok",
        "struct P { int q; };\n\
         void f(int n) { static _Thread_local int a; extern _Thread_local int b; \
         for (struct P *p = 0; p; ) break; (void)a; (void)n; }\n",
    );
    // A pointer to a function, an array of them, and an object of an
    // untagged type are all objects.
    compile_expect_ok(
        "sc_for_objects_ok",
        "int g(void) { return 0; }\n\
         int f(void) { int r = 0; \
         for (int (*p)(void) = g, (*q[1])(void) = { g }; r < 1; r++) r += p() + q[0](); \
         for (struct { int x; } s = { 1 }; s.x; s.x--) r++; \
         for (register int i = 0, j = 1; i < j; i++) r++; return r; }\n",
    );
    // gcc's global register variable names its register, and is accepted.
    // In %r11, the back end's own scratch register, c17 refuses it
    // (`global_register_holds`).
    if cfg!(target_arch = "x86_64") {
        compile_expect_ok(
            "sc_global_register",
            "register unsigned int reg __asm(\"r14\");\nunsigned f(void) { return reg; }\n",
        );
        compile_expect_error(
            "sc_global_register_r11",
            "register unsigned int reg __asm(\"r11\");\nunsigned f(void) { return reg; }\n",
            "global register variable 'reg' in 'r11' is not supported",
        );
    }
    for (name, src, expected) in [
        (
            "sc_inline_object",
            "inline int x;\n",
            "variable 'x' declared 'inline'",
        ),
        (
            "sc_noreturn_object",
            "_Noreturn int x;\n",
            "variable 'x' declared '_Noreturn'",
        ),
        (
            "sc_inline_main",
            "inline int main(void) { return 0; }\n",
            "cannot inline function 'main'",
        ),
        (
            "sc_static_incomplete",
            "static int a[];\n",
            "array 'a' assumed to have one element",
        ),
        (
            "sc_unnamed_struct",
            "struct { int a; };\n",
            "unnamed struct/union that defines no instances",
        ),
    ] {
        compile_expect_warning(name, src, expected);
    }
}

#[test]
fn derived_types_c_forbids() {
    rejects(&[
        (
            "dt_returns_array",
            "typedef int A[3];\nA f(void);\n",
            "'f' declared as function returning an array",
        ),
        (
            "dt_returns_function",
            "typedef int F(void);\nF f(void);\n",
            "'f' declared as function returning a function",
        ),
        (
            "dt_restrict_int",
            "restrict int x;\n",
            "invalid use of 'restrict'",
        ),
        (
            "dt_restrict_fnptr",
            "void (* restrict fp)(void);\n",
            "invalid use of 'restrict'",
        ),
        (
            "dt_restrict_typedef",
            "typedef int T;\nrestrict T y;\n",
            "invalid use of 'restrict'",
        ),
        (
            "dt_restrict_param",
            "void f(restrict int x);\n",
            "invalid use of 'restrict'",
        ),
    ]);
    compile_expect_ok(
        "dt_ok",
        "int * restrict p;\nvoid f(int * restrict q, const char * restrict s);\n\
         typedef int *IP;\nrestrict IP r;\nint (*fp(void))[3];\nint (*gp(void))(void);\n",
    );
}

/// `[*]` belongs to a prototype only; a definition's parameters are in its
/// block's scope (C17 6.7.6.2p4). A nested prototype -- a parameter that is
/// a pointer to a function -- may still use it.
#[test]
fn star_array_only_in_prototypes() {
    compile_expect_error(
        "star_in_definition",
        "void g(int n, int a[*]) { (void)n; (void)a; }\n",
        "'[*]' not allowed in other than function prototype scope",
    );
    compile_expect_ok(
        "star_in_prototype",
        "void h(int n, int a[*]);\nvoid h(int n, int a[n]) { (void)a; }\n\
         void k(void (*cb)(int n, int a[*])) { (void)cb; }\n",
    );
    // A function returning a function pointer: its own parameters are the
    // inner list, and the return type's list is a prototype.
    compile_expect_ok(
        "star_in_returned_prototype",
        "void (*fp(int x))(int n, int a[*]) { (void)x; return 0; }\n",
    );
    compile_expect_error(
        "star_in_definition_returning_fn_ptr",
        "void (*fq(int n, int a[*]))(int) { (void)n; (void)a; return 0; }\n",
        "'[*]' not allowed in other than function prototype scope",
    );
}

/// A tag first declared in a parameter list has prototype scope, so nothing
/// outside can name the same type. gcc warns.
#[test]
fn tag_declared_in_a_parameter_list_warns() {
    for (name, src, expected) in [
        (
            "tag_param_struct",
            "void f(struct S *p);\n",
            "'struct S' declared inside parameter list will not be visible",
        ),
        (
            "tag_param_anon",
            "void q(struct { int a; } *p);\n",
            "anonymous struct declared inside parameter list",
        ),
        (
            "tag_param_enum",
            "void r(enum E { A } e);\n",
            "'enum E' declared inside parameter list",
        ),
    ] {
        compile_expect_warning(name, src, expected);
    }
    // Declared first, it is the file's tag, and there is nothing to say.
    compile_expect_ok("tag_param_visible", "struct T;\nvoid m(struct T *p);\n");
    // So is a tag inside its own member list (C17 6.2.1p7).
    compile_expect_no_diagnostic(
        "tag_param_own_members",
        "struct P { void (*fn)(struct P *); };\n\
         union U { int (*cmp)(const union U *, const union U *); };\n",
        "parameter list",
    );
}

/// What these rules must keep accepting.
#[test]
fn declarations_that_stay_legal() {
    // A GNU inline-only body emits nothing, so the real one may join it.
    compile_expect_ok(
        "decl_gnu_inline_then_real",
        "extern inline __attribute__((gnu_inline)) int f(void) { return 1; }\n\
         int f(void) { return 2; }\n",
    );
}

/// The other order is a redefinition in gcc: once the real body is in,
/// an inline-only body of the same name is a second definition.
#[test]
fn real_definition_then_gnu_inline_body_is_a_redefinition() {
    compile_expect_error(
        "decl_real_then_gnu_inline",
        "int g(void) { return 0; }\n\
         extern inline __attribute__((gnu_inline)) int g(void) { return 2; }\n",
        "redefinition of 'g'",
    );
}

/// Only the real definition may follow an inline-only body: a second
/// inline-only body is a redefinition in gcc too.
#[test]
fn two_gnu_inline_bodies_are_a_redefinition() {
    compile_expect_error(
        "decl_two_gnu_inline",
        "extern inline __attribute__((gnu_inline)) int g(void) { return 1; }\n\
         extern inline __attribute__((gnu_inline)) int g(void) { return 1; }\n",
        "redefinition of 'g'",
    );
}

/// `static` and qualifiers in `[ ]` qualify the parameter's own array type,
/// however its name is parenthesized; through a pointer they do not.
#[test]
fn static_array_parameter_with_parenthesized_name() {
    compile_expect_error(
        "static_param_through_pointer",
        "void f(int (*a)[static 3]) { (void)a; }\n",
        "static or type qualifiers in non-parameter array declarator",
    );
    // gcc's: an attribute in the parentheses makes them a declarator.
    compile_expect_error(
        "static_param_attributed_group",
        "void f(int (__attribute__((unused)) a)[static 3]) { (void)a; }\n",
        "static or type qualifiers in non-parameter array declarator",
    );
}

/// C17 6.9.2p2: a file-scope array declared without an extent is judged at
/// the end of the unit. Completed by a later declaration it is that size,
/// silently; still incomplete, it has one element and gcc's warning, once.
/// The completed array's storage was the incomplete declaration's eight
/// bytes, so `a[2]` overlapped the next object.
#[test]
fn tentative_array_completed_later_in_the_unit() {
    compile_expect_no_diagnostic(
        "tentative_array_completed",
        "static int a[];\nstatic int a[3] = {1, 2, 3};\nint *g(void) { return a; }\n",
        "assumed to have one element",
    );
    compile_expect_warning(
        "tentative_array_static",
        "static int a[];\nint *g(void) { return a; }\n",
        "array 'a' assumed to have one element",
    );
    compile_expect_warning(
        "tentative_array_external",
        "int a[];\nint *g(void) { return a; }\n",
        "array 'a' assumed to have one element",
    );
    // A block-scope `extern` names the same object: written before the
    // definition, its extent is the object's; after it, too late.
    compile_expect_error(
        "tentative_array_block_extern_late",
        "int a[];\nint *g(void) { extern int a[5]; return a; }\n",
        "type of array 'a' completed incompatibly with implicit initialization",
    );
}

/// Which registers a file-scope register variable may name, on both
/// targets, and what each draws. gcc takes any general register, warning
/// "call-clobbered register used for global register variable" for one a
/// call may clobber; c17 takes each one its generated code leaves to the
/// allocator, with gcc's warning, and refuses the rest -- the scratch
/// registers, and those an instruction writes on its own (a division's
/// `%rax`/`%rdx`, a shift's `%rcx`, an atomic's `%r8`/`%r9`, aarch64's
/// `x8`). The frame pointer, which every c17 function keeps, takes gcc's
/// error for a function that needs one -- at the first function, once -- and
/// a unit that defines none compiles.
#[test]
fn global_register_holds() {
    const WARN: &str = "call-clobbered register used for global register variable";
    // Per target: the registers taken quietly, with the warning, refused.
    type Holds<'a> = (&'a str, &'a [&'a str], &'a [&'a str], &'a [&'a str]);
    let cases: &[Holds] = &[
        (
            "x86_64-unknown-linux-gnu",
            &["rsp", "rbx", "r12", "r13", "r14", "r15", "ebx"],
            &["rsi", "rdi", "esi"],
            &["rax", "rcx", "rdx", "r8", "r9", "r10", "r11", "eax"],
        ),
        (
            "aarch64-unknown-linux-gnu",
            &["sp", "x19", "x28", "w19"],
            &["x0", "x5", "x7", "x12", "x14", "w3"],
            &["x8", "x9", "x11", "x15", "x16", "x17", "x30"],
        ),
    ];
    for &(triple, quiet, warned, refused) in cases {
        let target = format!("--target={triple}");
        let src = |reg: &str| {
            format!("register long g asm(\"{reg}\");\nlong f(long a) {{ return a + g; }}\n")
        };
        for reg in quiet {
            let stderr = compile_accepted("global_reg_quiet", &src(reg), &[&target]);
            assert!(!stderr.contains("warning"), "{triple} {reg}:\n{stderr}");
        }
        for reg in warned {
            let stderr = compile_accepted("global_reg_warned", &src(reg), &[&target]);
            assert!(stderr.contains(WARN), "{triple} {reg}:\n{stderr}");
        }
        for reg in refused {
            let run = compile("global_reg_refused", &src(reg), &[&target]);
            assert!(
                !run.success
                    && run.stderr.contains(&format!(
                        "global register variable 'g' in '{reg}' is not supported"
                    )),
                "{triple} {reg}:\n{}",
                run.stderr
            );
        }
    }
    for (triple, fp) in [
        ("x86_64-unknown-linux-gnu", "rbp"),
        ("aarch64-unknown-linux-gnu", "x29"),
    ] {
        let target = format!("--target={triple}");
        let decl = format!("register long g asm(\"{fp}\");\n");
        let src = format!("long f(long a) {{ return a; }}\n{decl}long h(void) {{ return g; }}\n");
        let run = compile("global_reg_fp", &src, &[&target]);
        assert!(!run.success, "{triple}:\n{}", run.stderr);
        assert_eq!(
            run.stderr
                .matches("frame pointer required, but reserved")
                .count(),
            1,
            "{triple}:\n{}",
            run.stderr
        );
        assert!(
            run.stderr.contains(":1:"),
            "{triple}: at f:\n{}",
            run.stderr
        );
        compile_accepted("global_reg_fp_alone", &decl, &[&target]);
    }
}
