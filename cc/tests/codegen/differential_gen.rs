//
// Copyright (c) 2026 Jeff Garzik
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//
// Deterministic generative differential test layer (TEST-1):
//
//   1. UB-free integer expressions (c17 -O0/-O2 vs host compiler, plus aarch64)
//   2. Floating-point conversions and comparisons (bit-exact vs host compiler)
//   3. Cross-ABI signatures (plain + variadic across narrow ints, __int128,
//      _Complex, empty structs, small structs, HFAs, and large structs) via
//      `interop_host` (c17/c17, gcc/c17, clang/c17 with gcc-vs-clang control)
//      and `interop_aarch64`
//   4. Pinned-register inline-asm regalloc stress under `C17_VERIFY_REGALLOC=1`
//      on both x86-64 and aarch64 at -O0 and -O2
//

use std::fmt::Write;

use crate::common::{
    assert_matches_host_cc, compile_and_run_aarch64, interop_aarch64, interop_host, run_c17,
};

/// Minimal deterministic PRNG (xorshift64*) so every test seed is reproducible.
struct Rng(u64);

impl Rng {
    fn new(seed: u64) -> Self {
        Self(seed.max(1))
    }

    fn next_u64(&mut self) -> u64 {
        let mut x = self.0;
        x ^= x >> 12;
        x ^= x << 25;
        x ^= x >> 27;
        self.0 = x;
        x.wrapping_mul(0x2545_F491_4F6C_DD1D)
    }

    fn range(&mut self, bound: usize) -> usize {
        (self.next_u64() as usize) % bound
    }
}

// ============================================================================
// 1. UB-free integer expression differential generator
// ============================================================================

fn gen_u64_expr(rng: &mut Rng, depth: usize, nvars: usize) -> String {
    if depth == 0 {
        return match rng.range(6) {
            0 => format!("v{}", rng.range(nvars)),
            1 => format!("(uint64_t)(int8_t)v{}", rng.range(nvars)),
            2 => format!("(uint64_t)(uint8_t)v{}", rng.range(nvars)),
            3 => format!("(uint64_t)(int16_t)v{}", rng.range(nvars)),
            4 => format!("(uint64_t)(int32_t)v{}", rng.range(nvars)),
            _ => {
                let c = match rng.range(6) {
                    0 => 0u64,
                    1 => 1,
                    2 => 7,
                    3 => 0xFF,
                    4 => 0xFFFF_FFFF,
                    _ => rng.next_u64() & 0xFFFF,
                };
                format!("{c}ULL")
            }
        };
    }
    let a = gen_u64_expr(rng, depth - 1, nvars);
    let b = gen_u64_expr(rng, depth - 1, nvars);
    match rng.range(13) {
        0 => format!("({a} + {b})"),
        1 => format!("({a} - {b})"),
        2 => format!("({a} * {b})"),
        3 => format!("({a} ^ {b})"),
        4 => format!("({a} & {b})"),
        5 => format!("({a} | {b})"),
        6 => format!("({a} << ({b} & 63U))"),
        7 => format!("({a} >> ({b} & 63U))"),
        8 => format!("safe_udiv64({a}, {b})"),
        9 => format!("safe_umod64({a}, {b})"),
        10 => format!("(uint64_t)safe_sdiv32((int32_t){a}, (int32_t){b})"),
        11 => format!("(uint64_t)safe_smod32((int32_t){a}, (int32_t){b})"),
        _ => {
            let cmp = ["<", "<=", ">", ">=", "==", "!="][rng.range(6)];
            let c = gen_u64_expr(rng, 0, nvars);
            format!("((({a}) {cmp} ({b})) ? ({c}) : (~({a})))")
        }
    }
}

fn generate_int_diff_program(seed: u64, nfuncs: usize) -> String {
    let mut rng = Rng::new(seed);
    let mut src = String::from(
        "#include <stdint.h>\n\
         #include <stdio.h>\n\
         static uint64_t safe_udiv64(uint64_t a, uint64_t b) { return b ? a / b : a; }\n\
         static uint64_t safe_umod64(uint64_t a, uint64_t b) { return b ? a % b : a; }\n\
         static int32_t safe_sdiv32(int32_t a, int32_t b) {\n\
             if (b == 0 || (a == (-2147483647 - 1) && b == -1)) return a;\n\
             return a / b;\n\
         }\n\
         static int32_t safe_smod32(int32_t a, int32_t b) {\n\
             if (b == 0 || (a == (-2147483647 - 1) && b == -1)) return 0;\n\
             return a % b;\n\
         }\n",
    );

    for f in 0..nfuncs {
        let _ = writeln!(
            src,
            "__attribute__((noinline)) static uint64_t fn_{f}(uint64_t v0, uint64_t v1, uint64_t v2, uint64_t v3) {{"
        );
        let _ = writeln!(src, "    uint64_t acc = v0 ^ 0x9e3779b97f4a7c15ULL;");
        for step in 0..4 {
            let expr = gen_u64_expr(&mut rng, 2, 4);
            let _ = writeln!(src, "    uint64_t t{step} = {expr};");
            let _ = writeln!(src, "    acc = (acc * 1315423911ULL) ^ t{step};");
            let _ = writeln!(src, "    v{} ^= t{step};", step % 4);
        }
        let _ = writeln!(src, "    return acc;");
        let _ = writeln!(src, "}}");
    }

    src.push_str(
        "int main(void) {\n\
             uint64_t s = 0x123456789abcdef0ULL;\n",
    );
    for f in 0..nfuncs {
        let a = rng.next_u64();
        let b = rng.next_u64();
        let c = rng.next_u64();
        let d = rng.next_u64();
        let _ = writeln!(
            src,
            "    s ^= fn_{f}(0x{a:016x}ULL ^ s, 0x{b:016x}ULL, 0x{c:016x}ULL, 0x{d:016x}ULL);"
        );
    }
    src.push_str(
        "    printf(\"%016llx\\n\", (unsigned long long)s);\n\
             return 0;\n\
         }\n",
    );
    src
}

#[test]
fn diff_gen_ub_free_int_expressions() {
    let src = generate_int_diff_program(0xC17_1001, 40);
    assert_matches_host_cc("diff_gen_int_o0", &src, "-O0");
    assert_matches_host_cc("diff_gen_int_o2", &src, "-O2");

    // Also verify self-consistency on aarch64 (exit 0 when -O0 and -O2 run cleanly).
    let a64_src = src.replace(
        "printf(\"%016llx\\n\", (unsigned long long)s);",
        "if (s == 0) return 1;",
    );
    for opt in ["-O0", "-O2"] {
        if let Some(code) = compile_and_run_aarch64("diff_gen_int_a64", &a64_src, opt) {
            assert_eq!(code, 0, "aarch64 {opt} failed");
        }
    }
}

// ============================================================================
// 2. Floating-point conversions and comparisons differential generator
// ============================================================================

#[test]
fn diff_gen_fp_conversions_and_comparisons() {
    let src = r#"
#include <stdint.h>
#include <stdio.h>
#include <string.h>

static uint32_t fbits(float x) {
    uint32_t u;
    memcpy(&u, &x, sizeof u);
    /* Canonicalize NaN payload so quiet NaN bit patterns agree across compilers. */
    if ((u & 0x7f800000u) == 0x7f800000u && (u & 0x007fffffu) != 0) return 0x7fc00000u;
    return u;
}

static uint64_t dbits(double x) {
    uint64_t u;
    memcpy(&u, &x, sizeof u);
    if ((u & 0x7ff0000000000000ULL) == 0x7ff0000000000000ULL && (u & 0x000fffffffffffffULL) != 0)
        return 0x7ff8000000000000ULL;
    return u;
}

__attribute__((noinline)) static uint64_t check_cmp_f(float a, float b) {
    uint64_t m = 0;
    m |= (uint64_t)(a == b) << 0;
    m |= (uint64_t)(a != b) << 1;
    m |= (uint64_t)(a <  b) << 2;
    m |= (uint64_t)(a <= b) << 3;
    m |= (uint64_t)(a >  b) << 4;
    m |= (uint64_t)(a >= b) << 5;
    m |= (uint64_t)__builtin_isunordered(a, b) << 6;
    m |= (uint64_t)__builtin_isless(a, b) << 7;
    m |= (uint64_t)__builtin_islessequal(a, b) << 8;
    m |= (uint64_t)__builtin_isgreater(a, b) << 9;
    m |= (uint64_t)__builtin_isgreaterequal(a, b) << 10;
    m |= (uint64_t)__builtin_islessgreater(a, b) << 11;
    return m;
}

__attribute__((noinline)) static uint64_t check_cmp_d(double a, double b) {
    uint64_t m = 0;
    m |= (uint64_t)(a == b) << 0;
    m |= (uint64_t)(a != b) << 1;
    m |= (uint64_t)(a <  b) << 2;
    m |= (uint64_t)(a <= b) << 3;
    m |= (uint64_t)(a >  b) << 4;
    m |= (uint64_t)(a >= b) << 5;
    m |= (uint64_t)__builtin_isunordered(a, b) << 6;
    m |= (uint64_t)__builtin_isless(a, b) << 7;
    m |= (uint64_t)__builtin_islessequal(a, b) << 8;
    m |= (uint64_t)__builtin_isgreater(a, b) << 9;
    m |= (uint64_t)__builtin_isgreaterequal(a, b) << 10;
    m |= (uint64_t)__builtin_islessgreater(a, b) << 11;
    return m;
}

__attribute__((noinline)) static uint64_t check_conv_d(double x) {
    uint64_t h = dbits(x);
    h = h * 131ULL ^ (uint64_t)fbits((float)x);
    if (x >= -128.0 && x < 128.0) h = h * 131ULL ^ (uint64_t)(int64_t)(int8_t)x;
    if (x >= 0.0 && x < 256.0) h = h * 131ULL ^ (uint64_t)(uint8_t)x;
    if (x >= -32768.0 && x < 32768.0) h = h * 131ULL ^ (uint64_t)(int64_t)(int16_t)x;
    if (x >= 0.0 && x < 65536.0) h = h * 131ULL ^ (uint64_t)(uint16_t)x;
    if (x >= -2147483648.0 && x < 2147483648.0) h = h * 131ULL ^ (uint64_t)(int64_t)(int32_t)x;
    if (x >= 0.0 && x < 4294967296.0) h = h * 131ULL ^ (uint64_t)(uint32_t)x;
    if (x >= -9223372036854775808.0 && x < 9223372036854775808.0)
        h = h * 131ULL ^ (uint64_t)(int64_t)x;
    if (x >= 0.0 && x < 18446744073709551616.0)
        h = h * 131ULL ^ (uint64_t)x;
    return h;
}

int main(void) {
    const double vals[] = {
        0.0, -0.0, 1.0, -1.0, 0.5, -0.5, 42.75, -42.75,
        127.0, -128.0, 255.0, 32767.0, -32768.0, 65535.0,
        2147483647.0, -2147483648.0, 4294967295.0,
        9007199254740992.0, -9007199254740992.0,
        1e-308, -1e-308, 1e308, -1e308,
        __builtin_inf(), -__builtin_inf(), __builtin_nan("")
    };
    const int n = (int)(sizeof(vals) / sizeof(vals[0]));
    uint64_t acc = 0;
    for (int i = 0; i < n; i++) {
        acc = acc * 31ULL ^ check_conv_d(vals[i]);
        for (int j = 0; j < n; j++) {
            acc = acc * 31ULL ^ check_cmp_d(vals[i], vals[j]);
            acc = acc * 31ULL ^ check_cmp_f((float)vals[i], (float)vals[j]);
        }
    }
    const int64_t ivals[] = {
        0, 1, -1, 127, -128, 255, 32767, -32768,
        2147483647LL, -2147483648LL, (1LL << 53) - 1, -(1LL << 53),
        9223372036854775807LL, (-9223372036854775807LL - 1)
    };
    for (int i = 0; i < (int)(sizeof(ivals) / sizeof(ivals[0])); i++) {
        acc = acc * 31ULL ^ (uint64_t)fbits((float)ivals[i]);
        acc = acc * 31ULL ^ dbits((double)ivals[i]);
        acc = acc * 31ULL ^ (uint64_t)fbits((float)(uint64_t)ivals[i]);
        acc = acc * 31ULL ^ dbits((double)(uint64_t)ivals[i]);
    }
    printf("%016llx\n", (unsigned long long)acc);
    return 0;
}
"#;
    assert_matches_host_cc("diff_gen_fp_o0", src, "-O0");
    assert_matches_host_cc("diff_gen_fp_o2", src, "-O2");
}

// ============================================================================
// 3. Cross-ABI signature differential generator (caller/callee separate TUs)
// ============================================================================

#[derive(Clone, Copy)]
enum AbiTy {
    SChar,
    UChar,
    Short,
    UShort,
    Int,
    Long,
    Int128,
    Float,
    Double,
    ComplexFloat,
    ComplexDouble,
    EmptyStruct,
    SmallIntStruct,
    MixedStruct,
    Hfa3Float,
    Hfa2Double,
    LargeStruct,
}

const ABI_TYPES: &[AbiTy] = &[
    AbiTy::SChar,
    AbiTy::UChar,
    AbiTy::Short,
    AbiTy::UShort,
    AbiTy::Int,
    AbiTy::Long,
    AbiTy::Int128,
    AbiTy::Float,
    AbiTy::Double,
    AbiTy::ComplexFloat,
    AbiTy::ComplexDouble,
    AbiTy::EmptyStruct,
    AbiTy::SmallIntStruct,
    AbiTy::MixedStruct,
    AbiTy::Hfa3Float,
    AbiTy::Hfa2Double,
    AbiTy::LargeStruct,
];

impl AbiTy {
    fn c_type(self) -> &'static str {
        match self {
            AbiTy::SChar => "signed char",
            AbiTy::UChar => "unsigned char",
            AbiTy::Short => "short",
            AbiTy::UShort => "unsigned short",
            AbiTy::Int => "int",
            AbiTy::Long => "long",
            AbiTy::Int128 => "__int128",
            AbiTy::Float => "float",
            AbiTy::Double => "double",
            AbiTy::ComplexFloat => "_Complex float",
            AbiTy::ComplexDouble => "_Complex double",
            AbiTy::EmptyStruct => "struct EmptyZ",
            AbiTy::SmallIntStruct => "struct SmallI",
            AbiTy::MixedStruct => "struct MixedIF",
            AbiTy::Hfa3Float => "struct Hfa3F",
            AbiTy::Hfa2Double => "struct Hfa2D",
            AbiTy::LargeStruct => "struct BigS",
        }
    }

    fn promoted_va_type(self) -> Option<&'static str> {
        match self {
            AbiTy::SChar | AbiTy::UChar | AbiTy::Short | AbiTy::UShort | AbiTy::Int => Some("int"),
            AbiTy::Long => Some("long"),
            AbiTy::Int128 => Some("__int128"),
            AbiTy::Float | AbiTy::Double => Some("double"),
            AbiTy::ComplexDouble => Some("_Complex double"),
            AbiTy::SmallIntStruct => Some("struct SmallI"),
            AbiTy::MixedStruct => Some("struct MixedIF"),
            AbiTy::Hfa3Float => Some("struct Hfa3F"),
            AbiTy::Hfa2Double => Some("struct Hfa2D"),
            AbiTy::LargeStruct => Some("struct BigS"),
            // Skip EmptyStruct / _Complex float in variadic promotion edge cases.
            AbiTy::EmptyStruct | AbiTy::ComplexFloat => None,
        }
    }

    fn literal(self, k: i32) -> String {
        match self {
            AbiTy::SChar => format!("(signed char)({})", (k % 120) - 60),
            AbiTy::UChar => format!("(unsigned char)({})", (k.abs() % 240) + 1),
            AbiTy::Short => format!("(short)({})", (k * 37) % 30000 - 15000),
            AbiTy::UShort => format!("(unsigned short)({})", (k.abs() * 53) % 60000 + 1),
            AbiTy::Int => format!("({})", k * 10007 - 50000),
            AbiTy::Long => format!("({}L)", (k as i64) * 1000003 - 777777),
            AbiTy::Int128 => format!(
                "(((__int128){}LL << 64) | (unsigned long long){}ULL)",
                k * 17 - 9,
                u64::from(k.unsigned_abs()) * 9973 + 13
            ),
            AbiTy::Float => format!("({}.25f)", (k % 50) - 25),
            AbiTy::Double => format!("({}.125)", (k % 100) - 50),
            AbiTy::ComplexFloat => format!("({}.5f + {}.25fi)", (k % 30) - 15, (k % 20) - 10),
            AbiTy::ComplexDouble => format!("({}.25 + {}.5i)", (k % 40) - 20, (k % 25) - 12),
            AbiTy::EmptyStruct => "(struct EmptyZ){}".to_string(),
            AbiTy::SmallIntStruct => {
                format!("(struct SmallI){{ {}, {} }}", (k % 100) - 50, (k * 3) % 100)
            }
            AbiTy::MixedStruct => {
                format!("(struct MixedIF){{ {}, {}.5f }}", k * 11 - 7, (k % 30) - 15)
            }
            AbiTy::Hfa3Float => format!(
                "(struct Hfa3F){{ {}.25f, {}.5f, {}.75f }}",
                k % 20,
                (k + 1) % 20,
                (k + 2) % 20
            ),
            AbiTy::Hfa2Double => format!(
                "(struct Hfa2D){{ {}.25, {}.5 }}",
                (k % 30) - 15,
                ((k + 3) % 30) - 15
            ),
            AbiTy::LargeStruct => format!(
                "(struct BigS){{ {}L, {}L, {}L, {}L }}",
                k * 3 + 1,
                k * 5 + 2,
                k * 7 + 3,
                k * 11 + 4
            ),
        }
    }

    fn hash_expr(self, name: &str) -> String {
        match self {
            AbiTy::SChar | AbiTy::UChar | AbiTy::Short | AbiTy::UShort | AbiTy::Int => {
                format!("(uint64_t)(int64_t)({name})")
            }
            AbiTy::Long => format!("(uint64_t)({name})"),
            AbiTy::Int128 => {
                format!("((uint64_t)({name}) ^ ((uint64_t)((unsigned __int128)({name}) >> 64) * 3ULL))")
            }
            AbiTy::Float => format!("(uint64_t)(int64_t)(({name}) * 4.0f)"),
            AbiTy::Double => format!("(uint64_t)(int64_t)(({name}) * 8.0)"),
            AbiTy::ComplexFloat => format!(
                "((uint64_t)(int64_t)(__real__({name}) * 4.0f) ^ ((uint64_t)(int64_t)(__imag__({name}) * 4.0f) * 7ULL))"
            ),
            AbiTy::ComplexDouble => format!(
                "((uint64_t)(int64_t)(__real__({name}) * 8.0) ^ ((uint64_t)(int64_t)(__imag__({name}) * 8.0) * 11ULL))"
            ),
            AbiTy::EmptyStruct => format!("((void)({name}), 0x5aULL)"),
            AbiTy::SmallIntStruct => {
                format!("(((uint64_t)(int64_t){name}.a * 31ULL) ^ (uint64_t)(int64_t){name}.b)")
            }
            AbiTy::MixedStruct => format!(
                "(((uint64_t)(int64_t){name}.i * 31ULL) ^ (uint64_t)(int64_t)({name}.f * 2.0f))"
            ),
            AbiTy::Hfa3Float => format!(
                "(((uint64_t)(int64_t)({name}.a * 4.0f) * 31ULL) ^ ((uint64_t)(int64_t)({name}.b * 4.0f) * 7ULL) ^ (uint64_t)(int64_t)({name}.c * 4.0f))"
            ),
            AbiTy::Hfa2Double => format!(
                "(((uint64_t)(int64_t)({name}.a * 4.0) * 31ULL) ^ (uint64_t)(int64_t)({name}.b * 4.0))"
            ),
            AbiTy::LargeStruct => format!(
                "((uint64_t){name}.a ^ ((uint64_t){name}.b * 3ULL) ^ ((uint64_t){name}.c * 5ULL) ^ ((uint64_t){name}.d * 7ULL))"
            ),
        }
    }
}

const ABI_HEADER: &str = "\
#include <stdarg.h>\n\
#include <stdint.h>\n\
struct EmptyZ { char x[0]; };\n\
struct SmallI { short a; signed char b; };\n\
struct MixedIF { int i; float f; };\n\
struct Hfa3F { float a, b, c; };\n\
struct Hfa2D { double a, b; };\n\
struct BigS { long a, b, c, d; };\n";

fn generate_cross_abi_batch(seed: u64, nplain: usize, nvar: usize) -> (String, String) {
    let mut rng = Rng::new(seed);
    let mut callee = String::from(ABI_HEADER);
    let mut caller = String::from(ABI_HEADER);
    let mut decls = String::new();
    let mut checks = String::new();

    // Plain fixed-arity signatures with varied return types and 3..10 parameters.
    for i in 0..nplain {
        let nargs = 3 + rng.range(8);
        let params: Vec<AbiTy> = (0..nargs)
            .map(|_| ABI_TYPES[rng.range(ABI_TYPES.len())])
            .collect();
        let ret = ABI_TYPES[rng.range(ABI_TYPES.len())];
        let param_list: String = params
            .iter()
            .enumerate()
            .map(|(j, t)| format!("{} p{j}", t.c_type()))
            .collect::<Vec<_>>()
            .join(", ");
        let sig = format!("{} abi_f_{i}({param_list}, uint64_t *out_h)", ret.c_type());
        let _ = writeln!(decls, "extern {sig};");

        let _ = writeln!(callee, "{sig} {{");
        let _ = writeln!(callee, "    uint64_t h = 0x9e3779b9ULL;");
        for (j, t) in params.iter().enumerate() {
            let _ = writeln!(
                callee,
                "    h = h * 131ULL ^ {};",
                t.hash_expr(&format!("p{j}"))
            );
        }
        let _ = writeln!(callee, "    *out_h = h;");
        let ret_k = (i as i32) * 3 + 7;
        let _ = writeln!(callee, "    return {};", ret.literal(ret_k));
        let _ = writeln!(callee, "}}");

        // Caller computes expected hash locally and checks both `*out_h` and return value.
        let _ = writeln!(checks, "    {{");
        let _ = writeln!(checks, "        uint64_t exp_h = 0x9e3779b9ULL, got_h = 0;");
        let mut arg_names = Vec::new();
        for (j, t) in params.iter().enumerate() {
            let lit = t.literal((i as i32) * 13 + (j as i32) * 5 + 1);
            let _ = writeln!(checks, "        {} a{j} = {lit};", t.c_type());
            let _ = writeln!(
                checks,
                "        exp_h = exp_h * 131ULL ^ {};",
                t.hash_expr(&format!("a{j}"))
            );
            arg_names.push(format!("a{j}"));
        }
        arg_names.push("&got_h".to_string());
        let _ = writeln!(
            checks,
            "        {} rv = abi_f_{i}({});",
            ret.c_type(),
            arg_names.join(", ")
        );
        let _ = writeln!(checks, "        if (got_h != exp_h) return {};", i + 1);
        let _ = writeln!(
            checks,
            "        {} exp_rv = {};",
            ret.c_type(),
            ret.literal(ret_k)
        );
        let _ = writeln!(
            checks,
            "        if (({}) != ({})) return {};",
            ret.hash_expr("rv"),
            ret.hash_expr("exp_rv"),
            100 + i + 1
        );
        let _ = writeln!(checks, "    }}");
    }

    // Variadic signatures (2 fixed + 3..6 variadic args).
    let va_types: Vec<AbiTy> = ABI_TYPES
        .iter()
        .copied()
        .filter(|t| t.promoted_va_type().is_some())
        .collect();
    for i in 0..nvar {
        let nva = 3 + rng.range(4);
        let vparams: Vec<AbiTy> = (0..nva)
            .map(|_| va_types[rng.range(va_types.len())])
            .collect();
        let sig = format!("uint64_t abi_v_{i}(int tag, double d0, ...)");
        let _ = writeln!(decls, "extern {sig};");

        let _ = writeln!(callee, "{sig} {{");
        let _ = writeln!(callee, "    va_list ap; va_start(ap, d0);");
        let _ = writeln!(
            callee,
            "    uint64_t h = (uint64_t)(int64_t)tag ^ (uint64_t)(int64_t)(d0 * 8.0);"
        );
        for (j, t) in vparams.iter().enumerate() {
            let vt = t.promoted_va_type().unwrap();
            let _ = writeln!(callee, "    {vt} x{j} = va_arg(ap, {vt});");
            // Hash using the promoted type's extractor.
            let promoted_ty = match t {
                AbiTy::SChar | AbiTy::UChar | AbiTy::Short | AbiTy::UShort => AbiTy::Int,
                AbiTy::Float => AbiTy::Double,
                other => *other,
            };
            let _ = writeln!(
                callee,
                "    h = h * 131ULL ^ {};",
                promoted_ty.hash_expr(&format!("x{j}"))
            );
        }
        let _ = writeln!(callee, "    va_end(ap); return h;");
        let _ = writeln!(callee, "}}");

        let _ = writeln!(checks, "    {{");
        let _ = writeln!(checks, "        int tag = {};", (i as i32) + 11);
        let _ = writeln!(checks, "        double d0 = {}.25;", (i as i32) + 1);
        let _ = writeln!(
            checks,
            "        uint64_t exp_h = (uint64_t)(int64_t)tag ^ (uint64_t)(int64_t)(d0 * 8.0);"
        );
        let mut call_args = vec!["tag".to_string(), "d0".to_string()];
        for (j, t) in vparams.iter().enumerate() {
            let lit = t.literal((i as i32) * 19 + (j as i32) * 7 + 3);
            let _ = writeln!(checks, "        {} v{j} = {lit};", t.c_type());
            let promoted_ty = match t {
                AbiTy::SChar | AbiTy::UChar | AbiTy::Short | AbiTy::UShort => AbiTy::Int,
                AbiTy::Float => AbiTy::Double,
                other => *other,
            };
            let _ = writeln!(
                checks,
                "        exp_h = exp_h * 131ULL ^ {};",
                promoted_ty.hash_expr(&format!("v{j}"))
            );
            call_args.push(format!("v{j}"));
        }
        let _ = writeln!(
            checks,
            "        if (abi_v_{i}({}) != exp_h) return {};",
            call_args.join(", "),
            200 + i + 1
        );
        let _ = writeln!(checks, "    }}");
    }

    caller.push_str(&decls);
    caller.push_str("int main(void) {\n");
    caller.push_str(&checks);
    caller.push_str("    return 0;\n}\n");
    (callee, caller)
}

#[test]
fn diff_gen_cross_abi_signatures() {
    let (callee, caller) = generate_cross_abi_batch(0xC17_AB11, 20, 6);
    interop_host("diff_gen_abi_host", &callee, &caller);
    interop_aarch64("diff_gen_abi_a64", &callee, &caller);
}

// ============================================================================
// 4. Pinned-asm regalloc verifier stress (invariant oracle, both targets)
// ============================================================================

fn generate_pinned_asm_stress(seed: u64, arch: &str, nfuncs: usize) -> String {
    let mut rng = Rng::new(seed);
    let mut src = String::from(
        "extern long sink(long a, long b, long c, long d, long e, long f);\n\
         extern double fsink(double a, double b);\n",
    );
    let (regs, insn_add): (&[&str], &str) = if arch == "x86_64" {
        (
            &["rax", "rcx", "rdx", "rsi", "rdi", "r8", "r9", "rbx", "r12"],
            "addq %1, %0",
        )
    } else {
        (
            &["x0", "x1", "x2", "x3", "x4", "x5", "x19", "x20"],
            "add %0, %0, %1",
        )
    };

    for i in 0..nfuncs {
        let r0 = regs[rng.range(regs.len())];
        let mut r1 = regs[rng.range(regs.len())];
        if r1 == r0 {
            r1 = regs[(rng.range(regs.len() - 1) + 1) % regs.len()];
            if r1 == r0 {
                r1 = regs[0];
            }
        }
        let _ = writeln!(
            src,
            "long stress_{i}(long a, long b, long c, long d, double x) {{"
        );
        let _ = writeln!(src, "    register long p0 __asm__(\"{r0}\") = a + b;");
        let _ = writeln!(src, "    register long p1 __asm__(\"{r1}\") = c - d;");
        let _ = writeln!(
            src,
            "    __asm__ volatile(\"{insn_add}\" : \"+r\"(p0) : \"r\"(p1));"
        );
        let _ = writeln!(src, "    long s1 = sink(p0, p1, a, b, c, d);");
        let _ = writeln!(src, "    double fx = fsink(x + 1.0, x * 2.0);");
        let _ = writeln!(
            src,
            "    if (s1 & 1) {{ __asm__ volatile(\"\" : \"+r\"(p0)); }}"
        );
        let _ = writeln!(src, "    return p0 + p1 + s1 + (long)fx + (a ^ b ^ c ^ d);");
        let _ = writeln!(src, "}}");
    }
    src
}

#[test]
fn diff_gen_pinned_asm_regalloc_verifier_stress() {
    let dir = plib::tmp::Builder::new()
        .prefix("c17_diff_ra_")
        .tempdir()
        .unwrap();
    for (arch, triple) in [
        ("x86_64", "x86_64-unknown-linux-gnu"),
        ("aarch64", "aarch64-unknown-linux-gnu"),
    ] {
        let src = generate_pinned_asm_stress(0xC17_BEEF, arch, 30);
        let path = dir.path().join(format!("stress_{arch}.c"));
        std::fs::write(&path, &src).unwrap();
        let out = dir.path().join(format!("stress_{arch}.s"));
        for opt in ["-O0", "-O2"] {
            let r = run_c17(&[
                &format!("--target={triple}"),
                opt,
                "-S",
                path.to_str().unwrap(),
                "-o",
                out.to_str().unwrap(),
            ]);
            assert!(
                r.success,
                "regalloc stress failed on {triple} at {opt}:\n{}",
                r.stderr
            );
        }
    }
}
