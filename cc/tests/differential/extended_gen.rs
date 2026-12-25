//
// Copyright (c) 2026 Jeff Garzik
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//
// Extended deterministic generative differential test layer:
//
//   1. Bitfields (mixed signed/unsigned, packed & unpacked, widths 1..=40,
//      zero-width breaks, static & automatic initialization and mutation)
//   2. GNU 16-byte vectors (int32x4, uint32x4, floatx4, doublex2 arithmetic,
//      bitwise ops, element indexing, scalar broadcasts)
//   3. Nested union & designated initializers (static, automatic, compound
//      literals, partial zero-fill, field overrides)
//   4. Control-flow & switches (dense/sparse switches with negative cases &
//      fallthrough, nested loops with break/continue)
//   5. Microsoft x64 ABI (`__attribute__((ms_abi))`) cross-compiler interop
//      across 1..8 mixed integer/float/small-struct/large-struct arguments
//

use std::fmt::Write;

use crate::common::{assert_matches_host_cc, compile_and_capture_aarch64};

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

fn check_host_and_aarch64(name: &str, src: &str) {
    let ref_stdout = assert_matches_host_cc(&format!("{name}_o0"), src, "-O0");
    let ref_stdout_o2 = assert_matches_host_cc(&format!("{name}_o2"), src, "-O2");
    assert_eq!(ref_stdout, ref_stdout_o2);
    assert!(!ref_stdout.is_empty(), "{name}: expected non-empty hash");
    if let Some(out0) = compile_and_capture_aarch64(&format!("{name}_a64_o0"), src, &["-O0"], &[]) {
        assert_eq!(
            out0.status.code(),
            Some(0),
            "{name} failed on aarch64 -O0:\n{}",
            String::from_utf8_lossy(&out0.stderr)
        );
        assert_eq!(
            out0.stdout,
            ref_stdout,
            "{name}: aarch64 -O0 stdout mismatch vs host ref\naarch64: {}\nhost:    {}",
            String::from_utf8_lossy(&out0.stdout),
            String::from_utf8_lossy(&ref_stdout)
        );
        let out2 =
            compile_and_capture_aarch64(&format!("{name}_a64_o2"), src, &["-O2"], &[]).unwrap();
        assert_eq!(
            out2.status.code(),
            Some(0),
            "{name} failed on aarch64 -O2:\n{}",
            String::from_utf8_lossy(&out2.stderr)
        );
        assert_eq!(
            out2.stdout,
            ref_stdout,
            "{name}: aarch64 -O2 stdout mismatch vs host ref\naarch64: {}\nhost:    {}",
            String::from_utf8_lossy(&out2.stdout),
            String::from_utf8_lossy(&ref_stdout)
        );
    }
}

// ============================================================================
// 1. Bitfield layout, sign-extension, and mutation differential generator
// ============================================================================

fn generate_bitfield_program(seed: u64) -> String {
    let mut rng = Rng::new(seed);
    let mut s = String::new();
    s.push_str("#include <stdint.h>\n#include <stdio.h>\n\n");
    s.push_str("static uint64_t mix(uint64_t h, uint64_t v) {\n");
    s.push_str("    return (h ^ v) * 0x100000001b3ULL;\n");
    s.push_str("}\n\n");

    let nstructs = 10;
    let mut field_specs: Vec<Vec<(usize, bool)>> = Vec::new();
    for si in 0..nstructs {
        let packed = si % 3 == 0;
        let attr = if packed {
            "__attribute__((packed)) "
        } else {
            ""
        };
        let _ = writeln!(s, "struct {attr}BF_{si} {{");
        let nf = 4 + rng.range(4);
        let mut specs = Vec::new();
        for fi in 0..nf {
            if fi == 2 && !packed && rng.range(3) == 0 {
                s.push_str("    unsigned : 0;\n");
            }
            let kind = rng.range(5);
            let (ty, width, is_signed) = match kind {
                0 => ("signed int", 2 + rng.range(14), true),
                1 => ("unsigned int", 1 + rng.range(16), false),
                2 => ("signed char", 2 + rng.range(6), true),
                3 => ("unsigned long long", 17 + rng.range(24), false),
                _ => ("signed long long", 17 + rng.range(23), true),
            };
            let _ = writeln!(s, "    {ty} f{} : {width};", specs.len());
            specs.push((width, is_signed));
        }
        s.push_str("};\n");
        let _ = write!(s, "static struct BF_{si} g_bf_{si} = {{ ");
        for (fi, &(width, is_signed)) in specs.iter().enumerate() {
            if fi > 0 {
                s.push_str(", ");
            }
            if is_signed {
                let half = 1i64 << (width - 1);
                let v = ((rng.next_u64() % (half as u64 * 2)) as i64) - half;
                let _ = write!(s, ".f{fi} = {v}");
            } else {
                let mask = (1u64 << width) - 1;
                let v = rng.next_u64() & mask;
                let _ = write!(s, ".f{fi} = {v}ULL");
            }
        }
        s.push_str(" };\n\n");
        field_specs.push(specs);
    }

    s.push_str("int main(void) {\n");
    s.push_str("    uint64_t h = 0xcbf29ce484222325ULL;\n");
    for (si, specs) in field_specs.iter().enumerate() {
        let _ = writeln!(s, "    h = mix(h, (uint64_t)sizeof(struct BF_{si}));");
        let _ = writeln!(s, "    struct BF_{si} loc_{si} = g_bf_{si};");
        for (fi, &(width, is_signed)) in specs.iter().enumerate() {
            let _ = writeln!(s, "    h = mix(h, (uint64_t)(int64_t)loc_{si}.f{fi});");
            if is_signed {
                let half = 1i64 << (width - 1);
                let next_v = ((rng.next_u64() % (half as u64 * 2)) as i64) - half;
                let _ = writeln!(s, "    loc_{si}.f{fi} = {next_v};");
            } else {
                let delta = rng.next_u64() & 0x7f;
                let _ = writeln!(
                    s,
                    "    loc_{si}.f{fi} = (uint64_t)loc_{si}.f{fi} + {delta}ULL;"
                );
            }
            let _ = writeln!(s, "    h = mix(h, (uint64_t)(int64_t)loc_{si}.f{fi});");
        }
    }
    s.push_str("    printf(\"%016llx\\n\", (unsigned long long)h);\n");
    s.push_str("    return 0;\n}\n");
    s
}

#[test]
fn differential_bitfields() {
    for seed in [101u64, 202, 303] {
        let src = generate_bitfield_program(seed);
        check_host_and_aarch64(&format!("diff_bf_{seed}"), &src);
    }
}

// ============================================================================
// 2. GNU 16-byte vector arithmetic differential generator
// ============================================================================

fn generate_vector_program(seed: u64) -> String {
    let mut rng = Rng::new(seed);
    let mut s = String::new();
    s.push_str("#include <stdint.h>\n#include <stdio.h>\n#include <string.h>\n\n");
    s.push_str("typedef int32_t v4i __attribute__((vector_size(16)));\n");
    s.push_str("typedef uint32_t v4u __attribute__((vector_size(16)));\n");
    s.push_str("typedef float v4f __attribute__((vector_size(16)));\n");
    s.push_str("typedef double v2d __attribute__((vector_size(16)));\n\n");
    s.push_str("static uint64_t mix(uint64_t h, uint64_t v) {\n");
    s.push_str("    return (h ^ v) * 0x100000001b3ULL;\n");
    s.push_str("}\n\n");

    s.push_str("int main(void) {\n");
    s.push_str("    uint64_t h = 0xcbf29ce484222325ULL;\n");
    for case in 0..12 {
        let a: Vec<u32> = (0..4).map(|_| (rng.next_u64() & 0xffff) as u32).collect();
        let b: Vec<u32> = (0..4)
            .map(|_| ((rng.next_u64() & 0x7fff) as u32) | 1)
            .collect();
        let _ = writeln!(
            s,
            "    {{ v4u ua = {{ {}u, {}u, {}u, {}u }}; v4u ub = {{ {}u, {}u, {}u, {}u }};",
            a[0], a[1], a[2], a[3], b[0], b[1], b[2], b[3]
        );
        let op = match case % 6 {
            0 => "ua + ub",
            1 => "ua - ub",
            2 => "ua * ub",
            3 => "(ua ^ ub) | (ua & ub)",
            4 => "(ua << 3) + (ub >> 2)",
            _ => "ua + (uint32_t)17u",
        };
        let _ = writeln!(s, "      v4u ur = {op};");
        let _ = writeln!(
            s,
            "      for (int k = 0; k < 4; k++) h = mix(h, (uint64_t)ur[k]);"
        );
        // Bounded signed int32x4 (values in -1000..=1000 so +, -, * never overflow)
        let sa: Vec<i32> = (0..4)
            .map(|_| ((rng.next_u64() % 2001) as i32) - 1000)
            .collect();
        let sb: Vec<i32> = (0..4)
            .map(|_| ((rng.next_u64() % 2001) as i32) - 1000)
            .collect();
        let _ = writeln!(
            s,
            "      v4i ia = {{ {}, {}, {}, {} }}; v4i ib = {{ {}, {}, {}, {} }};",
            sa[0], sa[1], sa[2], sa[3], sb[0], sb[1], sb[2], sb[3]
        );
        let iop = match case % 4 {
            0 => "ia + ib",
            1 => "ia - ib",
            2 => "ia * ib",
            _ => "(ia ^ ib) + (int32_t)7",
        };
        let _ = writeln!(s, "      v4i ir = {iop};");
        let _ = writeln!(
            s,
            "      for (int k = 0; k < 4; k++) h = mix(h, (uint64_t)(uint32_t)ir[k]);"
        );
        // Exact dyadic floats (quarter steps) so FMA vs non-FMA cannot drift
        let fa: Vec<f64> = (0..4)
            .map(|_| ((rng.next_u64() % 64) as i32 - 32) as f64 * 0.25)
            .collect();
        let fb: Vec<f64> = (0..4)
            .map(|_| ((rng.next_u64() % 32) as i32 - 16) as f64 * 0.5)
            .collect();
        let _ = writeln!(
            s,
            "      v4f fa = {{ {:.2}f, {:.2}f, {:.2}f, {:.2}f }};",
            fa[0], fa[1], fa[2], fa[3]
        );
        let _ = writeln!(
            s,
            "      v4f fb = {{ {:.2}f, {:.2}f, {:.2}f, {:.2}f }};",
            fb[0], fb[1], fb[2], fb[3]
        );
        let fop = match case % 3 {
            0 => "fa + fb",
            1 => "fa - fb",
            _ => "fa * fb",
        };
        let _ = writeln!(s, "      v4f fr = {fop};");
        let _ = writeln!(
            s,
            "      uint32_t fbits[4]; memcpy(fbits, &fr, 16); for (int k = 0; k < 4; k++) h = mix(h, fbits[k]);"
        );
        let _ = writeln!(
            s,
            "      v2d da = {{ {:.2}, {:.2} }}; v2d db = {{ {:.2}, {:.2} }};",
            fa[0], fa[1], fb[0], fb[1]
        );
        let dop = match case % 3 {
            0 => "da + db",
            1 => "da - db",
            _ => "da * db",
        };
        let _ = writeln!(s, "      v2d dr = {dop};");
        let _ = writeln!(
            s,
            "      uint64_t dbits[2]; memcpy(dbits, &dr, 16); h = mix(mix(h, dbits[0]), dbits[1]);"
        );
        s.push_str("    }\n");
    }
    s.push_str("    printf(\"%016llx\\n\", (unsigned long long)h);\n");
    s.push_str("    return 0;\n}\n");
    s
}

#[test]
fn differential_gnu_vectors() {
    for seed in [404u64, 505, 606] {
        let src = generate_vector_program(seed);
        check_host_and_aarch64(&format!("diff_vec_{seed}"), &src);
    }
}

// ============================================================================
// 3. Nested union & designated initializer differential generator
// ============================================================================

fn generate_initializer_program(seed: u64) -> String {
    let mut rng = Rng::new(seed);
    let mut s = String::new();
    s.push_str("#include <stdint.h>\n#include <stdio.h>\n\n");
    s.push_str("static uint64_t mix(uint64_t h, uint64_t v) {\n");
    s.push_str("    return (h ^ v) * 0x100000001b3ULL;\n");
    s.push_str("}\n\n");
    s.push_str(
        r#"
struct Leaf { int x; short y[3]; };
union Alt { int i; short s[2]; unsigned char b[4]; };
struct Node { int tag; struct Leaf leaf; union Alt alt; int tail[4]; };

static uint64_t hash_node(uint64_t h, const struct Node *n, int active_alt) {
    h = mix(h, (uint64_t)(uint32_t)n->tag);
    h = mix(h, (uint64_t)(uint32_t)n->leaf.x);
    for (int i = 0; i < 3; i++) h = mix(h, (uint64_t)(uint16_t)n->leaf.y[i]);
    if (active_alt == 0) h = mix(h, (uint64_t)(uint32_t)n->alt.i);
    else if (active_alt == 1) {
        h = mix(h, (uint64_t)(uint16_t)n->alt.s[0]);
        h = mix(h, (uint64_t)(uint16_t)n->alt.s[1]);
    } else {
        for (int i = 0; i < 4; i++) h = mix(h, (uint64_t)n->alt.b[i]);
    }
    for (int i = 0; i < 4; i++) h = mix(h, (uint64_t)(uint32_t)n->tail[i]);
    return h;
}
"#,
    );

    let mut alt_modes = Vec::new();
    let ncases = 10;
    for ci in 0..ncases {
        let mode = rng.range(3);
        alt_modes.push(mode);
        let tag = (rng.next_u64() & 0xffff) as i32;
        let lx = (rng.next_u64() & 0xffff) as i32;
        let ly0 = (rng.next_u64() & 0xfff) as i32;
        let ly2 = (rng.next_u64() & 0xfff) as i32;
        let t1 = (rng.next_u64() & 0xffff) as i32;
        let t3 = (rng.next_u64() & 0xffff) as i32;
        let alt_init = match mode {
            0 => format!(".alt.i = {}", (rng.next_u64() & 0x7fff_ffff) as i32),
            1 => format!(
                ".alt.s[1] = {}, .alt.s[0] = {}",
                (rng.next_u64() & 0x7fff) as i32,
                (rng.next_u64() & 0x7fff) as i32
            ),
            _ => format!(
                ".alt.b = {{ {}, {}, {}, {} }}",
                rng.next_u64() & 0xff,
                rng.next_u64() & 0xff,
                rng.next_u64() & 0xff,
                rng.next_u64() & 0xff
            ),
        };
        let _ = writeln!(
            s,
            "static const struct Node g_node_{ci} = {{ .tail[3] = {t3}, .leaf.y[2] = {ly2}, {alt_init}, .tag = {tag}, .leaf.x = {lx}, .leaf.y[0] = {ly0}, .tail[1] = {t1} }};"
        );
    }

    s.push_str("\nint main(void) {\n");
    s.push_str("    uint64_t h = 0xcbf29ce484222325ULL;\n");
    for (ci, &mode) in alt_modes.iter().enumerate() {
        let _ = writeln!(s, "    h = hash_node(h, &g_node_{ci}, {mode});");
        let rt_val = (rng.next_u64() & 0x3fff) as i32;
        let _ = writeln!(
            s,
            "    {{ volatile int rt = {rt_val}; struct Node loc = {{ .tag = 999, .leaf = {{ .x = rt, .y = {{ [1] = (short)(rt + 3) }} }}, .tail = {{ [0] = rt * 2, [2] = rt - 5 }}, .alt.i = rt ^ 0x5555, .tag = {ci} }}; h = hash_node(h, &loc, 0); struct Node *cl = &(struct Node){{ .tag = rt, .leaf.x = {ci}, .alt.i = rt + 1 }}; h = hash_node(h, cl, 0); }}"
        );
    }
    s.push_str("    printf(\"%016llx\\n\", (unsigned long long)h);\n");
    s.push_str("    return 0;\n}\n");
    s
}

#[test]
fn differential_nested_initializers() {
    for seed in [707u64, 808, 909] {
        let src = generate_initializer_program(seed);
        check_host_and_aarch64(&format!("diff_init_{seed}"), &src);
    }
}

// ============================================================================
// 4. Control-flow & switch differential generator
// ============================================================================

fn generate_control_flow_program(seed: u64) -> String {
    let mut rng = Rng::new(seed);
    let mut s = String::new();
    s.push_str("#include <stdint.h>\n#include <stdio.h>\n\n");
    s.push_str("static uint64_t mix(uint64_t h, uint64_t v) {\n");
    s.push_str("    return (h ^ v) * 0x100000001b3ULL;\n");
    s.push_str("}\n\n");

    // Dense switch + sparse switch with negative values & fallthrough
    s.push_str("static uint64_t dense_sw(int x, uint64_t acc) {\n");
    s.push_str("    switch (x) {\n");
    for k in -6..=14 {
        let delta = rng.next_u64() & 0xffff;
        let fallthrough = rng.range(4) == 0 && k < 14;
        let _ = writeln!(s, "    case {k}: acc = mix(acc, {delta}ULL);");
        if !fallthrough {
            s.push_str("        break;\n");
        }
    }
    s.push_str("    default: acc = mix(acc, 0xdeadbeefULL); break;\n");
    s.push_str("    }\n    return acc;\n}\n\n");

    s.push_str("static uint64_t sparse_sw(int64_t x, uint64_t acc) {\n");
    s.push_str("    switch (x) {\n");
    let sparse_keys = [
        -100_000i64,
        -7,
        0,
        13,
        1024,
        65_537,
        1_000_000,
        -1_000_000_000,
    ];
    for &k in &sparse_keys {
        let delta = rng.next_u64() & 0xffff;
        let _ = writeln!(s, "    case {k}LL: acc = mix(acc, {delta}ULL); break;");
    }
    s.push_str("    default: acc = mix(acc, (uint64_t)x ^ 0x12345ULL); break;\n");
    s.push_str("    }\n    return acc;\n}\n\n");

    s.push_str("int main(void) {\n");
    s.push_str("    uint64_t h = 0xcbf29ce484222325ULL;\n");
    s.push_str("    for (int i = -10; i <= 18; i++) {\n");
    s.push_str("        if (i == -3) continue;\n");
    s.push_str("        h = dense_sw(i, h);\n");
    s.push_str("        for (int j = 0; j < 6; j++) {\n");
    s.push_str("            if ((i + j) % 5 == 0) break;\n");
    s.push_str("            h = mix(h, (uint64_t)(uint32_t)(i * 31 + j));\n");
    s.push_str("        }\n");
    s.push_str("    }\n");
    let probes = [
        -1_000_000_000i64,
        -100_000,
        -7,
        -1,
        0,
        13,
        42,
        1024,
        65_537,
        1_000_000,
        9_999_999,
    ];
    for p in probes {
        let _ = writeln!(s, "    h = sparse_sw({p}LL, h);");
    }
    s.push_str("    printf(\"%016llx\\n\", (unsigned long long)h);\n");
    s.push_str("    return 0;\n}\n");
    s
}

#[test]
fn differential_control_flow_and_switches() {
    for seed in [1111u64, 2222, 3333] {
        let src = generate_control_flow_program(seed);
        check_host_and_aarch64(&format!("diff_cf_{seed}"), &src);
    }
}

// ============================================================================
// 5. Microsoft x64 ABI (`ms_abi`) cross-compiler differential generator
// ============================================================================

#[cfg(target_arch = "x86_64")]
#[test]
fn differential_ms_abi_interop() {
    use crate::common::interop_host;

    let mut rng = Rng::new(0x55AA_1234_9876_5432);
    let mut header = String::from(
        r#"
#include <stdint.h>
struct S4 { int32_t a; };
struct S8 { int32_t a; int32_t b; };
struct S24 { int64_t a; int64_t b; int64_t c; };
static uint64_t mix(uint64_t h, uint64_t v) { return (h ^ v) * 0x100000001b3ULL; }
"#,
    );
    let mut callee = String::new();
    let mut caller = String::from("int main(void) {\n");

    #[derive(Clone, Copy)]
    enum ArgTy {
        I32,
        I64,
        F64,
        S4,
        S8,
        S24,
    }
    let pool = [
        ArgTy::I32,
        ArgTy::I64,
        ArgTy::F64,
        ArgTy::S4,
        ArgTy::S8,
        ArgTy::S24,
    ];

    for sig in 0..8 {
        let nargs = 3 + rng.range(6); // 3..8 args, crossing the 4-reg Win64 boundary
        let tys: Vec<ArgTy> = (0..nargs).map(|_| pool[rng.range(pool.len())]).collect();

        let mut decl = format!("__attribute__((ms_abi)) uint64_t ms_fn_{sig}(");
        for (i, t) in tys.iter().enumerate() {
            if i > 0 {
                decl.push_str(", ");
            }
            let ts = match t {
                ArgTy::I32 => "int32_t",
                ArgTy::I64 => "int64_t",
                ArgTy::F64 => "double",
                ArgTy::S4 => "struct S4",
                ArgTy::S8 => "struct S8",
                ArgTy::S24 => "struct S24",
            };
            let _ = write!(decl, "{ts} a{i}");
        }
        decl.push(')');
        let _ = writeln!(header, "{decl};");

        let _ = writeln!(callee, "{decl} {{");
        callee.push_str("    uint64_t h = 0xcbf29ce484222325ULL;\n");
        let mut expected_hash = 0xcbf2_9ce4_8422_2325u64;
        let mix_rust = |h: u64, v: u64| (h ^ v).wrapping_mul(0x0100_0000_01b3);

        let mut call_args = Vec::new();
        for (i, t) in tys.iter().enumerate() {
            match t {
                ArgTy::I32 => {
                    let v = ((rng.next_u64() & 0xffff) as i32) - 0x8000;
                    call_args.push(format!("{v}"));
                    let _ = writeln!(callee, "    h = mix(h, (uint64_t)(uint32_t)a{i});");
                    expected_hash = mix_rust(expected_hash, v as u32 as u64);
                }
                ArgTy::I64 => {
                    let v = (rng.next_u64() & 0x7fff_ffff_ffff) as i64;
                    call_args.push(format!("{v}LL"));
                    let _ = writeln!(callee, "    h = mix(h, (uint64_t)a{i});");
                    expected_hash = mix_rust(expected_hash, v as u64);
                }
                ArgTy::F64 => {
                    let v = ((rng.next_u64() % 1000) as i32 - 500) as f64;
                    call_args.push(format!("{v:.1}"));
                    let _ = writeln!(callee, "    h = mix(h, (uint64_t)(int64_t)a{i});");
                    expected_hash = mix_rust(expected_hash, (v as i64) as u64);
                }
                ArgTy::S4 => {
                    let v = (rng.next_u64() & 0xffff) as i32;
                    call_args.push(format!("(struct S4){{ {v} }}"));
                    let _ = writeln!(callee, "    h = mix(h, (uint64_t)(uint32_t)a{i}.a);");
                    expected_hash = mix_rust(expected_hash, v as u32 as u64);
                }
                ArgTy::S8 => {
                    let v0 = (rng.next_u64() & 0xffff) as i32;
                    let v1 = (rng.next_u64() & 0xffff) as i32;
                    call_args.push(format!("(struct S8){{ {v0}, {v1} }}"));
                    let _ = writeln!(
                        callee,
                        "    h = mix(mix(h, (uint64_t)(uint32_t)a{i}.a), (uint64_t)(uint32_t)a{i}.b);"
                    );
                    expected_hash = mix_rust(expected_hash, v0 as u32 as u64);
                    expected_hash = mix_rust(expected_hash, v1 as u32 as u64);
                }
                ArgTy::S24 => {
                    let v0 = (rng.next_u64() & 0xffff) as i64;
                    let v1 = (rng.next_u64() & 0xffff) as i64;
                    let v2 = (rng.next_u64() & 0xffff) as i64;
                    call_args.push(format!("(struct S24){{ {v0}LL, {v1}LL, {v2}LL }}"));
                    let _ = writeln!(
                        callee,
                        "    h = mix(mix(mix(h, (uint64_t)a{i}.a), (uint64_t)a{i}.b), (uint64_t)a{i}.c);"
                    );
                    expected_hash = mix_rust(expected_hash, v0 as u64);
                    expected_hash = mix_rust(expected_hash, v1 as u64);
                    expected_hash = mix_rust(expected_hash, v2 as u64);
                }
            }
        }
        callee.push_str("    return h;\n}\n");
        let _ = writeln!(
            caller,
            "    if (ms_fn_{sig}({}) != 0x{expected_hash:016x}ULL) return {};",
            call_args.join(", "),
            sig + 1
        );
    }
    caller.push_str("    return 0;\n}\n");

    let callee_tu = format!("{header}\n{callee}");
    let caller_tu = format!("{header}\n{caller}");
    interop_host("diff_ms_abi", &callee_tu, &caller_tu);
}
