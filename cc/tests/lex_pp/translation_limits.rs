//
// Copyright (c) 2025-2026 Jeff Garzik
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//
// Exercise the C17 5.2.4.1 minima together in one hosted program.
use crate::common::compile_and_run;
use std::fmt::Write;

#[test]
fn c99_translation_limits_mega() {
    let dir = plib::tmp::Builder::new()
        .prefix("c17_limits")
        .tempdir()
        .unwrap();
    for i in 1..=15 {
        let body = if i == 15 {
            "#define DEEP 42\n".to_string()
        } else {
            format!("#include \"h{}\"\n", i + 1)
        };
        std::fs::write(dir.path().join(format!("h{i}")), body).unwrap();
    }

    let mut code = "#include \"h1\"\n".to_string();
    for i in 0..4095 {
        writeln!(code, "#define M{i} {i}\nextern int e{i};").unwrap();
    }
    let list = |prefix: &str| {
        (0..127)
            .map(|i| format!("{prefix}{i}"))
            .collect::<Vec<_>>()
            .join(",")
    };
    let params = list("int p");
    let names = list("p");
    let args = list("");
    let external = "e".repeat(30);
    let internal = "i".repeat(62);
    writeln!(
        code,
        "
#define ENDS({names}) (p0 + p126)
int many({params}) {{ return ENDS({names}); }}
int {external}a = 1, {external}b = 2;
unsigned char object[65535];
int ************ptr;
"
    )
    .unwrap();
    code.push_str(&"#if 1\n".repeat(63));
    // Separate the long logical line from the concatenated string.
    writeln!(code, "int line{}= 42;", " ".repeat(4082)).unwrap();
    writeln!(
        code,
        "char text[] = \"{}\"\n\"{}\";",
        "x".repeat(2048),
        "y".repeat(2047)
    )
    .unwrap();
    code.push_str(&"#endif\n".repeat(63));
    code.push_str("struct big {\n");
    for i in 0..1023 {
        writeln!(code, "int m{i};").unwrap();
    }
    code.push_str("};\nenum values {\n");
    for i in 0..1023 {
        writeln!(code, "E{i},").unwrap();
    }
    code.push_str("};\n");
    for i in 0..64 {
        writeln!(code, "struct level{i} {{").unwrap();
    }
    code.push_str("int value;\n");
    code.push_str(&"} inner;\n".repeat(63));
    code.push_str("};\nint main(void) {\n");
    for i in 0..511 {
        writeln!(code, "int local{i} = {i};").unwrap();
    }
    writeln!(
        code,
        "
    int {internal}a = 3, {internal}b = 4;
    if ({external}a + {external}b + {internal}a + {internal}b != 10) return 1;
    if (DEEP != line || M4094 != 4094 || local510 != 510) return 2;
    if (sizeof text != 4096 || text[4094] != 'y') return 3;
    object[65534] = 7;
    if (object[65534] != 7 || ptr) return 4;
    if (many({args}) != 126) return 5;
    struct big b = {{ .m1022 = E1022 }};
    int {open}selected{close} = {open}b.m1022{close};
    {blocks}
    if (selected != 1022) return 6;
    {ends}
    switch (selected) {{",
        open = "(".repeat(63),
        close = ")".repeat(63),
        blocks = "{".repeat(126),
        ends = "}".repeat(126)
    )
    .unwrap();
    for i in 0..1023 {
        writeln!(code, "case {i}: return {i} != 1022;").unwrap();
    }
    code.push_str("}\nreturn 7;\n}\n");
    let include = format!("-I{}", dir.path().display());
    assert_eq!(
        compile_and_run(
            "c99_translation_limits_mega",
            &code,
            std::slice::from_ref(&include)
        ),
        0
    );
    assert_eq!(
        crate::common::compile_and_run_c17_only(
            "strict_limits",
            &code,
            &[include, "--strict".into(), "-pedantic-errors".into()]
        ),
        0
    );
}

/// Consecutive labels in front of one statement, as generated code writes
/// them: `case 0: l0: case 1: l1: ... r += 1;`, a run of 60,000 `case` and
/// goto labels.
///
/// The grammar nests each label around the statement after it, and parsing
/// and lowering that nesting by recursion took one round of frames per label
/// -- enough, in a debug build, to overflow the compiler's stack at two
/// thirds of this count. A run of labels is held, and walked, as a list.
#[test]
fn consecutive_labels_do_not_recurse_per_label() {
    const N: usize = 30_000;
    let labels: String = (0..N).map(|v| format!("    case {v}: l{v}:\n")).collect();
    let code = format!(
        r#"
int classify(int i, int jump)
{{
    int r = 0;
    if (jump)
        goto l{mid};
    switch (i) {{
{labels}        r += 1;
    }}
    return r;
}}

int main(void)
{{
    if (classify(-1, 0) != 0) return 1;
    if (classify(0, 0) != 1) return 2;
    if (classify({last}, 0) != 1) return 3;
    if (classify({N}, 0) != 0) return 4;
    if (classify(-1, 1) != 1) return 5;
    return 0;
}}
"#,
        mid = N / 2,
        last = N - 1,
    );
    assert_eq!(compile_and_run("consecutive_labels", &code, &[]), 0);
}
