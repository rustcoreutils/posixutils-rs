// SPDX-License-Identifier: MIT

// Keep each default in a separate archive member. Pulling yyerror must
// never introduce another main. The driver embeds these, not the Rust linker.
fn main() {
    println!("cargo:rerun-if-changed=runtime");
    if std::env::var_os("CARGO_CFG_UNIX").is_some() {
        for (library, main, hook) in [
            ("c17_l", "runtime/lex_main.c", "runtime/yywrap.c"),
            ("c17_y", "runtime/yacc_main.c", "runtime/yyerror.c"),
        ] {
            cc::Build::new()
                .cargo_metadata(false)
                .files([main, hook])
                .compile(library);
        }
    }
}
