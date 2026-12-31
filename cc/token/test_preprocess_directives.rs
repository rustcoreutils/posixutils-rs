//
// Copyright (c) 2025-2026 Jeff Garzik
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//
// Unit tests for preprocessor directives, search paths, and target macros.
//

use super::tests::{get_token_strings, preprocess_str, preprocess_str_for};
use super::*;
use crate::token::lexer::Tokenizer;

// The search chain: `-I`, then the bundled headers, then the system
// directories, with `#include_next` resuming just past the current file.

/// A temporary tree of headers: `iq` stands for a `-iquote` directory, `q`
/// for a `-I` one, `sys` for a system one, and each file is written as given.
struct SearchTree {
    dir: plib::tmp::TempDir,
}

impl SearchTree {
    fn new(files: &[(&str, &str)]) -> Self {
        let dir = plib::tmp::Builder::new()
            .prefix("c17_search_chain_")
            .tempdir()
            .unwrap();
        for sub in ["iq", "q", "sys"] {
            std::fs::create_dir(dir.path().join(sub)).unwrap();
        }
        for (path, text) in files {
            std::fs::write(dir.path().join(path), text).unwrap();
        }
        SearchTree { dir }
    }

    fn path(&self, sub: &str) -> String {
        self.dir.path().join(sub).to_string_lossy().into_owned()
    }

    /// Preprocess `input` with `iq` as the only `-iquote` directory, `q` as the
    /// only `-I` directory and `sys` as the only system directory, returning
    /// the token spellings and the headers depended on.
    fn preprocess(&self, input: &str) -> (Vec<String>, Vec<(PathBuf, bool)>) {
        let iquote = [self.path("iq")];
        let include_paths = [self.path("q")];
        let isystem = [self.path("sys")];
        let config = PreprocessConfig {
            include_paths: &include_paths,
            search: SystemSearch {
                iquote: &iquote,
                isystem: &isystem,
                no_std_inc: true,
                ..Default::default()
            },
            collect_dependencies: true,
            ..Default::default()
        };
        let mut idents = IdentTable::new();
        let tokens = Tokenizer::new(input.as_bytes(), 0, &mut idents).tokenize();
        let (out, outcome) =
            preprocess_collecting(tokens, &Target::host(), &mut idents, "<test>", &config);
        (get_token_strings(&out, &idents), outcome.dependencies)
    }
}

/// A `.S` is preprocessed like C, so it reports the headers it read when asked
/// (the `-M` family) and nothing when not.
#[test]
fn test_assembly_collects_dependencies_when_asked() {
    let tree = SearchTree::new(&[("q/regs.h", "#define RET ret\n")]);
    let include_paths = [tree.path("q")];
    let run = |collect_dependencies| {
        let config = PreprocessConfig {
            include_paths: &include_paths,
            collect_dependencies,
            ..Default::default()
        };
        preprocess_asm_file(
            b"#include \"regs.h\"\n\tRET\n",
            &Target::host(),
            "t.S",
            &config,
        )
        .expect("preprocesses")
    };
    let asked = run(true);
    assert_eq!(asked.dependencies.len(), 1, "{:?}", asked.dependencies);
    assert!(asked.dependencies[0].0.ends_with("regs.h"));
    assert!(String::from_utf8_lossy(&asked.text).contains("ret"));
    assert!(run(false).dependencies.is_empty());
}

#[test]
fn test_search_pos_order_is_the_search_order() {
    assert!(SearchPos::IQuote(7) < SearchPos::Quote(0));
    assert!(SearchPos::Quote(7) < SearchPos::Bundled);
    assert!(SearchPos::Bundled < SearchPos::System(0));
    assert!(SearchPos::System(0) < SearchPos::System(1));
    assert_eq!(SearchPos::after(None), SearchPos::IQuote(0));
    assert_eq!(
        SearchPos::after(Some(SearchPos::IQuote(0))),
        SearchPos::IQuote(1)
    );
    assert_eq!(
        SearchPos::after(Some(SearchPos::Quote(2))),
        SearchPos::Quote(3)
    );
    assert_eq!(
        SearchPos::after(Some(SearchPos::Bundled)),
        SearchPos::System(0)
    );
    assert_eq!(
        SearchPos::after(Some(SearchPos::System(4))),
        SearchPos::System(5)
    );
    // The host gcc's include directory comes after every system directory,
    // and `#include_next` from a header found there finds nothing more.
    assert!(SearchPos::System(usize::MAX) < SearchPos::HostCompiler);
    assert_eq!(
        SearchPos::after(Some(SearchPos::HostCompiler)),
        SearchPos::End
    );
    assert!(SearchPos::HostCompiler < SearchPos::End);
    assert!(SearchPos::HostCompiler.is_system());
    assert!(!SearchPos::Quote(0).is_system());
}

/// `-dD`: each `#define` and `#undef` that takes effect travels in the
/// output as its own text, where it stood, and the definitions in force
/// before the source come back separately: the compiler's own, and the
/// command line's `-D` and `-U` in the order applied, which gcc writes
/// under `<built-in>` and `<command-line>` respectively.
#[test]
fn test_keep_definitions_carries_the_directives() {
    let input = "#define A  1\nA\n#undef A\n#if 0\n#define B 2\n#endif\n#define F(x) ( x+1 )\n";
    let mut idents = IdentTable::new();
    let tokens = Tokenizer::new(input.as_bytes(), 0, &mut idents).tokenize();
    let config = PreprocessConfig {
        keep_definitions: true,
        defines: &["CMD=7".to_string(), "GONE".to_string()],
        undefines: &["GONE".to_string(), "NEVER".to_string()],
        ..Default::default()
    };
    let (out, outcome) =
        preprocess_collecting(tokens, &Target::host(), &mut idents, "<test>", &config);
    let carried: Vec<String> = out.iter().filter_map(pragma_text).collect();
    assert_eq!(carried, ["#define A 1", "#undef A", "#define F(x) ( x+1 )"]);
    assert!(get_token_strings(&out, &idents).contains(&"1".to_string()));
    assert!(
        outcome
            .initial_definitions
            .iter()
            .any(|d| d == "#define __STDC__ 1"),
        "{:?}",
        outcome.initial_definitions
    );
    assert!(!outcome
        .initial_definitions
        .iter()
        .any(|d| d.contains("CMD")));
    assert_eq!(
        outcome.cmdline_definitions,
        ["#define CMD 7", "#undef GONE", "#undef NEVER"]
    );

    // Without the option, nothing is carried and nothing collected.
    let tokens = Tokenizer::new(input.as_bytes(), 0, &mut idents).tokenize();
    let (out, outcome) = preprocess_collecting(
        tokens,
        &Target::host(),
        &mut idents,
        "<test>",
        &PreprocessConfig::default(),
    );
    assert!(out.iter().all(|t| pragma_text(t).is_none()));
    assert!(outcome.initial_definitions.is_empty());
    assert!(outcome.cmdline_definitions.is_empty());
}

/// For `-E`, each inclusion is bracketed by its entry and return, with the
/// directive's line and the line after it, even for a header that yields
/// no token; the `-include` files come first, entered from and returning to
/// `<command-line>`'s line 0; and the source starts again at line 1 after
/// them. A compile gets none of these.
#[test]
fn test_file_changes_mark_every_inclusion() {
    let tree = SearchTree::new(&[
        ("q/empty.h", "#define E 1\n"),
        ("q/text.h", "int t;\n"),
        ("q/pre.h", "int p;\n"),
    ]);
    let include_paths = [tree.path("q")];
    let pre = [tree.path("q/pre.h")];
    let input = "int a;\n#include \"empty.h\"\n#include \\\n\"text.h\"\nint b;\n";
    let run = |preprocess_only| {
        let mut idents = IdentTable::new();
        let main = diag::init_stream("<test>");
        let tokens = Tokenizer::new(input.as_bytes(), main, &mut idents).tokenize();
        let config = PreprocessConfig {
            include_paths: &include_paths,
            pre_includes: &pre,
            preprocess_only,
            ..Default::default()
        };
        let (out, _) =
            preprocess_collecting(tokens, &Target::host(), &mut idents, "<test>", &config);
        out.iter()
            .filter_map(|t| match t.value {
                TokenValue::FileChange(change) => {
                    let (name, line, _) = diag::effective_position(t.pos);
                    Some((change, name, line))
                }
                _ => None,
            })
            .collect::<Vec<_>>()
    };
    let changes = run(true);
    let entered = |change: &FileChange| match change {
        FileChange::Enter { stream } => diag::effective_position(Position::new(*stream, 1, 1)).0,
        _ => String::new(),
    };
    let summary: Vec<String> = changes
        .iter()
        .map(|(change, name, line)| {
            let what = match change {
                FileChange::Enter { .. } => format!("enter {}", entered(change)),
                FileChange::Return => "return".to_string(),
                FileChange::Rename => "rename".to_string(),
            };
            format!("{what} @ {name}:{line}")
        })
        .collect();
    let q = tree.path("q");
    assert_eq!(
        summary,
        [
            format!("enter {} @ <command-line>:0", pre[0]),
            "return @ <command-line>:0".to_string(),
            "rename @ <test>:1".to_string(),
            format!("enter {q}/empty.h @ <test>:2"),
            "return @ <test>:3".to_string(),
            format!("enter {q}/text.h @ <test>:3"),
            // The directive ran on over a spliced line.
            "return @ <test>:5".to_string(),
        ]
    );
    assert!(run(false).is_empty());
}

/// `-iquote` directories are searched for the `"..."` form only, after the
/// including file's own directory and ahead of `-I`; `#include_next` from a
/// header found there goes on to the rest of the chain.
#[test]
fn test_iquote_serves_quote_includes_only() {
    let tree = SearchTree::new(&[
        ("iq/h.h", "#define WHERE iquote\n"),
        ("q/h.h", "#define WHERE dash_i\n"),
        ("iq/n.h", "#include_next \"n.h\"\nFIRST\n"),
        ("q/n.h", "SECOND\n"),
    ]);
    let (strs, deps) = tree.preprocess("#include \"h.h\"\nWHERE");
    assert_eq!(strs, ["iquote"]);
    assert_eq!(deps, [(Path::new(&tree.path("iq")).join("h.h"), false)]);
    let (strs, _) = tree.preprocess("#include <h.h>\nWHERE");
    assert_eq!(strs, ["dash_i"]);
    let (strs, _) = tree.preprocess("#include \"n.h\"\n");
    assert_eq!(strs, ["SECOND", "FIRST"]);
}

/// The bundled <limits.h> forwards to the system's, which, like glibc's, would
/// forward back to the compiler's under `__GNUC__` unless `_GCC_LIMITS_H_` is
/// defined, and fills in `LLONG_MIN` its own way when it is missing; like
/// Apple's, it spells `INT_MAX` as a number. The system's limits arrive,
/// nothing recurses, and the compiler's sizes stand.
#[test]
fn test_bundled_limits_h_forwards_to_the_system_header() {
    let tree = SearchTree::new(&[(
        "sys/limits.h",
        "#ifndef SYS_LIMITS\n#define SYS_LIMITS 1\n#define MB_LEN_MAX 6\n\
         #define INT_MAX 2147483647\n#define LINE_MAX 2048\n#endif\n\
         #if defined __GNUC__ && !defined _GCC_LIMITS_H_\n#include_next <limits.h>\n#endif\n\
         #ifndef LLONG_MIN\n#define LLONG_MIN (-LLONG_MAX-1)\n#endif\n",
    )]);
    let (strs, _) =
        tree.preprocess("#include <limits.h>\nLINE_MAX MB_LEN_MAX INT_MAX LLONG_MIN SYS_LIMITS");
    assert_eq!(
        strs,
        [
            "2048",
            "6",
            "0x7fffffff",
            "(",
            "-",
            "0x7fffffffffffffffLL",
            "-",
            "1LL",
            ")",
            "1"
        ],
        "the system's limits must arrive and the compiler's sizes stand"
    );
}

/// With no system <limits.h> to forward to, the bundled one still stands on
/// its own.
#[test]
fn test_bundled_limits_h_without_a_system_header() {
    let tree = SearchTree::new(&[]);
    let (strs, _) = tree.preprocess("#include <limits.h>\nCHAR_BIT MB_LEN_MAX LINE_MAX");
    assert_eq!(strs, ["8", "16", "LINE_MAX"]);
}

/// A `-I` header that forwards, as gnulib's replacement <limits.h> does,
/// reaches the bundled one, and through it the system's.
#[test]
fn test_include_next_from_dash_i_reaches_the_bundled_header() {
    let tree = SearchTree::new(&[
        ("q/limits.h", "#include_next <limits.h>\n#define FROM_Q 1\n"),
        ("sys/limits.h", "#define LINE_MAX 2048\n"),
    ]);
    let (strs, _) = tree.preprocess("#include <limits.h>\nFROM_Q CHAR_BIT LINE_MAX");
    assert_eq!(strs, ["1", "8", "2048"]);
}

/// A system header's own `#include <limits.h>` starts the search over, so it
/// reaches the bundled header too, and that header's `#include_next` finds
/// the system one although the includer came from the last system directory.
#[test]
fn test_limits_h_included_from_a_system_header() {
    let tree = SearchTree::new(&[
        ("sys/wrap.h", "#include <limits.h>\n"),
        ("sys/limits.h", "#define LINE_MAX 2048\n"),
    ]);
    let (strs, _) = tree.preprocess("#include <wrap.h>\nCHAR_BIT LINE_MAX");
    assert_eq!(strs, ["8", "2048"]);
}

/// `__has_include_next` asks what `#include_next` would find, which is never
/// the current file itself.
#[test]
fn test_has_include_next_searches_past_the_current_file() {
    let probe = "#if __has_include_next(<a.h>)\nNEXT_YES\n#else\nNEXT_NO\n#endif\n";
    let tree = SearchTree::new(&[("q/a.h", probe)]);
    let (strs, _) = tree.preprocess("#include <a.h>\n");
    assert_eq!(strs, ["NEXT_NO"]);

    let tree = SearchTree::new(&[("q/a.h", probe), ("sys/a.h", "")]);
    let (strs, _) = tree.preprocess("#include <a.h>\n");
    assert_eq!(strs, ["NEXT_YES"]);
}

/// A header found in a system directory is a system header for diagnostics
/// too -- the warnings `-w` would hide are not shown, and `-Werror` and
/// `-pedantic-errors` do not reach it -- and so is one it includes from
/// beside itself, or a bundled one. A `-I` header is not, however spelled.
#[test]
fn test_headers_from_system_directories_are_system_streams() {
    let tree = SearchTree::new(&[
        ("q/mine.h", ""),
        ("sys/theirs.h", "#include \"beside.h\"\n"),
        ("sys/beside.h", ""),
    ]);
    crate::diag::clear_streams();
    tree.preprocess("#include <mine.h>\n#include \"theirs.h\"\n#include <stddef.h>\n");
    let system = |suffix: &str| {
        let name = crate::diag::get_all_stream_names()
            .into_iter()
            .find(|n| n.ends_with(suffix))
            .unwrap_or_else(|| panic!("no stream for {suffix}"));
        crate::diag::stream_is_system(crate::diag::find_or_add_stream(&name))
    };
    assert!(!system("q/mine.h"));
    assert!(system("sys/theirs.h"));
    assert!(system("sys/beside.h"));
    assert!(system("<builtin:stddef.h>"));
}

/// A header found through `-I` is the project's, which `-MM` lists; only one
/// found in a system directory is a system header, however it was spelled.
#[test]
fn test_dash_i_header_is_not_a_system_dependency() {
    let tree = SearchTree::new(&[("q/mine.h", ""), ("sys/theirs.h", "")]);
    let (_, deps) = tree.preprocess("#include <mine.h>\n#include \"theirs.h\"\n");
    let deps: Vec<_> = deps
        .iter()
        .map(|(p, sys)| (p.file_name().unwrap().to_string_lossy().into_owned(), *sys))
        .collect();
    assert_eq!(
        deps,
        [
            ("mine.h".to_string(), false),
            ("theirs.h".to_string(), true)
        ]
    );
}

/// `__has_builtin` answers for the `_Float128` constants only where the type
/// exists, in a directive and in running text alike; the `_Float16` ones
/// exist everywhere.
#[test]
fn test_has_builtin_float128_constants_follow_the_target() {
    use crate::target::{Arch, Os};
    let code = "#if __has_builtin(__builtin_nanf128)\nYES\n#else\nNO\n#endif\n\
                __has_builtin(__builtin_inff128) __has_builtin(__builtin_inff16)\n";
    for (os, want) in [
        (Os::Linux, ["YES", "1", "1"]),
        (Os::MacOS, ["NO", "0", "1"]),
    ] {
        let target = Target::new(Arch::Aarch64, os);
        let (tokens, idents) = preprocess_str_for(code, &target);
        assert_eq!(get_token_strings(&tokens, &idents), want, "{os:?}");
    }
}

/// Whatever a directive or `_Pragma` at the end of the file leaves unfinished,
/// the end of the stream survives preprocessing: the parser stops there, and
/// one that never saw it looped allocating without bound.
#[test]
fn test_stream_end_survives_unfinished_constructs() {
    for src in [
        "int x;\n#define X \\\n",
        "int x;\n#undef X \\",
        "int x;\n#error e \\\n",
        "int x;\n_Pragma",
        "int x;\n_Pragma(",
        "int x;\n_Pragma(\"once\"",
    ] {
        let (tokens, _) = preprocess_str(src);
        assert!(
            tokens.iter().any(|t| t.typ == TokenType::StreamEnd),
            "{src:?}: the end of the stream was consumed"
        );
    }
}

/// A `_Pragma` operand is macro-expanded, as gcc does: the Linux kernel's
/// `__diag(s)` is `_Pragma(__diag_str(GCC diagnostic s))`, and glibc's
/// `DIAG_IGNORE_NEEDS_COMMENT` is built the same way. The parenthesis may
/// come from a macro too.
#[test]
fn test_pragma_operator_operand_is_macro_expanded() {
    let before = crate::diag::error_count();
    let (tokens, idents) = preprocess_str(
        "#define S1(s) #s\n#define S(s) S1(s)\n#define D(s) _Pragma(S(GCC diagnostic s))\n\
         #define PK \"pack(push, 1)\"\n#define LP (\n\
         D(push) a _Pragma(PK) b _Pragma LP \"pack(pop)\" ) c\n",
    );
    assert_eq!(crate::diag::error_count(), before);
    assert_eq!(get_token_strings(&tokens, &idents), ["a", "b", "c"]);
    let pragmas = tokens.iter().filter(|t| t.typ == TokenType::Pragma).count();
    assert_eq!(pragmas, 3);
}

/// A malformed `_Pragma` operand is gcc's error and consumes nothing that is
/// not part of the operator.
#[test]
fn test_malformed_pragma_operator_keeps_following_tokens() {
    let before = crate::diag::error_count();
    let (tokens, idents) = preprocess_str("_Pragma(x) int y;");
    assert!(crate::diag::error_count() > before);
    assert_eq!(
        get_token_strings(&tokens, &idents),
        ["x", ")", "int", "y", ";"]
    );
}

/// `#__VA_ARGS__` keeps the spacing of the commas that separated the
/// variadic arguments (C17 6.10.3.1p2), and a `##` result keeps its left
/// operand's spacing.
#[test]
fn test_stringify_and_paste_spacing() {
    let (tokens, idents) = preprocess_str(
        "#define H(...) #__VA_ARGS__\n#define S(x) #x\n#define F(n) S(a[b##n])\nH(a , b) F(1)",
    );
    assert_eq!(
        get_token_strings(&tokens, &idents),
        ["\"a , b\"", "\"a[b1]\""]
    );
}

/// `#if` evaluates only the arm of `?:` it takes, and converts both arms to
/// their common type (C17 6.5.15p4-5).
#[test]
fn test_if_conditional_operator() {
    let (tokens, idents) = preprocess_str(
        "#if 1 ? 2 : (1/0)\nA\n#endif\n#if (1 ? -1 : 0u) > 0\nB\n#endif\n#if 0 ? -1 : 0u\nC\n#endif\n",
    );
    assert_eq!(get_token_strings(&tokens, &idents), ["A", "B"]);
}

/// `__CET__` is gcc's value for the `-fcf-protection` level, on x86-64
/// only, and absent for `none`.
#[test]
fn test_cet_macro_follows_the_protection() {
    use crate::target::CfProtection;
    let expand = |level: &str, target: &Target| {
        let config = PreprocessConfig {
            cf_protection: CfProtection::from_level(level).unwrap(),
            ..Default::default()
        };
        let mut idents = IdentTable::new();
        let tokens = Tokenizer::new(b"__CET__", 0, &mut idents).tokenize();
        let (out, _) = preprocess_collecting(tokens, target, &mut idents, "<test>", &config);
        get_token_strings(&out, &idents)
    };
    let x86 = Target::from_triple("x86_64-unknown-linux-gnu").unwrap();
    for (level, value) in [
        ("full", "3"),
        ("branch", "1"),
        ("return", "2"),
        ("check", "8"),
        ("none", "__CET__"),
    ] {
        assert_eq!(expand(level, &x86), [value], "{level}");
    }
    let aarch64 = Target::from_triple("aarch64-unknown-linux-gnu").unwrap();
    assert_eq!(expand("check", &aarch64), ["__CET__"]);
}

/// `__PIC__`/`__pic__` and `__PIE__`/`__pie__` describe the position
/// independence the code is generated with.
#[test]
fn test_pic_macros_follow_the_configuration() {
    use crate::target::{PicLevel, PositionIndependence as P};
    let expand = |position: P, target: &Target| {
        let config = PreprocessConfig {
            position,
            isa: Default::default(),
            ..Default::default()
        };
        let mut idents = IdentTable::new();
        let tokens = Tokenizer::new(b"__PIC__ __pic__ __PIE__ __pie__", 0, &mut idents).tokenize();
        let (out, _) = preprocess_collecting(tokens, target, &mut idents, "<test>", &config);
        get_token_strings(&out, &idents)
    };
    let linux = Target::from_triple("x86_64-unknown-linux-gnu").unwrap();
    assert_eq!(
        expand(P::Pie(PicLevel::Large), &linux),
        ["2", "2", "2", "2"]
    );
    // `-fpie` and `-fpic` say 1, as gcc does.
    assert_eq!(
        expand(P::Pie(PicLevel::Small), &linux),
        ["1", "1", "1", "1"]
    );
    assert_eq!(
        expand(P::Pic(PicLevel::Small), &linux),
        ["1", "1", "__PIE__", "__pie__"]
    );
    assert_eq!(
        expand(P::Pic(PicLevel::Large), &linux),
        ["2", "2", "__PIE__", "__pie__"]
    );
    assert_eq!(
        expand(P::Absolute, &linux),
        ["__PIC__", "__pic__", "__PIE__", "__pie__"]
    );
    // Mach-O code is position independent whatever was asked.
    let darwin = Target::from_triple("aarch64-apple-darwin").unwrap();
    assert_eq!(
        expand(P::Absolute, &darwin),
        ["2", "2", "__PIE__", "__pie__"]
    );
}

/// `#line` maps the positions of the tokens after it -- what diagnostics and
/// debug info read -- the same way a `# N "file"` linemarker does, and the
/// mapping of a file survives an `#include` in it.
#[test]
fn test_line_directive_maps_token_positions() {
    let (tokens, idents) =
        preprocess_str("#line 77 \"renamed.c\"\nint b = __LINE__;\n#line 5\nint c = __LINE__;\n");
    let strings = get_token_strings(&tokens, &idents);
    assert_eq!(
        strings,
        ["int", "b", "=", "77", ";", "int", "c", "=", "5", ";"]
    );
    let b = tokens
        .iter()
        .find(|t| matches!(&t.value, TokenValue::Ident(id) if idents.get_opt(*id) == Some("b")))
        .expect("b");
    let (file, line, _) = crate::diag::effective_position(b.pos);
    assert_eq!(line, 77);
    assert_eq!(file, "renamed.c");
}

/// Conditional directives inside a function-like macro's arguments are
/// obeyed, as gcc does (C17 6.10.3p11 leaves it undefined): binutils'
/// elfnn-aarch64.c picks a `HOWTO` argument with `#if ARCH_SIZE == 64`. What
/// a skipped group holds -- commas, parentheses -- is not part of the call.
#[test]
fn test_conditionals_inside_macro_arguments() {
    let (tokens, idents) = preprocess_str(
        "#define H(a, b, c) [a b c]\n\
         #define BIG 1\n\
         H(1,\n\
         #if BIG\n\
         2,\n\
         #else\n\
         3, ) (,\n\
         #endif\n\
         4)\n\
         H(5,\n\
         #ifdef NOPE\n\
         6,\n\
         #elif 1\n\
         7,\n\
         #endif\n\
         8)\n",
    );
    assert_eq!(
        get_token_strings(&tokens, &idents),
        ["[", "1", "2", "4", "]", "[", "5", "7", "8", "]"]
    );
}

/// `#pragma weak NAME` names a weak symbol, in either spelling; the alias
/// form and anything malformed name none.
#[test]
fn test_pragma_weak_names() {
    let (tokens, _) = preprocess_str(
        "#pragma weak ctf_open\n\
         int a;\n\
         _Pragma(\"weak late_one\")\n\
         #pragma weak alias = target\n\
         #pragma weak\n\
         #pragma weak 3x\n\
         #pragma GCC weak nope\n",
    );
    assert_eq!(pragma_weak_names(&tokens), ["ctf_open", "late_one"]);
}

/// `#pragma scalar_storage_order` reaches the parser as a layout marker, in
/// either spelling, and a body naming no order is dropped with a warning.
#[test]
fn test_storage_order_pragma_becomes_a_layout_marker() {
    let (mut tokens, _) = preprocess_str(
        "#pragma scalar_storage_order big-endian\n\
         int a;\n\
         _Pragma(\"scalar_storage_order little-endian\")\n\
         #pragma scalar_storage_order default\n\
         #pragma scalar_storage_order sideways\n\
         int b;\n",
    );
    let pragmas = extract_pragma_directives(&mut tokens);
    let orders: Vec<LayoutPragma> = pragmas.iter().map(|(_, p)| *p).collect();
    assert_eq!(
        orders,
        [
            LayoutPragma::StorageOrder(StorageOrderPragma::Order(ByteOrder::BigEndian)),
            LayoutPragma::StorageOrder(StorageOrderPragma::Order(ByteOrder::LittleEndian)),
            LayoutPragma::StorageOrder(StorageOrderPragma::Default),
        ]
    );
    // The first stands before `int a`, the others after it.
    assert!(pragmas[0].0 < pragmas[1].0);
    // And each one spells itself back for `-E`.
    assert_eq!(
        orders[0].to_pragma_text(),
        "#pragma scalar_storage_order big-endian"
    );
    assert_eq!(
        orders[2].to_pragma_text(),
        "#pragma scalar_storage_order default"
    );
}

/// `#pragma GCC visibility push(...)` and `pop` reach the parser as markers,
/// in either spelling, and each spells itself back for `-E`.
#[test]
fn test_visibility_pragma_becomes_a_parser_marker() {
    let (mut tokens, _) = preprocess_str(
        "#pragma GCC visibility push(hidden)\n\
         int a;\n\
         _Pragma(\"GCC visibility push (protected)\")\n\
         #pragma GCC visibility push(default)\n\
         #pragma GCC visibility push(internal)\n\
         #pragma GCC visibility pop\n\
         int b;\n",
    );
    let pragmas = extract_pragma_directives(&mut tokens);
    let got: Vec<LayoutPragma> = pragmas.iter().map(|(_, p)| *p).collect();
    use SymbolVisibility::*;
    assert_eq!(
        got,
        [
            LayoutPragma::Visibility(VisibilityPragma::Push(Hidden)),
            LayoutPragma::Visibility(VisibilityPragma::Push(Protected)),
            LayoutPragma::Visibility(VisibilityPragma::Push(Default)),
            LayoutPragma::Visibility(VisibilityPragma::Push(Internal)),
            LayoutPragma::Visibility(VisibilityPragma::Pop),
        ]
    );
    // The first stands before `int a`, the others after it.
    assert!(pragmas[0].0 < pragmas[1].0);
    assert_eq!(
        got[1].to_pragma_text(),
        "#pragma GCC visibility push(protected)"
    );
    assert_eq!(got[4].to_pragma_text(), "#pragma GCC visibility pop");
}

/// gcc's warnings for `#pragma GCC visibility`, and what each form still
/// does: gcc pushes before it checks for the `)` and acts before it checks
/// for junk at the end, so those two still push or pop; a `pop` with no
/// `push` before it pops nothing.
#[test]
fn test_visibility_pragma_diagnostics() {
    use SymbolVisibility::Hidden;
    const POP: LayoutPragma = LayoutPragma::Visibility(VisibilityPragma::Pop);
    const PUSH: LayoutPragma = LayoutPragma::Visibility(VisibilityPragma::Push(Hidden));
    let cases: [(&str, &str, &[LayoutPragma]); 11] = [
        (
            "#pragma GCC visibility pop\n",
            "no matching push for '#pragma GCC visibility pop'",
            &[POP],
        ),
        (
            "_Pragma(\"GCC visibility pop\")\n",
            "no matching push for '#pragma GCC visibility pop'",
            &[POP],
        ),
        (
            "#pragma GCC visibility push(bogus)\n",
            "'#pragma GCC visibility push()' must specify 'default', 'internal', 'hidden' or 'protected'",
            &[],
        ),
        (
            "#pragma GCC visibility push()\n",
            "malformed '#pragma GCC visibility push'",
            &[],
        ),
        (
            "#pragma GCC visibility push(1)\n",
            "malformed '#pragma GCC visibility push'",
            &[],
        ),
        (
            "#pragma GCC visibility push hidden\n",
            "missing '(' after '#pragma GCC visibility push' - ignored",
            &[],
        ),
        (
            "#pragma GCC visibility push(hidden\n",
            "missing '(' after '#pragma GCC visibility push' - ignored",
            &[PUSH],
        ),
        (
            "#pragma GCC visibility\n",
            "'#pragma GCC visibility' must be followed by 'push' or 'pop'",
            &[],
        ),
        (
            "#pragma GCC visibility frob\n",
            "'#pragma GCC visibility' must be followed by 'push' or 'pop'",
            &[],
        ),
        (
            "#pragma GCC visibility push(hidden)\n#pragma GCC visibility pop extra\n",
            "junk at end of '#pragma GCC visibility'",
            &[PUSH, POP],
        ),
        (
            "#pragma GCC visibility push(hidden)) extra\n",
            "junk at end of '#pragma GCC visibility'",
            &[PUSH],
        ),
    ];
    for (src, want, acts) in cases {
        let diags = preprocess_diagnostics(src);
        assert!(
            mentions(&diags, &format!("warning: {want}")),
            "{src:?}: no warning {want:?} in {diags:?}"
        );
        let (mut tokens, _) = preprocess_str(src);
        let acted: Vec<LayoutPragma> = extract_pragma_directives(&mut tokens)
            .into_iter()
            .map(|(_, p)| p)
            .collect();
        assert_eq!(acted, acts, "{src:?}");
    }
    let balanced = preprocess_diagnostics(
        "#pragma GCC visibility push(hidden)\n\
         #pragma GCC visibility push ( default )\n\
         #pragma GCC visibility pop\n\
         #pragma GCC visibility pop\n",
    );
    assert!(balanced.is_empty(), "{balanced:?}");
}

/// Preprocess `src` and return every diagnostic it produced.
fn preprocess_diagnostics(src: &str) -> Vec<String> {
    crate::diag::capture_diagnostics();
    preprocess_str(src);
    crate::diag::take_captured_diagnostics()
}

/// Whether any diagnostic line contains `needle`.
fn mentions(lines: &[String], needle: &str) -> bool {
    lines.iter().any(|l| l.contains(needle))
}

/// C17 6.10p1: a `#` that starts a line in an active group begins a
/// directive, and one whose name is none of the directives is invalid. gcc
/// errors, naming the token that follows the `#`.
#[test]
fn test_invalid_directive_is_an_error() {
    for (src, spelled) in [
        ("#foo\nint x;\n", "#foo"),
        ("#foo bar baz\nint x;\n", "#foo"),
        ("#Define X 1\nint x;\n", "#Define"),
        ("#!foo\nint x;\n", "#!"),
        ("#+\nint x;\n", "#+"),
        ("#\"x\"\nint x;\n", "#\"x\""),
    ] {
        let lines = preprocess_diagnostics(src);
        let want = format!("error: invalid preprocessing directive {spelled}");
        assert!(
            lines.iter().any(|l| l.ends_with(&want)),
            "{src:?}: expected {want:?}, got {lines:?}"
        );
    }
}

/// A linemarker's line number must be a number: gcc's error names the token.
#[test]
fn test_linemarker_needs_a_positive_integer() {
    let lines = preprocess_diagnostics("# 12abc\nint x;\n");
    assert!(
        mentions(&lines, "error: \"12abc\" after # is not a positive integer"),
        "{lines:?}"
    );
}

/// The null directive and a linemarker are valid, and a skipped group is
/// only scanned for the directives that nest: gcc says nothing about any of
/// these.
#[test]
fn test_valid_and_skipped_directives_are_quiet() {
    let lines = preprocess_diagnostics(
        "#\n# 33 \"file.c\"\n#123\n#if 0\n#foo\n#!\n#+ bar\n# 12abc\n#endif\nint x;\n",
    );
    assert!(lines.is_empty(), "{lines:?}");
}

/// In assembly `#` also introduces a comment, so a line naming no directive
/// is prose. gcc passes it through without a word.
#[test]
fn test_assembly_leaves_unknown_directives_alone() {
    crate::diag::capture_diagnostics();
    let out = preprocess_asm_file(
        b"# save the frame pointer\n#! odd\n#foo bar\n\tnop\n",
        &Target::host(),
        "t.S",
        &PreprocessConfig::default(),
    );
    let lines = crate::diag::take_captured_diagnostics();
    assert!(out.is_ok(), "{lines:?}");
    assert!(lines.is_empty(), "{lines:?}");
}

/// gcc's alternate keyword spellings are keywords, not macros: they reach
/// the parser as written, `#ifdef` does not see them, and a program's own
/// `#define inline ...` does not reach `__inline`.
#[test]
fn test_gnu_keyword_spellings_are_not_macros() {
    let spellings = "__inline __inline__ __volatile __volatile__ __restrict __restrict__ \
                     __signed __signed__ __extension__";
    let input = format!(
        "{spellings}\n#if defined __inline || defined __inline__ || defined __signed__ \
         || defined __volatile__ || defined __restrict || defined __extension__\nX\n#endif\n\
         #define inline inline Y\n__inline\n"
    );
    let (tokens, idents) = preprocess_str(&input);
    let mut want: Vec<&str> = spellings.split_whitespace().collect();
    want.push("__inline");
    assert_eq!(get_token_strings(&tokens, &idents), want);
}

/// `-fgnu89-inline` predefines `__GNUC_GNU_INLINE__` and not
/// `__GNUC_STDC_INLINE__`; the default is the other way round.
#[test]
fn test_inline_predefine_follows_gnu89_inline() {
    let input =
        "#ifdef __GNUC_GNU_INLINE__\ngnu\n#endif\n#ifdef __GNUC_STDC_INLINE__\nstdc\n#endif\n";
    let run = |gnu89| {
        crate::builtins::configure(false, false, &[], gnu89);
        let (tokens, idents) = preprocess_str(input);
        crate::builtins::configure(false, false, &[], false);
        get_token_strings(&tokens, &idents)
    };
    assert_eq!(run(false), ["stdc"]);
    assert_eq!(run(true), ["gnu"]);
}

/// In assembly a `#` line that names no directive -- a number among them --
/// is passed through, macro-replaced, as gcc's `-lang-asm` does: never a
/// linemarker, so it neither renumbers the lines after it nor joins the next
/// line onto the one before.
#[test]
fn test_assembly_hash_lines_pass_through() {
    let out = preprocess_asm_file(
        b"#define FOO bar\nret\n# 7/12-bit rotation\nand $~63,%rsp\n\
          # 100 \"foo.S\"\n.long __LINE__\n# save FOO\n#if 0\n# 5 x\n#endif\nnop\n",
        &Target::host(),
        "t.S",
        &PreprocessConfig::default(),
    )
    .expect("preprocesses");
    let text = String::from_utf8_lossy(&out.text);
    let lines: Vec<&str> = text
        .lines()
        .map(str::trim)
        .filter(|l| !l.is_empty())
        .collect();
    assert_eq!(
        lines,
        [
            "# 0 \"t.S\"",
            "# 0 \"<built-in>\"",
            "# 0 \"<command-line>\"",
            "# 2 \"t.S\"",
            "ret",
            "# 7/12-bit rotation",
            "and $~63,%rsp",
            "# 100 \"foo.S\"",
            ".long 6",
            "# save bar",
            "nop"
        ],
        "{text}"
    );
}

/// In assembly a `##` that forms no single token leaves its two operands
/// side by side, unspaced, with no diagnostic, as gcc's `-lang-asm` does:
/// the kernel's `.L__sym_size_##name` with `name` a `.macro` parameter
/// `\name`, `initcall##level##.init` in vmlinux.lds.h, and `,##reg`.
#[test]
fn test_assembly_invalid_paste_keeps_both_tokens() {
    crate::diag::capture_diagnostics();
    let out = preprocess_asm_file(
        b"#define SIZE(name) .set .L__sym_size_##name, 4\n\
          #define SEC(level) .section .initcall##level##.init,\"a\"\n\
          #define ARG(a, b) mov a,##b\n\
          SIZE(\\name)\nSEC(1)\nARG(%eax, %ebx)\n",
        &Target::host(),
        "t.S",
        &PreprocessConfig::default(),
    );
    let lines = crate::diag::take_captured_diagnostics();
    assert!(lines.is_empty(), "{lines:?}");
    let text = String::from_utf8_lossy(&out.expect("preprocesses").text).into_owned();
    let lines: Vec<&str> = text
        .lines()
        .map(str::trim)
        .filter(|l| !l.is_empty() && !l.starts_with('#'))
        .collect();
    assert_eq!(
        lines,
        [
            ".set .L__sym_size_\\name, 4",
            ".section .initcall1.init,\"a\"",
            "mov %eax, %ebx"
        ],
        "{text}"
    );
}

/// C17 6.10.1p4 evaluates `#if` in `intmax_t`, where signed overflow is
/// undefined. gcc's default pedwarn "integer overflow in preprocessor
/// expression" covers `+`, `-`, `*`, `/`, unary `-` and a signed left shift
/// that loses bits -- and nothing in the unsigned domain, `%`, a right shift,
/// or an operand that is not evaluated.
#[test]
fn test_if_signed_overflow_is_diagnosed_as_gcc_does() {
    const MAX: &str = "9223372036854775807";
    let cases: &[(String, bool)] = &[
        (format!("{MAX} + 1"), true),
        (format!("-{MAX} - 2"), true),
        (format!("{MAX} * 2"), true),
        (format!("-{MAX} * 2"), true),
        ("4294967296 * 4294967296".to_string(), true),
        (format!("(-{MAX}-1) * -1"), true),
        (format!("(-{MAX}-1) / -1"), true),
        (format!("-(-{MAX}-1)"), true),
        ("1 << 63".to_string(), true),
        ("3 << 62".to_string(), true),
        ("2 << 62".to_string(), true),
        ("1 << 64".to_string(), true),
        ("-1 << 64".to_string(), true),
        ("4 >> -62".to_string(), true),
        ("1 >> -64".to_string(), true),
        ("1 << 18446744073709551615u".to_string(), true),
        (format!("-{MAX} - 1"), false),
        (format!("{MAX} * -1"), false),
        (format!("(-{MAX}-1) % -1"), false),
        (format!("{MAX} + 1u"), false),
        ("18446744073709551615u + 1".to_string(), false),
        ("0u - 1".to_string(), false),
        ("-1 + 0u".to_string(), false),
        ("~0 + 1".to_string(), false),
        ("1 << 62".to_string(), false),
        ("-1 << 1".to_string(), false),
        ("-1 << 63".to_string(), false),
        ("0 << 64".to_string(), false),
        ("1u << 63".to_string(), false),
        ("1u << 64".to_string(), false),
        ("1 >> 64".to_string(), false),
        ("-1 >> 70".to_string(), false),
        ("1 << -1".to_string(), false),
        (format!("0 && {MAX} + 1"), false),
        (format!("1 || {MAX} * 2"), false),
        (format!("0 ? ({MAX} + 1) : 1"), false),
    ];
    let faults: Vec<String> = cases
        .iter()
        .filter_map(|(expr, overflows)| {
            let lines = preprocess_diagnostics(&format!("#if {expr}\n#endif\nint x;\n"));
            let warned = mentions(
                &lines,
                "warning: integer overflow in preprocessor expression",
            );
            let other = lines
                .iter()
                .any(|l| !l.contains("integer overflow in preprocessor expression"));
            (warned != *overflows || other).then(|| format!("#if {expr}: {lines:?}"))
        })
        .collect();
    assert!(faults.is_empty(), "{}", faults.join("\n"));
}

/// The value of an out-of-range shift is gcc's: a negative count shifts the
/// other way, and a count of 64 or more shifts every bit out.
#[test]
fn test_if_shift_values_match_gcc() {
    for cond in [
        "(1 << -1) == 0",
        "(4 >> -1) == 8",
        "(1u << 64) == 0",
        "(1 << 64) == 0",
        "(1 >> 64) == 0",
        "(-1 >> 70) == -1",
        "(-1 << 64) == 0",
        "(1 << 63) < 0",
        "!((4 >> -62) < 0)",
        "(1 >> -64) == 0",
        "(1 << 18446744073709551615u) == 0",
    ] {
        let (tokens, idents) = preprocess_str(&format!("#if {cond}\nyes\n#else\nno\n#endif\n"));
        assert_eq!(get_token_strings(&tokens, &idents), ["yes"], "#if {cond}");
    }
}

/// A substituted argument is spaced as its parameter was in the body: the
/// first token of `-1` stands where `a` stood in `x - a`, after a space.
/// Without it, `-E` printed `x --1` and re-lexing changed the program;
/// libffi's `.org BASE + X * 8` came out as `.org.Lstore_table`.
#[test]
fn test_argument_takes_its_parameters_leading_space() {
    for (src, want) in [
        ("#define F(a) x - a\nF(-1)\n", &[true, true, false][..]),
        ("#define F(a) x -a\nF( -1)\n", &[true, false, false]),
        ("#define P(a) x - a ## b\nP(y)\n", &[true, true]),
    ] {
        let (tokens, _) = preprocess_str(src);
        let spacing: Vec<bool> = tokens
            .iter()
            .filter(|t| !matches!(t.typ, TokenType::StreamBegin | TokenType::StreamEnd))
            .skip(1)
            .map(|t| t.pos.whitespace())
            .collect();
        assert_eq!(spacing, want, "{src:?}");
    }
}

/// A bundled header keeps its name for diagnostics, but a line marker names
/// it as gcc names compiler-supplied text; real files pass through.
#[test]
fn test_bundled_header_marker_is_built_in() {
    let stream = bundled_header_stream("stdarg.h");
    assert_eq!(stream, "<builtin:stdarg.h>");
    assert_eq!(marker_file_name(&stream), "<built-in>");
    assert_eq!(
        marker_file_name("/usr/include/stdio.h"),
        "/usr/include/stdio.h"
    );
    assert_eq!(marker_file_name("<stdin>"), "<stdin>");
}

/// POSIX c17: "-D has lower precedence than -U ... name shall be undefined
/// regardless of the order of the options". A `-D` of a name some `-U` also
/// names is therefore never applied -- and so never diagnosed as redefining
/// another `-D` of it. zstd passes `-DZSTD_LEGACY_SUPPORT=5
/// -UZSTD_LEGACY_SUPPORT -DZSTD_LEGACY_SUPPORT=0` under `-Werror`.
#[test]
fn test_cmdline_define_of_an_undefined_name_is_not_applied() {
    let input = "X Y F(2)\n";
    let mut idents = IdentTable::new();
    let tokens = Tokenizer::new(input.as_bytes(), 0, &mut idents).tokenize();
    let defines = ["X=5", "X=0", "Y=1", "Y=2", "F(a)=a+1", "F(a)=a+2"].map(String::from);
    let undefines = ["X", "F"].map(String::from);
    let config = PreprocessConfig {
        defines: &defines,
        undefines: &undefines,
        ..Default::default()
    };
    let warnings = crate::diag::warning_count();
    let (out, _) = preprocess_collecting(tokens, &Target::host(), &mut idents, "<test>", &config);
    // Y's two definitions differ and no -U names it: that one is reported.
    assert_eq!(crate::diag::warning_count(), warnings + 1);
    assert_eq!(
        get_token_strings(&out, &idents),
        ["X", "2", "F", "(", "2", ")"]
    );
}

/// Run `input` through the preprocessor with these `-U` options, returning
/// the output and how many errors and warnings it raised.
fn preprocess_with_undefines(input: &str, undefines: &[&str]) -> (Vec<String>, u32, u32) {
    let mut idents = IdentTable::new();
    let tokens = Tokenizer::new(input.as_bytes(), 0, &mut idents).tokenize();
    let defines = ["X=1".to_string()];
    let undefines: Vec<String> = undefines.iter().map(|u| u.to_string()).collect();
    let config = PreprocessConfig {
        defines: &defines,
        undefines: &undefines,
        ..Default::default()
    };
    let (errors, warnings) = (crate::diag::error_count(), crate::diag::warning_count());
    let (out, _) = preprocess_collecting(tokens, &Target::host(), &mut idents, "<test>", &config);
    (
        get_token_strings(&out, &idents),
        crate::diag::error_count() - errors,
        crate::diag::warning_count() - warnings,
    )
}

/// A `-U` operand is the operand of an `#undef`, checked as `-D`'s is: a
/// name that is not an identifier is an error, trailing tokens a warning,
/// as in gcc. `-U 1x` was silently ignored.
#[test]
fn test_cmdline_undefine_name_must_be_an_identifier() {
    for bad in ["1x", "-UX", "", "defined"] {
        let (out, errors, _) = preprocess_with_undefines("X\n", &[bad]);
        assert_eq!(errors, 1, "-U {bad:?}");
        assert_eq!(out, ["1"], "-U {bad:?} undefines nothing");
    }
    // `-U a-b` is `#undef a-b`: `a` is undefined, and `-b` is extra.
    let (out, errors, warnings) = preprocess_with_undefines("X\n", &["X-b"]);
    assert_eq!((errors, warnings), (0, 1));
    assert_eq!(out, ["X"]);
    let (out, errors, warnings) = preprocess_with_undefines("X\n", &["X"]);
    assert_eq!((errors, warnings), (0, 0));
    assert_eq!(out, ["X"]);
}

// ============================================================================
// The search chain: gcc's duplicate removal
// ============================================================================

/// A scratch directory holding `a`, `b` and `c`, and `link` naming `a`.
fn search_dirs() -> (plib::tmp::TempDir, impl Fn(&str) -> String) {
    let dir = plib::tmp::Builder::new()
        .prefix("c17_search_chain_unit_")
        .tempdir()
        .unwrap();
    for d in ["a", "b", "c"] {
        std::fs::create_dir(dir.path().join(d)).unwrap();
    }
    #[cfg(unix)]
    std::os::unix::fs::symlink(dir.path().join("a"), dir.path().join("link")).unwrap();
    let root = dir.path().to_path_buf();
    let path = move |d: &str| root.join(d).to_string_lossy().into_owned();
    (dir, path)
}

#[test]
fn test_search_chain_drops_a_repeated_dash_i() {
    let (_dir, p) = search_dirs();
    let chain = search_chain(&[], &[p("a"), p("b"), p("a"), p("a/"), p("b/../a")], &[]);
    assert_eq!(chain.bracket, [p("a"), p("b")]);
    #[cfg(unix)]
    {
        let chain = search_chain(&[], &[p("link"), p("a")], &[]);
        assert_eq!(
            chain.bracket,
            [p("link")],
            "the same directory by a symlink"
        );
    }
}

#[test]
fn test_search_chain_system_directory_wins_over_dash_i() {
    let (_dir, p) = search_dirs();
    let chain = search_chain(&[p("b")], &[p("a"), p("c")], &[p("b"), p("a"), p("b")]);
    assert_eq!(chain.iquote, Vec::<String>::new());
    assert_eq!(chain.bracket, [p("c")]);
    assert_eq!(chain.system, [p("b"), p("a")]);
}

#[test]
fn test_search_chain_last_iquote_joining_dash_i_is_dropped() {
    let (_dir, p) = search_dirs();
    let chain = search_chain(&[p("a"), p("c"), p("a")], &[p("c"), p("b")], &[]);
    // `a` again is a repeat. `c` was not last when gcc weighed it, the
    // repeat still following it, so it stays.
    assert_eq!(chain.iquote, [p("a"), p("c")]);
    let chain = search_chain(&[p("a"), p("c")], &[p("c"), p("b")], &[]);
    assert_eq!(chain.iquote, [p("a")]);
    assert_eq!(chain.bracket, [p("c"), p("b")]);
}

#[test]
fn test_search_chain_keeps_missing_directories_by_name() {
    let (_dir, p) = search_dirs();
    let chain = search_chain(&[], &[p("none"), p("a"), p("none")], &[]);
    assert_eq!(chain.bracket, [p("none"), p("a")]);
}

/// `__GCC_HAVE_DWARF2_CFI_ASM` says whether the unit's call frame
/// information is written as `.cfi_*` directives -- for C and for a `.S` --
/// which is so whenever there is any: unwind tables, or `-g`'s
/// `.debug_frame`. glibc's and the kernel's assembly write their own `.cfi_*`
/// only then.
#[test]
fn test_cfi_asm_macro_follows_the_cfi() {
    use crate::target::Cfi;
    for (cfi, defined) in [
        (Cfi::EhFrame, true),
        (Cfi::DebugFrame, true),
        (Cfi::Omitted, false),
    ] {
        let config = PreprocessConfig {
            cfi,
            ..Default::default()
        };
        let mut idents = IdentTable::new();
        let input = "#ifdef __GCC_HAVE_DWARF2_CFI_ASM\nyes __GCC_HAVE_DWARF2_CFI_ASM\n#endif\n";
        let tokens = Tokenizer::new(input.as_bytes(), 0, &mut idents).tokenize();
        let (out, _) = preprocess_collecting(tokens, &Target::host(), &mut idents, "t.c", &config);
        let numbers: Vec<_> = out.iter().filter(|t| t.typ == TokenType::Number).collect();
        assert_eq!(numbers.len(), usize::from(defined), "{cfi:?}");

        let config = PreprocessConfig {
            cfi,
            ..Default::default()
        };
        let text = preprocess_asm_file(input.as_bytes(), &Target::host(), "t.S", &config)
            .expect("preprocesses")
            .text;
        assert_eq!(
            String::from_utf8_lossy(&text).contains("yes 1"),
            defined,
            "{cfi:?}"
        );
    }
}

/// `-undef` keeps the standard's macros and the dynamic ones, and drops the
/// target's, the system's, gcc's and the options' -- `-D` and the `-imacros`
/// files apply after it, and an `-imacros` file's text is not kept.
#[test]
fn test_undef_and_imacros() {
    let dir = plib::tmp::Builder::new()
        .prefix("c17_pp_undef_")
        .tempdir()
        .unwrap();
    let macros = dir.path().join("m.h");
    std::fs::write(&macros, "#define FROM_IMACROS 7\ntext_of_imacros\n").unwrap();
    let macros = [macros.to_str().unwrap().to_string()];
    let defines = ["USER=3".to_string()];
    let input = "__STDC__ __STDC_VERSION__ __STDC_HOSTED__ __LINE__ __GNUC__ __x86_64__ \
                 __aarch64__ __OPTIMIZE__ __PIC__ linux unix USER FROM_IMACROS\n";
    let words = |undef: bool| -> Vec<String> {
        let config = PreprocessConfig {
            undef,
            imacros: &macros,
            defines: &defines,
            optimization: crate::opt::Optimization::from_flag("2").unwrap(),
            position: crate::target::PositionIndependence::from_flag("-fPIC").unwrap(),
            ..Default::default()
        };
        let mut idents = IdentTable::new();
        let tokens = Tokenizer::new(input.as_bytes(), 0, &mut idents).tokenize();
        let (out, _) = preprocess_collecting(tokens, &Target::host(), &mut idents, "t.c", &config);
        out.iter()
            .filter(|t| !matches!(t.typ, TokenType::StreamBegin | TokenType::StreamEnd))
            .map(|t| show_token(t, &idents))
            .collect()
    };
    assert_eq!(
        words(true),
        [
            "1",
            "201710L",
            "1",
            "1",
            "__GNUC__",
            "__x86_64__",
            "__aarch64__",
            "__OPTIMIZE__",
            "__PIC__",
            "linux",
            "unix",
            "3",
            "7"
        ]
    );
    let all = words(false);
    assert_ne!(all[4], "__GNUC__");
    assert_eq!(all[7], "1", "__OPTIMIZE__");
    assert_eq!(&all[11..], ["3", "7"]);
}

/// The output's comments and strings, in order, preprocessing `input` with
/// `comments` kept.
fn kept_comments(input: &str, comments: Comments) -> Vec<String> {
    let mut idents = IdentTable::new();
    let tokens = Tokenizer::new(input.as_bytes(), 0, &mut idents)
        .keeping_comments(comments.lexed())
        .tokenize();
    let config = PreprocessConfig {
        comments,
        preprocess_only: true,
        ..Default::default()
    };
    let (out, _) = preprocess_collecting(tokens, &Target::host(), &mut idents, "<test>", &config);
    out.iter()
        .filter_map(|t| match (t.typ, &t.value) {
            (TokenType::Comment | TokenType::String, TokenValue::String(s)) => Some(s.clone()),
            _ => None,
        })
        .collect()
}

/// Under `-C` a comment among a macro's arguments is a token of the
/// argument: substituted once per use, spelled by `#`, and a `//` one
/// rewritten `/* */` with gcc's `|` for each `/` beside a `*`.
#[test]
fn test_comments_in_macro_arguments_are_kept() {
    let src = "#define D(x) x x\n#define S(x) #x\n#define I(x) x\n\
               D(1 /* c */)\nS(a /* s */ b)\nI(1 // a/*b*/c\n)\n";
    assert_eq!(
        kept_comments(src, Comments::InText),
        ["/* c */", "/* c */", "a /* s */ b", "/* a|*b*|c*/"]
    );
    assert_eq!(kept_comments(src, Comments::Dropped), ["a b"]);
}

#[test]
fn test_has_include_expands_macro_and_primary_next() {
    let dir = std::env::temp_dir().join(format!("c17_has_inc_{}", std::process::id()));
    let _ = std::fs::remove_dir_all(&dir);
    std::fs::create_dir_all(&dir).unwrap();
    struct Guard(std::path::PathBuf);
    impl Drop for Guard {
        fn drop(&mut self) {
            let _ = std::fs::remove_dir_all(&self.0);
        }
    }
    let _guard = Guard(dir.clone());

    let hdr = dir.join("local_hdr.h");
    std::fs::write(&hdr, "/* empty */\n").unwrap();
    let src_path = dir.join("main.c");
    let src = "\
#define HDR \"local_hdr.h\"
int a = __has_include(\"local_hdr.h\");
int b = __has_include(HDR);
int c = __has_include_next(\"local_hdr.h\");
int d = __has_include_next(HDR);
int e = __has_include(\"missing_hdr.h\");
";
    let mut idents = IdentTable::new();
    let tokens = Tokenizer::new(src.as_bytes(), 0, &mut idents).tokenize();
    let config = PreprocessConfig::default();
    let (out, _) = preprocess_collecting(
        tokens,
        &Target::host(),
        &mut idents,
        src_path.to_str().unwrap(),
        &config,
    );
    let nums: Vec<&str> = out
        .iter()
        .filter_map(|t| match &t.value {
            TokenValue::Number(n) => Some(n.as_str()),
            _ => None,
        })
        .collect();
    assert_eq!(nums, ["1", "1", "1", "1", "0"]);
}

/// `#include EMPTY` where `EMPTY` expands to nothing must report an error
/// rather than panic on an empty token slice.
#[test]
fn test_include_empty_macro_is_error_not_panic() {
    let lines = preprocess_diagnostics("#define EMPTY\n#include EMPTY\nint x;\n");
    assert!(
        lines.iter().any(|l| l.contains("error:")),
        "expected an error for `#include EMPTY`, got: {lines:?}"
    );
}

/// Nested `__VA_OPT__` (including `#__VA_OPT__` inside `__VA_OPT__`) is
/// forbidden by C23 6.10.4.2p2 and must report an error without panicking.
#[test]
fn test_nested_va_opt_reports_error_without_panic() {
    for src in [
        "#define F(...) __VA_OPT__(__VA_OPT__(x))\nF(1)\n",
        "#define F(...) __VA_OPT__(#__VA_OPT__(x))\nF(1)\n",
    ] {
        let lines = preprocess_diagnostics(src);
        assert!(
            lines
                .iter()
                .any(|l| l.contains("__VA_OPT__ may not appear in a __VA_OPT__")),
            "expected nested __VA_OPT__ diagnostic for {src:?}, got: {lines:?}"
        );
    }
}

/// A directory matching an `#include` filename must be skipped so search
/// continues to a later `-I` directory containing the real header file.
#[test]
fn test_include_search_skips_directory_with_same_name() {
    let base = std::env::temp_dir().join(format!("c17_inc_dir_{}", std::process::id()));
    let _ = std::fs::remove_dir_all(&base);
    let d1 = base.join("d1");
    let d2 = base.join("d2");
    std::fs::create_dir_all(d1.join("foo.h")).unwrap();
    std::fs::create_dir_all(&d2).unwrap();
    std::fs::write(d2.join("foo.h"), "#define FOUND_REAL_HEADER 42\n").unwrap();
    struct Guard(std::path::PathBuf);
    impl Drop for Guard {
        fn drop(&mut self) {
            let _ = std::fs::remove_dir_all(&self.0);
        }
    }
    let _guard = Guard(base);

    let src = "#include \"foo.h\"\nint x = FOUND_REAL_HEADER;\n";
    let mut idents = IdentTable::new();
    let tokens = Tokenizer::new(src.as_bytes(), 0, &mut idents).tokenize();
    let include_paths = vec![
        d1.to_string_lossy().into_owned(),
        d2.to_string_lossy().into_owned(),
    ];
    let config = PreprocessConfig {
        include_paths: &include_paths,
        ..Default::default()
    };
    let (out, _) = preprocess_collecting(tokens, &Target::host(), &mut idents, "<test>", &config);
    assert!(
        get_token_strings(&out, &idents).contains(&"42".to_string()),
        "expected header from d2 to be found past directory in d1"
    );
}

/// Multi-character punctuators inside macro-computed `<...>` header names
/// must spell out their characters (`++`, `->`), not `<special:...>`.
#[test]
fn test_macro_computed_angle_include_multi_char_punctuator() {
    let base = std::env::temp_dir().join(format!("c17_inc_punct_{}", std::process::id()));
    let _ = std::fs::remove_dir_all(&base);
    std::fs::create_dir_all(&base).unwrap();
    std::fs::write(base.join("a++.h"), "#define GOT_PLUSPLUS 7\n").unwrap();
    struct Guard(std::path::PathBuf);
    impl Drop for Guard {
        fn drop(&mut self) {
            let _ = std::fs::remove_dir_all(&self.0);
        }
    }
    let _guard = Guard(base.clone());

    let src = "#define H <a++.h>\n#include H\nint x = GOT_PLUSPLUS;\n";
    let mut idents = IdentTable::new();
    let tokens = Tokenizer::new(src.as_bytes(), 0, &mut idents).tokenize();
    let include_paths = vec![base.to_string_lossy().into_owned()];
    let config = PreprocessConfig {
        include_paths: &include_paths,
        ..Default::default()
    };
    let (out, _) = preprocess_collecting(tokens, &Target::host(), &mut idents, "<test>", &config);
    assert!(
        get_token_strings(&out, &idents).contains(&"7".to_string()),
        "expected `<a++.h>` to resolve cleanly"
    );
}

/// Extra tokens after `#else` / `#endif` inside an outer `#if 0` are in a
/// skipped group and must not trigger warnings.
#[test]
fn test_extra_tokens_in_skipped_else_endif_do_not_warn() {
    let lines =
        preprocess_diagnostics("#if 0\n#if 1\n#else junk\n#endif more_junk\n#endif\nint x;\n");
    assert!(
        lines.is_empty(),
        "expected no warnings for skipped #else/#endif, got: {lines:?}"
    );
}

/// Missing `:` in an unevaluated ternary arm in `#if` must respect
/// `suppress_errors` (short-circuited `0 && (1 ? 2)`).
#[test]
fn test_short_circuited_if_ternary_missing_colon() {
    let lines = preprocess_diagnostics("#if 1 ? 2\n#endif\nint x;\n");
    assert!(
        lines.iter().any(|l| l.contains("expected ':'")),
        "expected missing ':' diagnostic in active #if ternary, got: {lines:?}"
    );
}

/// `#line` pointing to the same file or another file must not double-remap
/// `__LINE__` or clobber `__FILE__` when forwarded through nested macros.
#[test]
fn test_line_directive_nested_macros_and_paste() {
    let src = "\
#define LOG_AT(m, f, l) m f l
#define LOG(m) LOG_AT(m, __FILE__, __LINE__)
#define CAT(a, b) a##b
#line 300 \"r1.c\"
LOG(\"same\")
#line 100 \"parse.y\"
LOG(\"other\")
CAT(__LINE__,)
";
    let mut idents = IdentTable::new();
    let stream = diag::init_stream("r1.c");
    let tokens = Tokenizer::new(src.as_bytes(), stream, &mut idents).tokenize();
    let (out, _) = preprocess_collecting(
        tokens,
        &Target::host(),
        &mut idents,
        "r1.c",
        &PreprocessConfig::default(),
    );
    let toks = get_token_strings(&out, &idents);
    assert_eq!(
        toks,
        [
            "\"same\"",
            "\"r1.c\"",
            "300",
            "\"other\"",
            "\"parse.y\"",
            "100",
            "101",
        ]
    );
}

/// Directive diagnostics, `-E -dD`, and `#pragma` lines after `#line` must
/// all report the single presumed location (never physical, never doubled).
#[test]
fn test_line_directive_diagnostics_and_markers() {
    let src = "#line 100 \"foo.y\"\n#define 1x\n#if 1 +\n#endif\nint x;\n";
    let mut idents = IdentTable::new();
    let stream = diag::init_stream("l2.c");
    let tokens = Tokenizer::new(src.as_bytes(), stream, &mut idents).tokenize();
    diag::capture_diagnostics();
    preprocess_collecting(
        tokens,
        &Target::host(),
        &mut idents,
        "l2.c",
        &PreprocessConfig::default(),
    );
    let lines = diag::take_captured_diagnostics();
    assert!(
        lines.iter().any(|l| l.starts_with("foo.y:100:")),
        "expected `#define 1x` diagnostic at foo.y:100, got: {lines:?}"
    );
    assert!(
        lines.iter().any(|l| l.starts_with("foo.y:101:")),
        "expected `#if 1 +` diagnostic at foo.y:101, got: {lines:?}"
    );

    // `-E -dD` and `#pragma` after `#line 100` must not double-apply the delta.
    let src2 = "#line 100\n#define A 1\n#pragma omp parallel\nint x;\n";
    let mut idents2 = IdentTable::new();
    let stream2 = diag::init_stream("l3.c");
    let tokens2 = Tokenizer::new(src2.as_bytes(), stream2, &mut idents2).tokenize();
    let cfg = PreprocessConfig {
        preprocess_only: true,
        keep_definitions: true,
        ..Default::default()
    };
    let (out2, _) = preprocess_collecting(tokens2, &Target::host(), &mut idents2, "l3.c", &cfg);
    let mut rendered = Vec::new();
    crate::token::ppoutput::write_preprocessed(
        &mut rendered,
        &out2,
        &idents2,
        "l3.c",
        crate::token::ppoutput::InitialDefinitions::default(),
        crate::token::ppoutput::Layout {
            markers: true,
            language: LexerMode::C,
            preprocessed: false,
        },
    )
    .unwrap();
    let text = String::from_utf8(rendered).unwrap();
    assert!(
        !text.contains("# 198 "),
        "linemarker delta must not be applied twice: {text}"
    );
    assert!(
        text.contains("# 100 \"l3.c\"\n#define A 1\n#pragma omp parallel\nint x;\n"),
        "unexpected -E -dD output:\n{text}"
    );
}

/// Non-UTF-8 `#include` filenames (on Unix) and Latin-1 comments under `-E -C`
/// must survive byte-for-byte without U+FFFD substitution.
#[test]
fn test_non_utf8_include_and_latin1_comment_preserved() {
    // Latin-1 comment under -E -C.
    let src: &[u8] = b"/* caf\xe9 */\nint x;\n";
    let mut idents = IdentTable::new();
    let stream = diag::init_stream("c1.c");
    let tokens = Tokenizer::new(src, stream, &mut idents)
        .keeping_comments(true)
        .tokenize();
    let cfg = PreprocessConfig {
        preprocess_only: true,
        comments: Comments::InText,
        ..Default::default()
    };
    let (out, _) = preprocess_collecting(tokens, &Target::host(), &mut idents, "c1.c", &cfg);
    let mut rendered = Vec::new();
    crate::token::ppoutput::write_preprocessed(
        &mut rendered,
        &out,
        &idents,
        "c1.c",
        crate::token::ppoutput::InitialDefinitions::default(),
        crate::token::ppoutput::Layout {
            markers: false,
            language: LexerMode::C,
            preprocessed: false,
        },
    )
    .unwrap();
    assert!(
        rendered.windows(6).any(|w| w == b"caf\xe9 *"),
        "expected raw 0xe9 byte in -E -C output, got: {rendered:?}"
    );

    #[cfg(unix)]
    {
        use std::ffi::OsStr;
        use std::os::unix::ffi::OsStrExt;
        let base = std::env::temp_dir().join(format!("c17_nonutf8_inc_{}", std::process::id()));
        let _ = std::fs::remove_dir_all(&base);
        std::fs::create_dir_all(&base).unwrap();
        struct Guard(std::path::PathBuf);
        impl Drop for Guard {
            fn drop(&mut self) {
                let _ = std::fs::remove_dir_all(&self.0);
            }
        }
        let _guard = Guard(base.clone());
        let hdr_path = base.join(OsStr::from_bytes(b"caf\xe9.h"));
        if std::fs::write(&hdr_path, b"#define NONUTF8_HDR 99\n").is_ok() {
            let src_inc: &[u8] = b"#include \"caf\xe9.h\"\nint v = NONUTF8_HDR;\n";
            let mut idents2 = IdentTable::new();
            let s2 = diag::init_stream("u1.c");
            let toks2 = Tokenizer::new(src_inc, s2, &mut idents2).tokenize();
            let inc_dirs = vec![base.to_string_lossy().into_owned()];
            let cfg2 = PreprocessConfig {
                include_paths: &inc_dirs,
                ..Default::default()
            };
            let (out2, _) =
                preprocess_collecting(toks2, &Target::host(), &mut idents2, "u1.c", &cfg2);
            assert!(
                get_token_strings(&out2, &idents2).contains(&"99".to_string()),
                "expected non-UTF-8 header to be included"
            );
        }
    }
}

/// Deeply nested `#if` expressions report a clean diagnostic instead of
/// overflowing the stack, and long chains of unary operators evaluate
/// iteratively.
#[test]
fn test_if_expression_depth_limit_and_iterative_unary() {
    let deep_parens = format!(
        "#if {}1{}\nint ok;\n#endif\n",
        "(".repeat(300),
        ")".repeat(300)
    );
    let lines = preprocess_diagnostics(&deep_parens);
    assert!(
        lines
            .iter()
            .any(|l| l.contains("preprocessor expression nested too deeply")),
        "expected depth-limit diagnostic, got: {lines:?}"
    );

    let many_nots = format!("#if {}1\nint ok = 77;\n#endif\n", "!".repeat(4000));
    let mut idents = IdentTable::new();
    let tokens = Tokenizer::new(many_nots.as_bytes(), 0, &mut idents).tokenize();
    let (out, _) = preprocess_collecting(
        tokens,
        &Target::host(),
        &mut idents,
        "<test>",
        &PreprocessConfig::default(),
    );
    assert!(
        get_token_strings(&out, &idents).contains(&"77".to_string()),
        "4000 nested `!` operators should evaluate iteratively to true"
    );
}

/// `#pragma once` must deduplicate two paths that are hard links to the same
/// file on Unix.
#[cfg(unix)]
#[test]
fn test_pragma_once_deduplicates_hard_links() {
    let base = std::env::temp_dir().join(format!("c17_hardlink_once_{}", std::process::id()));
    let _ = std::fs::remove_dir_all(&base);
    std::fs::create_dir_all(&base).unwrap();
    struct Guard(std::path::PathBuf);
    impl Drop for Guard {
        fn drop(&mut self) {
            let _ = std::fs::remove_dir_all(&self.0);
        }
    }
    let _guard = Guard(base.clone());
    let a = base.join("a.h");
    let b = base.join("hard.h");
    std::fs::write(&a, "#pragma once\nint x;\n").unwrap();
    if std::fs::hard_link(&a, &b).is_ok() {
        let src = "#include \"a.h\"\n#include \"hard.h\"\n";
        let mut idents = IdentTable::new();
        let tokens = Tokenizer::new(src.as_bytes(), 0, &mut idents).tokenize();
        let inc_dirs = vec![base.to_string_lossy().into_owned()];
        let cfg = PreprocessConfig {
            include_paths: &inc_dirs,
            ..Default::default()
        };
        let (out, _) = preprocess_collecting(tokens, &Target::host(), &mut idents, "<test>", &cfg);
        let xs = get_token_strings(&out, &idents)
            .into_iter()
            .filter(|s| s == "x")
            .count();
        assert_eq!(
            xs, 1,
            "hard-linked #pragma once header must include only once"
        );
    }
}

/// Expansion-context recursion control must handle deferred
/// recursion (`DEFER`/`EXPAND`), active-macro inheritance during argument
/// pre-expansion, permanent blue-painting, split calls, and token-pasted
/// self-references identically to GCC and Clang.
#[test]
fn test_expansion_context_recursion_control() {
    let run = |src: &str| -> Vec<String> {
        let mut idents = IdentTable::new();
        let tokens = Tokenizer::new(src.as_bytes(), 0, &mut idents).tokenize();
        let (out, _) = preprocess_collecting(
            tokens,
            &Target::host(),
            &mut idents,
            "<test>",
            &PreprocessConfig::default(),
        );
        get_token_strings(&out, &idents)
    };

    // Deferred recursion (`DEFER` / `EXPAND` idiom used by map-macro / Boost.PP).
    assert_eq!(
        run("#define EMPTY()\n\
             #define DEFER(id) id EMPTY()\n\
             #define EXPAND(...) __VA_ARGS__\n\
             #define REC() x DEFER(REC_I)()()\n\
             #define REC_I() REC\n\
             EXPAND(REC())\n"),
        vec!["x", "x", "REC_I", "(", ")", "(", ")"]
    );

    // Multi-pass deferred evaluation (`EVAL` / `OBSTRUCT` idiom — matches GCC/Clang).
    assert_eq!(
        run("#define EMPTY()\n\
             #define DEFER(id) id EMPTY()\n\
             #define OBSTRUCT(...) __VA_ARGS__ DEFER(EMPTY)()\n\
             #define EVAL(...) EVAL1(EVAL1(__VA_ARGS__))\n\
             #define EVAL1(...) __VA_ARGS__\n\
             #define STEP() a OBSTRUCT(STEP_I)()()\n\
             #define STEP_I() STEP\n\
             EVAL(STEP())\n"),
        vec!["a", "a", "STEP_I", "(", ")", "(", ")"]
    );

    // Mutual recursion across argument pre-expansion: `A` stays active while
    // `F`'s argument `B` is pre-expanded.
    assert_eq!(
        run("#define F(x) x\n\
             #define A F(B)\n\
             #define B A\n\
             A\n"),
        vec!["A"]
    );

    // Permanent blue-painting of a macro name encountered during its own
    // expansion, even when later followed by `(` in another context.
    assert_eq!(
        run("#define EXPAND(x) x\n\
             #define F(x) F\n\
             EXPAND(F(1))(2)\n"),
        vec!["F", "(", "2", ")"]
    );

    // Split call closing outside the expansion re-enables the outer macro.
    assert_eq!(
        run("#define F(x) x\n\
             #define A F(B\n\
             #define B A)\n\
             A)\n"),
        vec!["B"]
    );

    // Token pasting synthesizing an active macro name must still blue-paint it
    // on rescan rather than looping infinitely.
    assert_eq!(
        run("#define CAT(a, b) a ## b\n\
             #define EXPAND(x) x\n\
             #define AB CAT(A, B)\n\
             EXPAND(AB)\n"),
        vec!["AB"]
    );

    // Deferred self-call formed from a macro argument is blue-painted on rescan.
    assert_eq!(
        run("#define EMPTY()\n\
             #define F(x) x\n\
             #define A(x) F(x(1))\n\
             A(A EMPTY())\n"),
        vec!["A", "(", "1", ")"]
    );

    // `__has_include` argument pre-expansion must inherit the enclosing
    // cursor's active macros: matches GCC/Clang,
    // which expand `A` once so `__COUNTER__` reaches 1, not 2.
    assert_eq!(
        run("#define B A\n\
             #define A (__COUNTER__ + __has_include(B))\n\
             #if A\n\
             #endif\n\
             int c = __COUNTER__;\n"),
        vec!["int", "c", "=", "1", ";"]
    );

    // Split-call placemarker paste: `A` closes outside its own expansion,
    // re-enabling `A` for the second call (`A(1))(2)` -> `1 A(2)` (matches GCC/Clang).
    assert_eq!(
        run("#define PASTE(a, b) a ## b\n\
             #define A(x) x PASTE(A, \n\
             A(1))(2)\n"),
        vec!["1", "A", "(", "2", ")"]
    );

    // Mixed unary operators in `#if` evaluate right-to-left iteratively.
    assert_eq!(
        run("#if (!~-1 == 1) && (~!0 == -2) && (-+~0 == 1)\n\
             int ok = 1;\n\
             #endif\n"),
        vec!["int", "ok", "=", "1", ";"]
    );
}

/// Depth-limit overflow inside a short-circuited `#if` operand must still
/// diagnose an error instead of silently swallowing the rest of the line.
#[test]
fn test_if_expression_depth_limit_in_short_circuit_reports_error() {
    let depth = 300;
    let src = format!(
        "#if 0 && {}1{} || 1\nint x = 1;\n#endif\n",
        "(".repeat(depth),
        ")".repeat(depth),
    );
    let mut idents = IdentTable::new();
    let tokens = Tokenizer::new(src.as_bytes(), 0, &mut idents).tokenize();
    let before = crate::diag::error_count();
    let _ = preprocess_collecting(
        tokens,
        &Target::host(),
        &mut idents,
        "<test>",
        &PreprocessConfig::default(),
    );
    assert!(
        crate::diag::error_count() > before,
        "depth overflow inside short-circuited `#if 0 && (...) || 1` must emit an error"
    );
}

/// Self-referential `_Pragma` operand must terminate cleanly via `expand_ahead`
/// blue-painting without looping.
#[test]
fn test_self_referential_pragma_operand_terminates() {
    let src = "#define A _Pragma(A)\nA\n";
    let mut idents = IdentTable::new();
    let tokens = Tokenizer::new(src.as_bytes(), 0, &mut idents).tokenize();
    let before = crate::diag::error_count();
    let _ = preprocess_collecting(
        tokens,
        &Target::host(),
        &mut idents,
        "<test>",
        &PreprocessConfig::default(),
    );
    // `_Pragma(A)` diagnoses the non-string operand once, without hitting the
    // non-termination expansion budget.
    assert!(crate::diag::error_count() > before);
}

#[test]
fn test_header_cache_cross_tu_and_table_switch_safety() {
    let dir = std::env::temp_dir().join(format!("c17_header_cache_test_{}", std::process::id()));
    let _ = std::fs::remove_dir_all(&dir);
    std::fs::create_dir_all(&dir).expect("create temp test dir");
    let hdr = dir.join("item.def");
    std::fs::write(&hdr, "X(alpha, 1)\nX(beta, 2)\n").expect("write header");

    let inc_paths = vec![dir.to_string_lossy().to_string()];
    let cfg = PreprocessConfig {
        include_paths: &inc_paths,
        ..PreprocessConfig::default()
    };
    let src = "\
#define X(n, v) n = v,
#include \"item.def\"
#undef X
#define X(n, v) (v + 10),
#include \"item.def\"
";

    let mut cache = HeaderCache::new();
    let mut shared_idents = IdentTable::new();

    // TU 1 populates the cache; TU 2 replays from cached tokens using the same StringTable.
    let run_tu = |idents: &mut IdentTable, cache: &mut HeaderCache| -> Vec<String> {
        crate::diag::clear_streams();
        let stream = crate::diag::init_stream("<tu>");
        let tokens = Tokenizer::new(src.as_bytes(), stream, idents).tokenize();
        let (out, _) =
            preprocess_collecting_with_cache(tokens, &Target::host(), idents, "<tu>", &cfg, cache);
        out.iter()
            .filter(|t| {
                !matches!(
                    t.typ,
                    TokenType::StreamBegin | TokenType::StreamEnd | TokenType::FileChange
                )
            })
            .map(|t| show_token(t, idents))
            .collect()
    };

    let tu1 = run_tu(&mut shared_idents, &mut cache);
    assert!(
        !cache.file_tokens.is_empty(),
        "clean header should be cached"
    );
    let tu2 = run_tu(&mut shared_idents, &mut cache);
    assert_eq!(tu1, tu2, "cross-TU cached replay must match first TU");

    // Switching to an unrelated StringTable must invalidate cached tokens cleanly
    // instead of handing back stale StringIds.
    let mut other_idents = IdentTable::new();
    other_idents.intern("unrelated_first_symbol");
    let tu3 = run_tu(&mut other_idents, &mut cache);
    assert_eq!(tu1, tu3, "table switch must safely re-tokenize");

    let _ = std::fs::remove_dir_all(&dir);
}

#[test]
fn test_header_cache_skips_headers_with_lexer_errors() {
    let dir =
        std::env::temp_dir().join(format!("c17_header_cache_err_test_{}", std::process::id()));
    let _ = std::fs::remove_dir_all(&dir);
    std::fs::create_dir_all(&dir).expect("create temp test dir");
    let bad_hdr = dir.join("bad.h");
    std::fs::write(&bad_hdr, "int x; /* unterminated comment\n").expect("write bad header");

    let inc_paths = vec![dir.to_string_lossy().to_string()];
    let cfg = PreprocessConfig {
        include_paths: &inc_paths,
        ..PreprocessConfig::default()
    };
    let src = "#include \"bad.h\"\n";
    let mut cache = HeaderCache::new();
    let mut idents = IdentTable::new();

    for round in 0..2 {
        crate::diag::clear_streams();
        let stream = crate::diag::init_stream("<tu>");
        let tokens = Tokenizer::new(src.as_bytes(), stream, &mut idents).tokenize();
        let before = crate::diag::error_count();
        let _ = preprocess_collecting_with_cache(
            tokens,
            &Target::host(),
            &mut idents,
            "<tu>",
            &cfg,
            &mut cache,
        );
        assert!(
            crate::diag::error_count() > before,
            "unterminated comment diagnostic must fire on round {round}"
        );
    }

    let _ = std::fs::remove_dir_all(&dir);
}
