//
// Copyright (c) 2025-2026 Jeff Garzik
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//
// c17 - A POSIX C17 compiler
//

#![recursion_limit = "512"]

use posixutils_cc::aux_info;
use posixutils_cc::builtins;
use posixutils_cc::diag;
use posixutils_cc::f_options::{self, Effect};
use posixutils_cc::float;
use posixutils_cc::ir;
use posixutils_cc::linkargs;
use posixutils_cc::machine;
use posixutils_cc::opt;
use posixutils_cc::os;
use posixutils_cc::parse;
use posixutils_cc::pipeline;
use posixutils_cc::prefix_map::{MapOption, PrefixMap, PrefixMaps};
use posixutils_cc::respfile;
use posixutils_cc::strings;
use posixutils_cc::symbol;
use posixutils_cc::target;
use posixutils_cc::token;
use posixutils_cc::types;
use posixutils_cc::warn_options::{self, Verdict};

use clap::{CommandFactory, FromArgMatches, Parser};
use gettextrs::{gettext, gettext_args};
use std::fs::File;
use std::io::{self, BufWriter, Read, Write};
use std::path::Path;
use std::process::Command;

use strings::StringTable;
use symbol::SymbolTable;
use target::Os;
use target::{classify_std, StdRequest, Target};
use token::{
    preprocess_asm_file, preprocess_collecting, show_token, strip_bom, token_type_name,
    PreprocessConfig,
};

// CLI

#[derive(Parser)]
// `args_override_self`: a flag given twice is the last one winning, not an
// error. cc is driven by build systems that concatenate flag lists, so a
// command line carrying `-w` or `-g` twice is ordinary -- gcc and clang both
// take it -- and refusing it fails the build for a reason the user cannot see
// in their own makefile. Setting it on the command covers every argument at
// once, rather than repeating `overrides_with` on each of the thirty-odd
// flags and being wrong about the thirty-first.
#[command(
    version,
    args_override_self = true,
    about = gettext("c17 - compile standard C programs")
)]
struct Args {
    /// May be empty; `has_input` says when that leaves nothing to do.
    #[arg(help = gettext("Input files"))]
    files: Vec<String>,

    /// Print registered targets
    #[arg(long = "print-targets", help = gettext("Display available target architectures"))]
    print_targets: bool,

    /// Dump tokens (for debugging tokenizer)
    #[arg(long = "dump-tokens", help = gettext("Dump tokens to stdout"))]
    dump_tokens: bool,

    /// Run preprocessor and dump result
    #[arg(short = 'E', help = gettext("Preprocess only, output to stdout"))]
    preprocess_only: bool,

    /// Inhibit the `# <line> "<file>"` markers in `-E` output.
    ///
    /// Wanted whenever the result is read by something that is not a C
    /// compiler -- a linker script, an assembler, a kernel build's generated
    /// headers.
    #[arg(short = 'P', help = gettext("Do not emit line markers in preprocessed output"))]
    no_line_markers: bool,

    /// `-C` keeps the comments of the `-E` output's text, `-CC` (the option
    /// given twice) those of macro definitions too.
    #[arg(short = 'C', action = clap::ArgAction::Count, help = gettext("Keep comments in preprocessed output (-CC: in macros too)"))]
    keep_comments: u8,

    /// Dump every macro definition instead of the preprocessed text (`-dM`).
    #[arg(long = "dM", help = gettext("Dump macro definitions instead of output"))]
    dump_macros: bool,

    /// Keep every `#define` and `#undef` in the preprocessed text (`-dD`).
    #[arg(long = "dD", help = gettext("Keep macro definitions in the output"))]
    dump_definitions: bool,

    /// Write a make rule naming every header the source depends on, instead of
    /// compiling it (`-M`).
    #[arg(short = 'M', help = gettext("Write a make dependency rule instead of compiling"))]
    deps_only: bool,

    /// As `-M`, but leave out headers found on a system path (`-MM`).
    #[arg(long = "MM", help = gettext("Like -M, but omit system headers"))]
    deps_only_user: bool,

    /// Write the dependency rule *as well as* compiling (`-MD`).
    #[arg(long = "MD", help = gettext("Write a dependency rule and still compile"))]
    deps_side: bool,

    /// As `-MD`, but leave out system headers (`-MMD`).
    #[arg(long = "MMD", help = gettext("Like -MD, but omit system headers"))]
    deps_side_user: bool,

    /// Where the dependency rule goes (`-MF`). Defaults to stdout for `-M`
    /// and `-MM`, and to the source renamed `.d` for `-MD` and `-MMD`.
    #[arg(long = "MF", value_name = "file", help = gettext("Write dependencies to <file>"))]
    deps_file: Option<String>,

    /// The rule's target (`-MT`), in place of the source renamed `.o`.
    #[arg(
        long = "MT",
        value_name = "target",
        action = clap::ArgAction::Append,
        help = gettext("Name the dependency rule's target")
    )]
    deps_target: Vec<String>,

    /// Add a bare rule for each header, so removing one does not break the
    /// build until the makefile is regenerated (`-MP`).
    #[arg(long = "MP", help = gettext("Add a phony target for each dependency"))]
    deps_phony: bool,

    /// Treat missing headers as generated files when used with `-M` or `-MM` (`-MG`).
    #[arg(long = "MG", help = gettext("Treat missing headers as generated files"))]
    deps_generated: bool,

    /// gcc's `-aux-info`: record every function declared or defined at file
    /// scope in `<file>`. libselinux's Python binding is generated from it.
    #[arg(
        long = "aux-info",
        value_name = "file",
        help = gettext("Write the declarations of every function to <file>")
    )]
    aux_info: Option<String>,

    /// Process a file as if `#include "<file>"` were the first line
    /// (`-include`). Repeatable, applied in order.
    #[arg(
        long = "include",
        value_name = "file",
        action = clap::ArgAction::Append,
        help = gettext("Process <file> as if it were the first #include")
    )]
    pre_includes: Vec<String>,

    /// Process a file for its macro definitions alone, discarding its text,
    /// before every `-include` (`-imacros`). Repeatable, applied in order.
    #[arg(
        long = "imacros",
        value_name = "file",
        action = clap::ArgAction::Append,
        help = gettext("Take the macros of <file>, discarding its text")
    )]
    imacros: Vec<String>,

    /// `-undef`: predefine only the macros the C standard names.
    #[arg(long = "undef", help = gettext("Predefine no system- or compiler-specific macro"))]
    undef: bool,

    /// Dump AST (for debugging parser)
    #[arg(long = "dump-ast", help = gettext("Parse and dump AST to stdout"))]
    dump_ast: bool,

    /// `-fsyntax-only`: preprocess and parse, diagnose, and write nothing.
    #[arg(long = "fsyntax-only", help = gettext("Check the source for errors; write nothing"))]
    syntax_only: bool,

    /// Dump IR at a named stage (for debugging)
    /// Stages: post-linearize, post-mapping, post-opt, post-lower, all
    /// Bare --dump-ir = post-opt (backward compat)
    #[arg(long = "dump-ir", value_name = "stage", default_missing_value = "post-opt",
          num_args = 0..=1, help = gettext("Dump IR at stage (post-linearize, post-mapping, post-opt, post-lower, all)"))]
    dump_ir: Option<String>,

    /// Filter IR dumps to a specific function name
    #[arg(long = "dump-ir-func", value_name = "name", help = gettext("Only dump IR for this function"))]
    dump_ir_func: Option<String>,

    /// Verbose output (include position info)
    #[arg(
        short = 'v',
        long = "verbose",
        help = gettext("Verbose output with position info")
    )]
    verbose: bool,

    #[arg(short = 'D', action = clap::ArgAction::Append, value_name = "macro", help = gettext("Define a macro (-D name or -D name=value)"))]
    defines: Vec<String>,

    #[arg(short = 'U', action = clap::ArgAction::Append, value_name = "macro", help = gettext("Undefine a macro"))]
    undefines: Vec<String>,

    #[arg(short = 'I', action = clap::ArgAction::Append, value_name = "dir", help = gettext("Add include path"))]
    include_paths: Vec<String>,

    /// Re-root the target's system include directories under this prefix.
    ///
    /// Without it `--target` names the *host's* directories whatever target
    /// was asked for, so cross-compiling anything that includes a system
    /// header fails on the first header that header includes.
    #[arg(long = "sysroot", value_name = "dir", help = gettext("Use dir as the root of the target's system directories"))]
    sysroot: Option<String>,

    /// Include directories searched for `#include "..."` only, ahead of `-I`.
    #[arg(long = "iquote", action = clap::ArgAction::Append, value_name = "dir", help = gettext("Add an include path for #include \"...\" only, searched before -I"))]
    iquote_paths: Vec<String>,

    /// System include directories searched ahead of the target's own.
    #[arg(long = "isystem", action = clap::ArgAction::Append, value_name = "dir", help = gettext("Add a system include path, searched before the target's own"))]
    isystem_paths: Vec<String>,

    /// System include directories searched behind the target's own.
    #[arg(long = "idirafter", action = clap::ArgAction::Append, value_name = "dir", help = gettext("Add a system include path, searched after the target's own"))]
    idirafter_paths: Vec<String>,

    /// Annotate the generated assembly with what each instruction came from.
    #[arg(long = "fverbose-asm", help = gettext("Annotate the generated assembly"))]
    verbose_asm: bool,

    /// Disable all standard include paths (system and builtin), as gcc does.
    #[arg(long = "nostdinc", help = gettext("Disable standard system include paths"))]
    no_std_inc: bool,

    /// Disable builtin include paths only (keep system paths)
    #[arg(long = "nobuiltininc", help = gettext("Disable builtin #include directories"))]
    no_builtin_inc: bool,

    /// Compile and assemble, but do not link
    #[arg(short = 'c', help = gettext("Compile and assemble, but do not link"))]
    compile_only: bool,

    /// Compile only; do not assemble or link (output assembly)
    #[arg(short = 'S', help = gettext("Compile only; output assembly"))]
    asm_only: bool,

    /// Place output in file
    #[arg(short = 'o', value_name = "file", help = gettext("Place output in file"))]
    output: Option<String>,

    /// Generate debug information (DWARF)
    /// Allow multiple -g flags (common in build systems)
    #[arg(short = 'g', action = clap::ArgAction::Count, help = gettext("Generate debug information"))]
    debug: u8,

    /// The unwind-table options (`-f[no-]asynchronous-unwind-tables`,
    /// `-f[no-]unwind-tables`, `-f[no-]exceptions`), as their `-f` names in
    /// command-line order, carried by `preprocess_args_from`.
    #[arg(
        long = "c17-unwind",
        hide = true,
        action = clap::ArgAction::Append,
        value_name = "option",
        value_parser = parse_unwind_option
    )]
    unwind: Vec<String>,

    /// The `-f` options `f_options::CodeOptions` folds, as their `-f` names
    /// in command-line order, carried by `preprocess_args_from`.
    #[arg(
        long = "c17-fopt",
        hide = true,
        action = clap::ArgAction::Append,
        value_name = "option"
    )]
    fopts: Vec<String>,

    /// A member of gcc's `-fpic` family (`-fpic`, `-fPIC`, `-fpie`, `-fPIE`
    /// and their `-fno-` forms), carried in its gcc spelling by
    /// `preprocess_args_from`; the last one given wins.
    #[arg(
        long = "c17-pic",
        hide = true,
        value_name = "flag",
        value_parser = parse_pic_flag,
        overrides_with = "pic_flag"
    )]
    pic_flag: Option<target::PositionIndependence>,

    /// `-ftls-model=<model>`, validated by `preprocess_args_from`; the last
    /// one given wins.
    #[arg(
        long = "c17-tls-model",
        hide = true,
        value_name = "model",
        value_parser = parse_tls_model,
        overrides_with = "tls_model"
    )]
    tls_model: Option<target::TlsModel>,

    /// Produce a shared library
    #[arg(long = "shared", help = gettext("Produce a shared library"))]
    shared: bool,

    /// Target triple (e.g., aarch64-apple-darwin, x86_64-unknown-linux-gnu)
    #[arg(long = "target", value_name = "triple", help = gettext("Target triple for cross-compilation"))]
    target: Option<String>,

    /// Optimization level: `-O0` none, `-O` / `-O1` / `-O2` / `-O3`, plus
    /// `-Os` (size) and `-Og` (debugging). `-O` alone means `-O1`.
    #[arg(short = 'O', default_value = "0", default_missing_value = "1",
          num_args = 0..=1, value_name = "level",
          value_parser = opt::Optimization::from_flag,
          help = gettext("Optimization level"))]
    opt_arg: opt::Optimization,

    /// `-fno-inline` / `-finline`, rewritten by `preprocess_args_from` so the
    /// two spellings share one option and the last occurrence wins.
    #[arg(
        long = "c17-inline",
        hide = true,
        value_name = "enabled",
        overrides_with = "inline_arg"
    )]
    inline_arg: Option<bool>,

    /// `-fsigned-char` / `-funsigned-char` and their `-fno-` inverses,
    /// rewritten by `preprocess_args_from` so the four spellings share one
    /// option and the last occurrence wins, as in GCC. Overrides the
    /// target's default for plain `char`.
    #[arg(
        long = "c17-plain-char",
        hide = true,
        value_name = "signedness",
        value_parser = parse_plain_char,
        overrides_with = "plain_char"
    )]
    plain_char: Option<target::CharSignedness>,

    /// `-fcf-protection[=level]` and `-fno-cf-protection`, rewritten by
    /// `preprocess_args_from` into one option, the last occurrence winning.
    #[arg(
        long = "c17-cf-protection",
        hide = true,
        value_name = "level",
        value_parser = parse_cf_protection,
        overrides_with = "cf_protection"
    )]
    cf_protection: Option<target::CfProtection>,

    /// `-fdebug-prefix-map=`, `-fmacro-prefix-map=` and `-ffile-prefix-map=`,
    /// each carried in its gcc spelling by `preprocess_args_from` so the three
    /// stay in one list in command-line order, which decides which map wins.
    #[arg(
        long = "c17-prefix-map",
        hide = true,
        action = clap::ArgAction::Append,
        value_name = "option",
        allow_hyphen_values = true,
        value_parser = parse_prefix_map
    )]
    prefix_maps: Vec<MapOption>,

    #[arg(short = 'W', action = clap::ArgAction::Append, value_name = "warning",
          help = gettext("Warning flags (e.g., -Wall, -Wextra, -Wno-unused)"))]
    warnings: Vec<String>,

    #[arg(short = 'w', help = gettext("Suppress all warnings"))]
    no_warnings: bool,

    /// C standard dialect, from `-std=` (rewritten by `preprocess_args_from`).
    ///
    /// Hidden because the user-facing spelling is `-std=`, which clap cannot
    /// express directly.
    #[arg(long = "c17-std", hide = true, value_name = "std")]
    c17_std: Option<String>,

    /// Print compilation statistics (for capacity tuning)
    #[arg(long = "stats", help = gettext("Print compilation statistics"))]
    stats: bool,

    #[arg(short = 'L', action = clap::ArgAction::Append, value_name = "dir", help = gettext("Add library search path (passed to linker)"))]
    lib_paths: Vec<String>,

    #[arg(short = 'l', action = clap::ArgAction::Append, value_name = "library", help = gettext("Link library (passed to linker)"))]
    libraries: Vec<String>,

    /// Runtime (dynamic linker) search path — POSIX -R.
    #[arg(short = 'R', action = clap::ArgAction::Append, value_name = "dir", help = gettext("Add directory to the runtime library search path"))]
    run_paths: Vec<String>,

    /// Library binding preference — POSIX -B dynamic|static. Any other
    /// `-B` value is gcc's program prefix, rewritten by
    /// `preprocess_args_from` into `--c17-prefix`.
    #[arg(short = 'B', value_name = "mode",
          value_parser = clap::builder::PossibleValuesParser::new(["dynamic", "static"]),
          help = gettext("Library binding: 'dynamic' or 'static'"))]
    binding: Option<String>,

    /// gcc's `-B<prefix>`: where the assembler and the link's programs and
    /// startup files are looked for first (rewritten by
    /// `preprocess_args_from`), in command-line order.
    #[arg(long = "c17-prefix", action = clap::ArgAction::Append, value_name = "prefix",
          allow_hyphen_values = true, hide = true)]
    prefixes: Vec<String>,

    /// The options `-Wa,` and `-Xassembler` give the assembler, one word
    /// each, in command-line order (rewritten by `preprocess_args_from`).
    #[arg(long = "c17-asm-option", action = clap::ArgAction::Append, value_name = "option",
          allow_hyphen_values = true, hide = true)]
    asm_options: Vec<String>,

    /// The `-f` options gcc takes only for another language, each warned
    /// about as gcc warns once `-w` and `-Werror` are known (rewritten by
    /// `preprocess_args_from`).
    #[arg(long = "c17-other-language", action = clap::ArgAction::Append, value_name = "option",
          allow_hyphen_values = true, hide = true)]
    other_language_options: Vec<String>,

    /// Produce a shared object — POSIX -G. Equivalent to --shared.
    #[arg(short = 'G', help = gettext("Produce a shared object"))]
    shared_object: bool,

    /// Strip symbol and line information from the output — POSIX -s.
    #[arg(short = 's', help = gettext("Strip symbol table and relocation information"))]
    strip: bool,

    /// Enable translation phase 1 trigraph replacement.
    ///
    /// Off by default: the replacement applies everywhere, including inside
    /// string literals, so `"What??!"` would silently become `"What|"`.
    #[arg(long = "trigraphs", help = gettext("Enable trigraph replacement (C17 5.2.1.1)"))]
    trigraphs: bool,

    /// Accept implicit `int` and implicit function declarations as warnings.
    ///
    /// Both were removed by C99 and are errors here by default. This does not
    /// select a dialect -- see `diag::set_permissive`.
    #[arg(long = "fpermissive", help = gettext("Accept pre-C99 implicit int and implicit function declarations"))]
    fpermissive: bool,

    /// Disable recognition of unprefixed standard library functions as builtins.
    #[arg(long = "fno-builtin", help = gettext("Disable builtin function recognition"))]
    fno_builtin: bool,

    /// Disable specific builtin function (GCC compatibility)
    /// Accepts -fno-builtin-FUNC format via preprocess_args
    #[arg(long = "c17-fno-builtin-func", action = clap::ArgAction::Append, value_name = "func", hide = true)]
    fno_builtin_funcs: Vec<String>,

    /// GNU89 inline semantics: a plain `inline` emits an out-of-line body and
    /// `extern inline` does not, which is the opposite of C99's rule.
    #[arg(long = "fgnu89-inline", help = gettext("Use GNU89 inline semantics"))]
    fgnu89_inline: bool,

    /// Undo `-fgnu89-inline`. Accepted so the last flag on the line wins.
    #[arg(long = "fno-gnu89-inline", overrides_with = "fgnu89_inline", help = gettext("Use C99 inline semantics (default)"))]
    fno_gnu89_inline: bool,

    /// `-fno-diagnostics-show-option`: no `[-W<name>]` after a diagnostic.
    #[arg(long = "fno-diagnostics-show-option", overrides_with = "fdiagnostics_show_option", help = gettext("Do not name the option that controls a diagnostic"))]
    fno_diagnostics_show_option: bool,

    /// Undo `-fno-diagnostics-show-option`, the last of the pair winning.
    #[arg(long = "fdiagnostics-show-option", overrides_with = "fno_diagnostics_show_option", help = gettext("Name the option that controls a diagnostic (default)"))]
    fdiagnostics_show_option: bool,

    /// A libm function computed in place need not set `errno` for a domain
    /// error, so `sqrt` keeps no call for a negative argument.
    #[arg(long = "fno-math-errno", help = gettext("Do not set errno after math functions computed in place"))]
    fno_math_errno: bool,

    /// Undo `-fno-math-errno`: the default. Accepted so the last flag on the
    /// line wins.
    #[arg(long = "fmath-errno", overrides_with = "fno_math_errno", help = gettext("Set errno after math functions computed in place (default)"))]
    fmath_errno: bool,

    /// The program does not look at floating-point exception flags, so a
    /// comparison whose answer no operand can change -- `x > +Inf` -- may
    /// be folded although a NaN `x` would have raised `FE_INVALID`.
    #[arg(long = "fno-trapping-math", help = gettext("Assume floating-point operations do not raise exceptions the program observes"))]
    fno_trapping_math: bool,

    /// `-frounding-math`: the program may change the rounding direction, so
    /// only an exact floating-point result is folded.
    #[arg(long = "frounding-math", help = gettext("Fold no floating-point operation whose result depends on the rounding direction"))]
    frounding_math: bool,

    /// Undo `-frounding-math`: the default.
    #[arg(long = "fno-rounding-math", overrides_with = "frounding_math", help = gettext("Assume the default rounding direction (default)"))]
    fno_rounding_math: bool,

    /// `-fno-semantic-interposition`: an exported definition in a shared
    /// object is the one its own calls reach, so its body may be inlined.
    #[arg(long = "fno-semantic-interposition", help = gettext("Assume a shared object's exported functions are not replaced at load time"))]
    fno_semantic_interposition: bool,

    /// Undo `-fno-semantic-interposition`: the default.
    #[arg(long = "fsemantic-interposition", overrides_with = "fno_semantic_interposition", help = gettext("Let another object replace a shared object's exported functions (default)"))]
    fsemantic_interposition: bool,

    /// `-ffunction-sections`: each function in a section of its own.
    #[arg(long = "ffunction-sections", help = gettext("Place each function in a section of its own"))]
    ffunction_sections: bool,

    /// Undo `-ffunction-sections`: the default.
    #[arg(long = "fno-function-sections", overrides_with = "ffunction_sections", help = gettext("Place the functions together in .text (default)"))]
    fno_function_sections: bool,

    /// `-fdata-sections`: each object in a section of its own.
    #[arg(long = "fdata-sections", help = gettext("Place each object in a section of its own"))]
    fdata_sections: bool,

    /// Undo `-fdata-sections`: the default.
    #[arg(long = "fno-data-sections", overrides_with = "fdata_sections", help = gettext("Place the objects together in .data, .bss and .rodata (default)"))]
    fno_data_sections: bool,

    /// `-fcommon`: a tentative definition is a common symbol.
    #[arg(long = "fcommon", help = gettext("Make a tentative definition a common symbol"))]
    fcommon: bool,

    /// Undo `-fcommon`: the default.
    #[arg(long = "fno-common", overrides_with = "fcommon", help = gettext("Make a tentative definition an ordinary definition (default)"))]
    fno_common: bool,

    /// `-fstack-usage`: write each function's stack use to a `.su` file,
    /// as gcc does; see [`stack_usage_file`].
    #[arg(long = "fstack-usage", help = gettext("Write each function's stack use to a .su file"))]
    fstack_usage: bool,

    /// Undo `-fstack-usage`: the default.
    #[arg(long = "fno-stack-usage", overrides_with = "fstack_usage", help = gettext("Write no .su file (default)"))]
    fno_stack_usage: bool,

    /// `-fno-plt`: call a function that may be defined elsewhere through
    /// its GOT entry.
    #[arg(long = "fno-plt", help = gettext("Call external functions through the GOT, not the PLT"))]
    fno_plt: bool,

    /// Undo `-fno-plt`: the default.
    #[arg(long = "fplt", overrides_with = "fno_plt", help = gettext("Call external functions through the PLT (default)"))]
    fplt: bool,

    /// Undo `-fno-trapping-math`: the default. Accepted so the last flag on
    /// the line wins.
    #[arg(long = "ftrapping-math", overrides_with = "fno_trapping_math", help = gettext("Keep every floating-point exception the program can observe (default)"))]
    ftrapping_math: bool,

    /// Extra flags to pass through to the linker (set by preprocess_args)
    #[arg(long = "c17-linker-flag", action = clap::ArgAction::Append, value_name = "flag", hide = true)]
    linker_flags: Vec<String>,

    /// `-pg` or `-p`: call the profiler at every function's entry.
    #[arg(long = "c17-pg", hide = true)]
    profile: bool,

    /// `-fomit-frame-pointer` was the last of it and its `-fno-` form, which
    /// `-pg` forbids.
    #[arg(long = "c17-omit-frame-pointer", hide = true)]
    omit_frame_pointer: bool,

    /// Machine (`-m`) flags captured by preprocess_args, judged against the
    /// target once it is known: see [`check_machine_flags`].
    #[arg(long = "c17-mflag", action = clap::ArgAction::Append, value_name = "flag", hide = true)]
    mflags: Vec<String>,

    /// Apple `-arch <name>` flags captured by preprocess_args, validated
    /// against the target architecture (DRIVER-12).
    #[arg(long = "c17-arch", action = clap::ArgAction::Append, value_name = "arch", hide = true)]
    arch_flags: Vec<String>,

    /// `-fvisibility=`: the visibility of every definition that names none.
    #[arg(long = "c17-visibility", value_name = "visibility", hide = true)]
    default_visibility: Option<String>,

    /// `-x LANG` as it applied to each operand after it, as `LANG:path`
    /// (rewritten by `preprocess_args_from`); see [`Args::lang_of`].
    #[arg(long = "c17-x", action = clap::ArgAction::Append, value_name = "lang:path", hide = true)]
    lang_overrides: Vec<String>,

    /// The options accepted and ignored, each warned about once `-w` and
    /// `-Werror` are known (rewritten by `preprocess_args_from`).
    #[arg(long = "c17-ignored", action = clap::ArgAction::Append, value_name = "option",
          allow_hyphen_values = true, hide = true)]
    ignored_options: Vec<String>,

    /// The `-f` options c17 takes without doing what they ask, each warned
    /// about once `-w` and the `-W` options are known (rewritten by
    /// `preprocess_args_from`).
    #[arg(long = "c17-unsupported", action = clap::ArgAction::Append, value_name = "option",
          allow_hyphen_values = true, hide = true)]
    unsupported_options: Vec<String>,

    /// `-fstack-clash-protection`, last of it and `-fno-` winning, or
    /// `-fstack-check`, its alias (rewritten by `preprocess_args_from`):
    /// probe the stack wherever it could jump the guard page.
    #[arg(long = "c17-stack-clash", hide = true)]
    stack_clash: bool,

    /// The last `--param stack-clash-protection-guard-size=`, rewritten.
    #[arg(long = "c17-stack-clash-guard-size", hide = true, value_name = "log2")]
    stack_clash_guard_size: Option<u32>,

    /// The last `--param stack-clash-protection-probe-interval=`, rewritten.
    #[arg(
        long = "c17-stack-clash-probe-interval",
        hide = true,
        value_name = "log2"
    )]
    stack_clash_probe_interval: Option<u32>,

    /// The last of `-fstack-protector`, its levels and `-fno-stack-protector`
    /// (rewritten by `preprocess_args_from`), as its `-f` name.
    #[arg(
        long = "c17-stack-protector",
        hide = true,
        value_name = "option",
        value_parser = parse_stack_protector
    )]
    stack_protector: Option<target::StackProtector>,

    /// The last `--param ssp-buffer-size=` (rewritten by
    /// `preprocess_args_from`): plain `-fstack-protector`'s threshold.
    #[arg(long = "c17-ssp-buffer-size", hide = true, value_name = "bytes")]
    ssp_buffer_size: Option<u64>,

    /// Set when the winning `-O` flag was `-Ofast` or `-Oz`, so the driver
    /// prints its fallback note once after `-w` has been applied.
    #[arg(long = "c17-opt-note", hide = true, value_name = "kind")]
    opt_note: Option<String>,
}

/// The `-Wno-` name for the "`-std=` was not honoured" warning.
const STD_DIALECT_WARNING: &str = "c17-dialect";

/// Print a warning about the command line, unless `-w` turned warnings off.
///
/// These have no source position -- they are about the invocation, not a
/// translation unit -- so they cannot go through `diag`, which keys everything
/// on a `Position`. They still have to answer to `-w`, or its own help text
/// ("Suppress all warnings") is untrue.
fn driver_warning(msg: &str) {
    if diag::warnings_suppressed() {
        return;
    }
    eprintln!("c17: {}: {}", gettext("warning"), msg);
}

/// A linker input named in a run that links nothing (`-c`, `-S`, `-E`).
///
/// Said whatever the warning options: gcc's driver gives this one under `-w`
/// and leaves it a warning under `-Werror`.
fn unused_linker_input(path: &str) {
    eprintln!(
        "c17: {}: {}: {}",
        gettext("warning"),
        path,
        gettext("linker input file unused because linking not done")
    );
}

/// A command-line problem gcc refuses outright and c17 lets through with a
/// warning: an option it does not know, or one output named for several.
/// Under `-Werror` that leniency is withdrawn -- the warning is an error,
/// tagged as gcc tags a promoted one, and the run fails, as gcc's would --
/// because a configure probe adds `-Werror` exactly to find out whether the
/// compiler accepts what it is given. Answers whether it was an error.
///
/// The warnings gcc's driver gives itself stay [`driver_warning`]s: gcc's
/// `-Werror` does not reach them.
fn driver_leniency(msg: &str) -> bool {
    if diag::warnings_suppressed() || !diag::werror_all() {
        driver_warning(msg);
        return false;
    }
    eprintln!("c17: {}: {} [-Werror]", gettext("error"), msg);
    true
}

impl Args {
    /// Classify `-std=`, if one was given.
    ///
    /// c17 compiles one language, so this cannot select anything -- it only
    /// separates a spelling we recognize from a typo. Returns the offending
    /// spelling on failure so the caller can name it in the diagnostic.
    fn std_request(&self) -> Result<Option<StdRequest>, &str> {
        match &self.c17_std {
            None => Ok(None),
            Some(spec) => classify_std(spec).map(Some).ok_or(spec.as_str()),
        }
    }

    /// Whether the command line names an input for the link alone.
    ///
    /// gcc counts as input files, beside the operands, the `-l` libraries and
    /// the arguments handed to the linker by `-Wl,` and `-Xlinker`, so any of
    /// them with no operand at all still links: binutils' testsuite runs
    /// `$CC -B<dir> -Wl,--version` to learn which `ld` the compiler runs.
    /// Every other link option (`-L`, `-z`, `-static`, ...) is not an input.
    fn has_link_input(&self) -> bool {
        !self.libraries.is_empty()
            || self
                .linker_flags
                .iter()
                .any(|f| f.starts_with("-Wl,") || f == "-Xlinker")
    }

    /// Whether the command line names anything to work on: an input, or
    /// `--print-targets` or `-v`, which need none.
    fn has_input(&self) -> bool {
        !self.files.is_empty() || self.has_link_input() || self.print_targets || self.verbose
    }
}

/// Valid stage names for --dump-ir.
const DUMP_IR_STAGES: &[&str] = &[
    "post-linearize",
    "post-mapping",
    "post-tls",
    "post-opt",
    "post-lower",
    "all",
];

/// Validate --dump-ir stage name. Returns error message if invalid.
fn validate_dump_ir_stage(stage: &str) -> Result<(), String> {
    if DUMP_IR_STAGES.contains(&stage) {
        Ok(())
    } else {
        Err(format!(
            "unknown --dump-ir stage '{}'. Valid stages: {}",
            stage,
            DUMP_IR_STAGES.join(", ")
        ))
    }
}

/// Check if IR should be dumped at the given stage.
fn should_dump_ir(args: &Args, stage: &str) -> bool {
    match args.dump_ir.as_deref() {
        Some("all") => true,
        Some(s) => s == stage,
        None => false,
    }
}

/// Dump IR at a named pipeline stage.
fn dump_ir(args: &Args, module: &ir::Module, types: &types::TypeTable, stage: &str) {
    if !should_dump_ir(args, stage) {
        return;
    }
    eprintln!("=== {} ===", stage);
    match &args.dump_ir_func {
        Some(name) => {
            for func in &module.functions {
                if func.name == *name {
                    print!("{}", func.display(types));
                }
            }
        }
        None => print!("{}", module.display(types)),
    }
}

/// Say which functions the optimizer's fixed-point loop gave up on, and
/// which passes were still changing them: their dumped IR is a snapshot, not
/// a fixed point.
fn note_unconverged(report: &opt::OptReport) {
    for c in &report.unconverged {
        eprintln!(
            "; note: '{}' did not reach a fixed point in {} iterations; still changing: {}",
            c.function,
            c.iterations,
            c.still_changing.join(", ")
        );
    }
}

/// The driver's dumps, `--stats` and `-fstack-usage`, at the pipeline's
/// points of interest.
struct DriverObserver<'a> {
    args: &'a Args,
    path: &'a str,
}

/// Where `-fstack-usage` writes the records of the source operand
/// `source`, named as gcc 13 names it. Compiling only, it is the object or
/// assembly `-o` names with its suffix replaced by `.su`, or the source's
/// basename with `.su` in the current directory. Linking, it is
/// `<output>-<source basename>.su` beside the output, the output being `a`
/// when it is `a.out` or not named, and losing a `.exe` suffix. An output
/// to standard output or `/dev/null` names nothing. Standard input's
/// basename is `-`.
fn stack_usage_file(args: &Args, source: &str) -> std::path::PathBuf {
    let stem = if source == "-" {
        "-".into()
    } else {
        Path::new(source)
            .file_stem()
            .unwrap_or_default()
            .to_string_lossy()
    };
    let output = args
        .output
        .as_deref()
        .filter(|out| !["-", "/dev/null"].contains(out));
    if args.compile_only || args.asm_only {
        return match output {
            Some(out) => Path::new(out).with_extension("su"),
            None => format!("{stem}.su").into(),
        };
    }
    let output = Path::new(output.unwrap_or("a.out"));
    let name = output.file_name().unwrap_or_default().to_string_lossy();
    let base = match name.as_ref() {
        "a.out" => "a",
        name => name.strip_suffix(".exe").unwrap_or(name),
    };
    output.with_file_name(format!("{base}-{stem}.su"))
}

impl pipeline::Observer for DriverObserver<'_> {
    fn parsed(
        &mut self,
        ast: &parse::ast::TranslationUnit,
        strings: &StringTable,
        types: &types::TypeTable,
        symbols: &SymbolTable,
    ) -> io::Result<bool> {
        if let Some(stage) = &self.args.dump_ir {
            if let Err(msg) = validate_dump_ir_stage(stage) {
                return Err(io::Error::new(io::ErrorKind::InvalidInput, msg));
            }
        }
        if let Some(path) = &self.args.aux_info {
            let text = aux_info::records(ast, strings, types, symbols);
            std::fs::write(path, text)
                .map_err(|e| io::Error::new(e.kind(), format!("cannot write '{path}': {e}")))?;
        }
        if self.args.dump_ast {
            println!("{:#?}", ast);
            return Ok(false);
        }
        Ok(true)
    }

    fn linearized(
        &mut self,
        module: &ir::Module,
        strings: &StringTable,
        types: &types::TypeTable,
        symbols: &SymbolTable,
    ) -> bool {
        if self.args.stats {
            print_stats(self.path, strings, types, symbols, module);
        }
        !self.args.syntax_only
    }

    fn stage(
        &mut self,
        stage: &str,
        module: &ir::Module,
        types: &types::TypeTable,
        report: Option<&opt::OptReport>,
    ) -> bool {
        let args = self.args;
        dump_ir(args, module, types, stage);
        if let Some(report) = report {
            if should_dump_ir(args, stage) {
                note_unconverged(report);
            }
        }
        match stage {
            "post-opt" => !(args.dump_ir.is_some() && !should_dump_ir(args, "post-lower")),
            "post-lower" => args.dump_ir.is_none(),
            _ => true,
        }
    }

    fn generated(
        &mut self,
        stack_usage: &[posixutils_cc::arch::stack_usage::StackUsage],
    ) -> io::Result<()> {
        if !self.args.fstack_usage {
            return Ok(());
        }
        let file = stack_usage_file(self.args, self.path);
        let text: String = stack_usage
            .iter()
            .map(|usage| usage.record() + "\n")
            .collect();
        std::fs::write(&file, text).map_err(|e| {
            let file = file.display();
            io::Error::new(e.kind(), format!("cannot write '{file}': {e}"))
        })
    }
}

/// Print compilation statistics for capacity tuning
fn print_stats(
    path: &str,
    strings: &StringTable,
    types: &types::TypeTable,
    symbols: &SymbolTable,
    module: &ir::Module,
) {
    // Calculate function statistics
    let num_functions = module.functions.len();
    let (max_pseudos, max_blocks, max_locals, max_insns) =
        module
            .functions
            .iter()
            .fold((0, 0, 0, 0), |(max_p, max_b, max_l, max_i), func| {
                let max_insns_in_func =
                    func.blocks.iter().map(|b| b.insns.len()).max().unwrap_or(0);
                (
                    max_p.max(func.pseudos.len()),
                    max_b.max(func.blocks.len()),
                    max_l.max(func.locals.len()),
                    max_i.max(max_insns_in_func),
                )
            });

    eprintln!("=== Compilation Statistics: {} ===", path);
    eprintln!("StringTable: {} strings", strings.len());
    eprintln!("TypeTable: {} types", types.len());
    eprintln!("SymbolTable: {} symbols", symbols.len());
    eprintln!("String literals: {}", module.strings.len());
    eprintln!("Globals: {}", module.globals.len());
    eprintln!(
        "Functions: {} (max_pseudos={}, max_blocks={}, max_locals={})",
        num_functions, max_pseudos, max_blocks, max_locals
    );
    eprintln!("Max instructions/block: {}", max_insns);
    eprintln!();
}

/// Where a compiled source operand's object file goes.
enum ObjectName {
    /// `-c`: a named object file the user keeps.
    Keep(String),
    /// Link mode: a temporary this process owns and removes after linking.
    Temp(String),
}

/// What compiling one source operand produced.
enum Compiled {
    /// No object: an early-exit mode (`-E`, `-S`, `--dump-*`) ran instead.
    Nothing,
    /// An object file, plus whether it is a temporary this process must remove.
    Object { path: String, temporary: bool },
}

/// The system header search this invocation asked for.
fn system_search(args: &Args) -> token::preprocess::SystemSearch<'_> {
    token::preprocess::SystemSearch {
        iquote: &args.iquote_paths,
        sysroot: args.sysroot.as_deref(),
        isystem: &args.isystem_paths,
        idirafter: &args.idirafter_paths,
        no_std_inc: args.no_std_inc,
    }
}

/// Destination for `-E` output, removing an uncommitted `-o` file on error.
struct PreprocessSink {
    writer: Box<dyn Write>,
    file_path: Option<String>,
}

impl PreprocessSink {
    fn open(args: &Args, writes: bool) -> io::Result<Self> {
        // Only `-E` may open `args.output`. Every other mode names its own
        // output downstream, and creating the file here would truncate the
        // executable or object a normal compile is about to write. Nor does
        // `-E` when every operand is passed over: gcc then creates no file.
        match args.output.as_deref() {
            Some(_) if args.preprocess_only && !writes => Ok(Self {
                writer: Box::new(io::sink()),
                file_path: None,
            }),
            Some(path) if args.preprocess_only && path != "-" => {
                let file = File::create(path).map_err(|e| {
                    io::Error::new(
                        e.kind(),
                        format!("{path}: {}", plib::diag::io_error_text(&e)),
                    )
                })?;
                Ok(Self {
                    writer: Box::new(BufWriter::new(file)),
                    file_path: Some(path.to_string()),
                })
            }
            _ => Ok(Self {
                writer: Box::new(BufWriter::new(io::stdout())),
                file_path: None,
            }),
        }
    }

    fn flush(mut self) {
        let _ = self.writer.flush();
    }

    fn discard(self) {
        let path = self.file_path;
        drop(self.writer);
        if let Some(path) = path {
            let _ = std::fs::remove_file(path);
        }
    }
}

/// An error from compiling or assembling one operand. `Attributed` already
/// names the failing subject (e.g. `as`, an output path, or `temporary
/// directory`) so the driver prints it without prefixing the input filename
/// (DRIVER-13).
enum StepError {
    Attributed(String),
    Operand(io::Error),
}

impl From<io::Error> for StepError {
    fn from(e: io::Error) -> Self {
        Self::Operand(e)
    }
}

impl StepError {
    fn report(&self, operand: &str) {
        match self {
            Self::Attributed(msg) => eprintln!("c17: {msg}"),
            Self::Operand(e) => eprintln!("c17: {}: {}", operand, plib::diag::io_error_text(e)),
        }
    }
}

/// Scratch directory created on first use so `-E`, `-M`, and `-fsyntax-only`
/// never leave a directory in `TMPDIR` on SIGPIPE or early exit.
struct LazyScratch {
    dir: Option<plib::tmp::TempDir>,
    tracked_files: Vec<plib::tmp::SignalUnlinkGuard>,
}

impl LazyScratch {
    fn new() -> Self {
        Self {
            dir: None,
            tracked_files: Vec::new(),
        }
    }

    fn path(&mut self) -> Result<&Path, StepError> {
        if self.dir.is_none() {
            let td = plib::tmp::Builder::new()
                .prefix("c17-")
                .tempdir()
                .map_err(|e| {
                    StepError::Attributed(format!(
                        "{}: {}",
                        gettext("temporary directory"),
                        plib::diag::io_error_text(&e)
                    ))
                })?;
            self.dir = Some(td);
        }
        Ok(self.dir.as_ref().unwrap().path())
    }

    /// Track a scratch file created inside this directory so POSIX
    /// async-signal-safe `unlink(2)` cleans it before `rmdir(2)` on macOS/BSD.
    fn track_file(&mut self, path: &str) {
        self.tracked_files
            .push(plib::tmp::SignalUnlinkGuard::new(Path::new(path)));
    }
}

/// Where one source operand's product goes.
///
/// The two travel together because the mode picks exactly one of them: an
/// early-exit `-E` writes to `preprocessed` and produces no object, and every
/// other mode fills `object` and never touches the stream.
struct Outputs<'a> {
    object: &'a ObjectName,
    preprocessed: &'a mut dyn Write,
}

impl Args {
    /// Whether any of the `-M` family was asked for.
    fn wants_dependencies(&self) -> bool {
        self.deps_only || self.deps_only_user || self.deps_side || self.deps_side_user
    }

    /// Whether the dependency rule *replaces* the compile (`-M`, `-MM`) rather
    /// than accompanying it (`-MD`, `-MMD`).
    fn dependencies_replace_output(&self) -> bool {
        self.deps_only || self.deps_only_user
    }

    /// Whether headers found on a system path are left out.
    fn dependencies_omit_system(&self) -> bool {
        self.deps_only_user || self.deps_side_user
    }

    /// The comments `-C` and `-CC` keep: only `-E` writes text for them to be
    /// kept in, so a compile drops them as gcc's does.
    fn comments(&self) -> token::preprocess::Comments {
        use token::preprocess::Comments;
        match (
            self.preprocess_only && !self.dump_macros,
            self.keep_comments,
        ) {
            (false, _) | (true, 0) => Comments::Dropped,
            (true, 1) => Comments::InText,
            (true, _) => Comments::InTextAndMacros,
        }
    }
}

/// The preprocessor's options from the command line, as every operand that
/// is preprocessed is given them.
fn preprocess_config<'a>(args: &'a Args, target: &Target) -> PreprocessConfig<'a> {
    PreprocessConfig {
        language: token::lexer::LexerMode::C,
        defines: &args.defines,
        undefines: &args.undefines,
        include_paths: &args.include_paths,
        search: system_search(args),
        no_std_inc: args.no_std_inc,
        no_builtin_inc: args.no_builtin_inc,
        trigraphs: args.trigraphs,
        preprocessed: false,
        comments: args.comments(),
        pre_includes: &args.pre_includes,
        imacros: &args.imacros,
        undef: args.undef,
        dump_macros: args.dump_macros,
        // Only `-E` writes the text the directives are carried into.
        keep_definitions: args.dump_definitions && args.preprocess_only,
        collect_dependencies: args.wants_dependencies(),
        preprocess_only: args.preprocess_only,
        optimization: args.optimization(),
        position: position_independence(args, target),
        isa: target::X86Isa::from_flags(&args.mflags),
        cf_protection: args.cf_protection.unwrap_or_default(),
        exceptions: args.unwind_tables().exceptions(),
        cfi: args.unwind_tables().cfi(target, args.debug > 0),
        macro_prefix_map: args.prefix_maps().macros,
        compile_time: None,
    }
}

/// The options a `.S` (or, under `-E`, a `.s`) is preprocessed with: the
/// command line's, but for trigraphs, which the assembler's preprocessing
/// does not replace, and the dependency rule, which only a `.S` has -- gcc
/// writes none for a `.s`, under `-M` or `-MD`.
fn asm_preprocess_config<'a>(args: &'a Args, target: &Target, path: &str) -> PreprocessConfig<'a> {
    PreprocessConfig {
        language: token::lexer::LexerMode::Assembly,
        trigraphs: false,
        collect_dependencies: args.wants_dependencies() && args.lang_of(path) == Lang::AsmCpp,
        ..preprocess_config(args, target)
    }
}

/// Preprocess an assembler operand under `-E` (or `-M`) and write the text
/// out.
///
/// A `.S` is written as C is, line markers and all, through the same writer:
/// `-P`, `-dM` and `-dD` mean what they mean for C. A `.s` has no directives
/// to act on, so this is a copy for it. Under `-M`/`-MM` the rule is the
/// whole output, so the text is not written.
fn preprocess_asm_operand(
    path: &str,
    args: &Args,
    target: &Target,
    out: &mut dyn Write,
) -> io::Result<()> {
    if args.lang_of(path) != Lang::AsmCpp {
        let preprocessed = preprocess_asm(path, args, target)?;
        if args.dependencies_replace_output() {
            return Ok(());
        }
        out.write_all(&preprocessed)?;
        return out.flush();
    }
    let (content, name) = read_operand(path)?;
    let content = strip_bom(&content);
    let config = asm_preprocess_config(args, target, path);
    let mut strings = StringTable::new();
    let (preprocessed, outcome, _) =
        token::preprocess_asm_collecting(content, target, &mut strings, name, &config);
    if config.collect_dependencies && diag::has_error() == 0 {
        write_dependency_rule(args, path, &outcome.dependencies)?;
    }
    if args.dependencies_replace_output() {
        if diag::has_error() != 0 {
            return Err(io::Error::new(
                io::ErrorKind::InvalidData,
                "preprocessing failed",
            ));
        }
        return Ok(());
    }
    emit_preprocessed(
        args,
        &preprocessed,
        &outcome,
        &strings,
        name,
        pp_layout(args, token::lexer::LexerMode::Assembly, false),
        out,
    )
    .map(|_| ())
}

/// Run the preprocessor over an assembler operand, the `.S` form's first
/// step, and write its dependency rule when one was asked for.
///
/// A BOM is stripped for the same reason it is on every other reader:
/// translation phase 1 has no byte for it, and `as` reads the leading 0xEF as
/// the first character of a mnemonic.
fn preprocess_asm(path: &str, args: &Args, target: &Target) -> io::Result<Vec<u8>> {
    let (content, name) = read_operand(path)?;
    let content = strip_bom(&content);
    // The text goes to `as`, which wants neither `-E`'s line markers nor a
    // `-dM` list: those are written by `preprocess_asm_operand`.
    let config = PreprocessConfig {
        dump_macros: false,
        keep_definitions: false,
        preprocess_only: false,
        ..asm_preprocess_config(args, target, path)
    };
    // Catches #error, a missing include, and friends.
    let preprocessed = preprocess_asm_file(content, target, name, &config).map_err(|e| {
        diag::reset_counts();
        io::Error::new(io::ErrorKind::InvalidData, e.to_string())
    })?;
    if config.collect_dependencies {
        write_dependency_rule(args, path, &preprocessed.dependencies)?;
    }
    Ok(preprocessed.text)
}

/// An operand's bytes, and the name its diagnostics and line markers give
/// it: `-` is standard input, named `<stdin>` as gcc names it.
fn read_operand(path: &str) -> io::Result<(Vec<u8>, &str)> {
    if path == "-" {
        let mut buffer = Vec::new();
        io::stdin().read_to_end(&mut buffer)?;
        Ok((buffer, "<stdin>"))
    } else {
        Ok((std::fs::read(path)?, path))
    }
}

/// Write the make rule for one translation unit, read from the operand
/// `source`.
///
/// The shape is gcc's, which is what a makefile's `include` expects:
/// `target: source header...`, wrapped at a sensible width with a trailing
/// backslash, and -- under `-MP` -- a bare `header:` rule for each
/// header so that deleting a header does not break the build before the
/// makefile is regenerated. Standard input is no file make could find, so
/// it is not a prerequisite, as it is not in gcc's rule: glibc's next `make`
/// stopped at "No rule to make target '<stdin>'".
fn write_dependency_rule(
    args: &Args,
    source: &str,
    dependencies: &[(std::path::PathBuf, bool)],
) -> io::Result<()> {
    let target = dependency_target(args, source);

    let headers: Vec<String> = dependencies
        .iter()
        .filter(|(_, is_system)| !(*is_system && args.dependencies_omit_system()))
        .map(|(path, _)| escape_for_make(without_dot_slash(&path.to_string_lossy())))
        .collect();
    let named_source = (source != "-").then(|| escape_for_make(without_dot_slash(source)));
    let prerequisites: Vec<&String> = named_source.iter().chain(&headers).collect();

    // gcc wraps near 80 columns; the exact column is cosmetic, the
    // backslash-newline is not.
    const WRAP: usize = 72;
    let mut rule = format!("{}:", target);
    let mut column = rule.len();
    for prereq in &prerequisites {
        if column + prereq.len() + 1 > WRAP {
            // gcc continues with " \\" then a single leading space, so the
            // space that separates prerequisites is the one already written.
            rule.push_str(" \\\n");
            column = 0;
        }
        rule.push(' ');
        rule.push_str(prereq);
        column += prereq.len() + 1;
    }
    rule.push('\n');

    if args.deps_phony {
        // Not for the source itself: it is not a header, and a rule for it
        // would shadow the real one.
        for header in &headers {
            rule.push_str(header);
            rule.push_str(":\n");
        }
    }

    match dependency_sink(args, source) {
        Some(path) => std::fs::write(path, rule),
        None => {
            io::stdout().write_all(rule.as_bytes())?;
            io::stdout().flush()
        }
    }
}

/// A prerequisite as gcc names it: without the `./` it may start with --
/// `#include "./x.h"`, or a `-include` found in the working directory.
fn without_dot_slash(mut path: &str) -> &str {
    while let Some(rest) = path.strip_prefix("./") {
        path = rest.trim_start_matches('/');
    }
    path
}

/// A path as make will read it back.
///
/// The rule is written to be `include`d, so a character make gives meaning to
/// has to lose it: an unescaped space in a header path becomes two
/// prerequisites, and an unescaped `$` is variable-expanded when the `.d` is
/// read. gcc's escaping, probed: space and tab take a backslash, `#` takes a
/// backslash, and `$` is doubled.
fn escape_for_make(path: &str) -> String {
    let mut out = String::with_capacity(path.len());
    for c in path.chars() {
        match c {
            ' ' | '\t' | '#' | '\\' => {
                out.push('\\');
                out.push(c);
            }
            '$' => out.push_str("$$"),
            _ => out.push(c),
        }
    }
    out
}

/// The source's name with its directory dropped and its suffix replaced.
///
/// gcc derives both the default target and the default `.d` from the *basename*
/// -- `sub/dep.c` gives `dep.o` and `./dep.d`, not `sub/dep.o` -- which is the
/// same rule `-c` uses for the object file.
fn source_basename_with(source: &str, extension: &str) -> String {
    let stem = Path::new(source).file_stem().unwrap_or_default();
    format!("{}.{}", stem.to_string_lossy(), extension)
}

/// The rule's target.
///
/// `-MT` wins, joined by spaces when repeated, and is used verbatim: it is how
/// a caller writes a target make already understands, so escaping it would be
/// wrong. Otherwise the compiling forms take `-o` -- the object really being
/// built is what the rule is about -- and everything else falls back to the
/// source's basename with `.o`, or to gcc's `-` for standard input.
fn dependency_target(args: &Args, source: &str) -> String {
    if !args.deps_target.is_empty() {
        return args.deps_target.join(" ");
    }
    match &args.output {
        Some(out) if !args.dependencies_replace_output() && out != "-" => escape_for_make(out),
        _ if source == "-" => source.to_string(),
        _ => escape_for_make(&source_basename_with(source, "o")),
    }
}

/// Where the rule goes.
///
/// `-MF` wins outright. For `-M`/`-MM` the rule *is* the output, so `-o` names
/// it and stdout is the fallback. For `-MD`/`-MMD` it is a side output: `-o`'s
/// path with the suffix replaced -- keeping the directory, so `build/foo.o`
/// gives `build/foo.d` -- or the source's basename with `.d` when there is no
/// `-o`. Deriving it from the *source* path, as this did, wrote `./sub/dep.d`
/// for an object the build had asked to put in `build/`.
fn dependency_sink(args: &Args, source: &str) -> Option<std::path::PathBuf> {
    if let Some(file) = &args.deps_file {
        return (file != "-").then(|| std::path::PathBuf::from(file));
    }
    let output = args.output.as_deref().filter(|p| *p != "-");
    if args.dependencies_replace_output() {
        return output.map(std::path::PathBuf::from);
    }
    Some(match output {
        Some(out) => Path::new(out).with_extension("d"),
        None => std::path::PathBuf::from(source_basename_with(source, "d")),
    })
}

/// How `-E` lays out the text of a source in `language`, `preprocessed`
/// when it is a `.i`.
fn pp_layout(
    args: &Args,
    language: token::lexer::LexerMode,
    preprocessed: bool,
) -> token::ppoutput::Layout {
    token::ppoutput::Layout {
        markers: !args.no_line_markers,
        language,
        preprocessed,
    }
}

/// Write the preprocessed token stream for `-E`.
///
/// POSIX c17, STDOUT, requires the output to carry at least one
/// `# <line> "<file>"` line for each file processed via #include, so that a
/// consumer can attribute the text; RATIONALE names makefile
/// dependency generation as the purpose. The markers are gcc's, one for one;
/// see [`token::ppoutput::write_preprocessed`].
///
/// `-dM` asks what the macros are, not what the source becomes, so it
/// replaces the output rather than adding to it.
fn emit_preprocessed(
    args: &Args,
    preprocessed: &[token::lexer::Token],
    outcome: &token::preprocess::PreprocessOutcome,
    strings: &StringTable,
    display_path: &str,
    layout: token::ppoutput::Layout,
    out: &mut dyn Write,
) -> io::Result<Compiled> {
    if args.dump_macros {
        for line in &outcome.macro_definitions {
            writeln!(out, "{}", line)?;
        }
        out.flush()?;
    } else {
        token::ppoutput::write_preprocessed(
            out,
            preprocessed,
            strings,
            display_path,
            token::ppoutput::InitialDefinitions {
                builtin: &outcome.initial_definitions,
                cmdline: &outcome.cmdline_definitions,
            },
            layout,
        )?;
    }
    // Check for preprocessor errors (e.g., #error directive)
    if diag::has_error() != 0 {
        return Err(io::Error::new(
            io::ErrorKind::InvalidData,
            "preprocessing failed",
        ));
    }
    Ok(Compiled::Nothing)
}

fn process_file(
    path: &str,
    args: &Args,
    target: &Target,
    out: &mut Outputs,
    scratch: &Path,
    operand_id: usize,
) -> Result<Compiled, StepError> {
    let (buffer, display_path) = read_operand(path)?;

    // POSIX c17, OPERANDS: a `.i` operand is the output of `c17 -E`, and the
    // processing that produced it "shall not be repeated when the file is
    // compiled". Phases 1 and 2 are part of that processing, so neither runs
    // here; phase 4 is narrowed to GCC's allowlist inside the preprocessor.
    let dot_i = args.lang_of(path) == Lang::Preprocessed;

    // Create shared string table for identifier interning
    let mut strings = StringTable::new();

    let (tokens, _) = pipeline::source_tokens(
        &buffer,
        display_path,
        args.trigraphs,
        dot_i,
        args.comments(),
        &mut strings,
    );

    // Dump raw tokens if requested
    if args.dump_tokens && !args.preprocess_only {
        for token in &tokens {
            if args.verbose {
                println!(
                    "{:>4}:{:<3} {:12} {}",
                    token.pos.line,
                    token.pos.col,
                    token_type_name(token.typ),
                    show_token(token, &strings)
                );
            } else {
                // Skip internal stream markers by token type rather than
                // matching rendered text (which would eat `<identity.h>`, LEXPP-5).
                if !matches!(
                    token.typ,
                    posixutils_cc::token::TokenType::StreamBegin
                        | posixutils_cc::token::TokenType::StreamEnd
                        | posixutils_cc::token::TokenType::FileChange
                ) {
                    print!("{} ", show_token(token, &strings));
                }
            }
        }
        if !args.verbose {
            println!();
        }
        return Ok(Compiled::Nothing);
    }

    let prefix_maps = args.prefix_maps();

    // Preprocess (may add new identifiers from included files)
    let (preprocessed, outcome) = preprocess_collecting(
        tokens,
        target,
        &mut strings,
        path,
        &PreprocessConfig {
            preprocessed: dot_i,
            ..preprocess_config(args, target)
        },
    );

    // The dependency rule is a property of preprocessing, so it is written
    // here whichever form asked for it -- before `-E` decides what to print,
    // and before compilation, which `-MD`/`-MMD` do not suppress. Match gcc
    // by suppressing `.d` emission when preprocessing failed.
    if args.wants_dependencies() {
        if diag::has_error() == 0 {
            write_dependency_rule(args, path, &outcome.dependencies)?;
        }
        if args.dependencies_replace_output() {
            // `-M` and `-MM` produce the rule *instead of* anything else --
            // but a rule built from a translation unit that did not
            // preprocess is incomplete, and exiting 0 would have a makefile
            // record it as authoritative.
            if diag::has_error() != 0 {
                return Err(StepError::Operand(io::Error::new(
                    io::ErrorKind::InvalidData,
                    "preprocessing failed",
                )));
            }
            return Ok(Compiled::Nothing);
        }
    }

    if args.preprocess_only {
        return Ok(emit_preprocessed(
            args,
            &preprocessed,
            &outcome,
            &strings,
            display_path,
            pp_layout(args, token::lexer::LexerMode::C, dot_i),
            out.preprocessed,
        )?);
    }

    // A shared object gets shared-object code whatever the `-fpic` family
    // said. gcc compiles `-shared` alone as a PIE, which a shared object
    // cannot always hold.
    let position = position_independence(args, target);
    let tls = target::TlsPolicy {
        shared_code: producing_shared(args) || position.is_shared_code(),
        floor: args.tls_model.unwrap_or_default(),
    };
    let codegen_opts = pipeline::CodegenOptions {
        optimization: args.optimization(),
        math_errno: !args.fno_math_errno,
        debug: args.debug > 0,
        trapping_math: !args.fno_trapping_math,
        fp_rounding: if args.frounding_math {
            float::FpRounding::Dynamic
        } else {
            float::FpRounding::ToNearest
        },
        default_visibility: args
            .default_visibility
            .as_deref()
            .and_then(crate::token::preprocess::SymbolVisibility::from_word),
        tls,
        pic: producing_shared(args) || position.is_pic(),
        semantic_interposition: !args.fno_semantic_interposition,
        layout: target::ObjectLayout {
            function_sections: args.ffunction_sections,
            data_sections: args.fdata_sections,
            common: args.fcommon,
            plt: !args.fno_plt,
        },
        cfi: args.unwind_tables().cfi(target, args.debug > 0),
        exceptions: args.unwind_tables().exceptions(),
        verbose_asm: args.verbose_asm,
        cf_protection: args.cf_protection.unwrap_or_default(),
        stack_clash: args.stack_clash.then(|| args.stack_clash_params()),
        profiling: args
            .profile
            .then(|| target::Profiling::from_flags(&args.mflags)),
        stack_protector: target::StackProtection {
            level: args.stack_protector.unwrap_or_default(),
            buffer_size: args
                .ssp_buffer_size
                .unwrap_or(target::StackProtection::DEFAULT_BUFFER_SIZE),
        },
        source_name: path,
        debug_prefix_map: &prefix_maps.debug,
        // Validated where the target was decided.
        code: f_options::CodeOptions::from_names(&args.fopts, target)
            .expect("the -f options were checked"),
    };
    let compiled = pipeline::compile_tokens(
        preprocessed,
        &strings,
        target,
        &codegen_opts,
        &mut DriverObserver { args, path },
    )?;
    let Some(asm) = compiled else {
        return Ok(Compiled::Nothing);
    };

    // Determine output file names
    // For stdin ("-"), use "stdin" as the default stem
    let stem = if path == "-" {
        "stdin"
    } else {
        let input_path = Path::new(path);
        input_path
            .file_stem()
            .unwrap_or_default()
            .to_str()
            .unwrap_or("a")
    };

    if args.asm_only {
        // Output assembly
        let asm_file = args.output.clone().unwrap_or_else(|| format!("{}.s", stem));
        if asm_file == "-" {
            // Write to stdout without panicking on EPIPE/ENOSPC so scratch cleanup runs.
            let mut stdout = io::stdout().lock();
            stdout.write_all(asm.as_bytes())?;
            stdout.flush()?;
        } else {
            let mut file = File::create(&asm_file).map_err(|e| {
                StepError::Attributed(format!("{asm_file}: {}", plib::diag::io_error_text(&e)))
            })?;
            if let Err(e) = file.write_all(asm.as_bytes()) {
                drop(file);
                let _ = std::fs::remove_file(&asm_file);
                return Err(StepError::Attributed(format!(
                    "{asm_file}: {}",
                    plib::diag::io_error_text(&e)
                )));
            }
            if args.verbose {
                eprintln!("{}: {}", gettext("wrote assembly to"), asm_file);
            }
        }
        return Ok(Compiled::Nothing);
    }

    // Write the assembly to a scratch file for the assembler. It lives in the
    // per-run scratch directory, so the name only has to be unique within this
    // process — several operands are compiled in one run now.
    let temp_asm = scratch_path(scratch, operand_id, stem, "s");
    let _asm_guard = plib::tmp::SignalUnlinkGuard::new(Path::new(&temp_asm));
    {
        let mut file = File::create(&temp_asm).map_err(|e| {
            StepError::Attributed(format!("{temp_asm}: {}", plib::diag::io_error_text(&e)))
        })?;
        file.write_all(asm.as_bytes()).map_err(|e| {
            StepError::Attributed(format!("{temp_asm}: {}", plib::diag::io_error_text(&e)))
        })?;
    }

    // Assemble. The caller decided where the object goes; this function no
    // longer links, so that one link can cover every operand — POSIX EXAMPLE 1
    // and EXAMPLE 3 both combine sources with objects and libraries.
    let (obj_file, temporary) = match out.object {
        ObjectName::Keep(p) => (p.clone(), false),
        ObjectName::Temp(p) => (p.clone(), true),
    };

    let status =
        AssemblerCommand::new(target.os, &args.asm_settings(), &temp_asm, &obj_file).run()?;

    let _ = std::fs::remove_file(&temp_asm);

    if !status.success() {
        return Err(StepError::Operand(io::Error::other("assembler failed")));
    }

    if args.verbose && !temporary {
        eprintln!("{}: {}", gettext("wrote object file to"), obj_file);
    }

    Ok(Compiled::Object {
        path: obj_file,
        temporary,
    })
}

/// One entry on the resolved link line.
///
/// This is `linkargs::LinkArg` after each source operand has been replaced by
/// the object it compiled to, and each non-link operand dropped.
enum LinkItem {
    Object(String),
    LibPath(String),
    Library(String),
    RunPath(String),
    /// An argument for the host driver's link step -- `-Wl,...`, `-pthread`,
    /// `-rdynamic` -- in its place among the others: `-Wl,--whole-archive`
    /// governs the archives after it.
    Flag(String),
}

/// How `-s` removes the symbol table from the linked executable.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum StripBy {
    /// The linker does it: `-s` is passed through to GNU ld.
    LinkerFlag,
    /// `strip` runs on the output: Apple's ld64 accepts `-s` but ignores it
    /// as obsolete, leaving every symbol in place.
    StripTool,
}

impl StripBy {
    fn for_os(os: Os) -> Self {
        match os {
            Os::MacOS => StripBy::StripTool,
            Os::Linux | Os::FreeBSD => StripBy::LinkerFlag,
        }
    }
}

/// The host driver option that leads the link line and says what kind of
/// file it makes.
///
/// A static link is never `-pie`: gcc's answer to `-pie -static` is a
/// fixed-address static executable, and c17 compiles position-independent
/// code by default, which is what makes `-pie` the default here. Only
/// `-static-pie` asks for both.
///
/// `None` for an executable on macOS: a Mach-O executable is always
/// position independent there, and Apple's driver answers `-pie` and
/// `-no-pie` alike with "argument unused during compilation". A `-static`,
/// `-static-pie`, `-pie` or `-no-pie` on the command line still reaches it
/// as written, among the other linker flags.
fn link_mode_flag(args: &Args, target: &Target) -> Option<&'static str> {
    let has = |flag: &str| args.linker_flags.iter().any(|f| f == flag);
    // `-r` links a relocatable object: the host driver passes it to the
    // linker with no startup files or libraries, and the linker refuses it
    // beside `-pie`.
    if has("-r") {
        return None;
    }
    Some(if producing_shared(args) {
        "-shared"
    } else if target.os == Os::MacOS {
        return None;
    } else if has("-static-pie") {
        "-static-pie"
    } else if has("-static") || !link_pie(args, target) {
        "-no-pie"
    } else {
        "-pie"
    })
}

/// Whether an executable is linked as a PIE: as the last of `-pie` and
/// `-no-pie` says, or else as the code was compiled. gcc links a PIE by
/// default even after `-fno-pic`, which works only if the objects happen to
/// be position independent; c17 links position-dependent code into the
/// executable it was compiled for.
fn link_pie(args: &Args, target: &Target) -> bool {
    match args
        .linker_flags
        .iter()
        .rev()
        .find(|f| *f == "-pie" || *f == "-no-pie")
    {
        Some(flag) => flag == "-pie",
        None => position_independence(args, target).is_pic(),
    }
}

/// Link `link_line` into `exe_file`, preserving the order given.
fn link_objects(
    link_line: &[LinkItem],
    exe_file: &str,
    args: &Args,
    target: &Target,
) -> io::Result<()> {
    let mut link_cmd = linkargs::host_driver();
    if let Some(mode) = link_mode_flag(args, target) {
        link_cmd.arg(mode);
    }
    link_cmd.args(["-o", exe_file]);
    // gcc's `-B` prefixes, for the host driver to find the linker and the
    // startup files in, as gcc's own driver would: glibc links its shared
    // objects with `-B$(csu-objpfx)` to take its fresh `crti.o`.
    link_cmd.args(args.prefixes.iter().map(|p| format!("-B{p}")));

    // -B selects which form of a library `-l` prefers. GNU ld spells this
    // -Bstatic / -Bdynamic and it is positional, so it goes ahead of the
    // libraries it governs.
    //
    // Apple's linker has neither spelling and rejects both outright — it has
    // no general way to say "prefer the archive", only naming the .a directly.
    // Dynamic is what it does anyway, so honoring `-B dynamic` there means
    // emitting nothing; `-B static` cannot be honored, and saying so is better
    // than a link that silently ignores it.
    let gnu_binding = target.os != Os::MacOS;
    match args.binding.as_deref() {
        Some("static") if gnu_binding => {
            link_cmd.arg("-Wl,-Bstatic");
        }
        Some("static") => {
            driver_warning(&gettext(
                "-B static: this platform's linker cannot prefer archives",
            ));
        }
        Some("dynamic") if gnu_binding => {
            link_cmd.arg("-Wl,-Bdynamic");
        }
        _ => {}
    }

    // Emit the recovered link line in argument order: a library is searched
    // where its name was encountered, not after every object.
    //
    // `-L` directories accumulate as we go, because a standard library is
    // resolved against the paths that precede its `-l` and no others
    // (POSIX c17, OPTIONS, -l).
    let mut lib_paths_so_far: Vec<String> = Vec::new();
    for item in link_line {
        match item {
            LinkItem::Object(p) => {
                link_cmd.arg(p);
            }
            LinkItem::LibPath(d) => {
                lib_paths_so_far.push(d.clone());
                link_cmd.arg(format!("-L{}", d));
            }
            LinkItem::Library(l) => {
                // One of the seven POSIX standard libraries that this host
                // does not ship is satisfied by libc, which the host driver
                // links anyway -- so the name is dropped rather than passed on
                // to fail. Every other name goes through untouched.
                if linkargs::drop_standard_library(l, &lib_paths_so_far) {
                    if args.verbose {
                        eprintln!(
                            "c17: {}: -l {}",
                            gettext("standard library provided by the C library"),
                            l
                        );
                    }
                    continue;
                }
                link_cmd.arg(format!("-l{}", l));
            }
            LinkItem::RunPath(d) => {
                // Pass via `-Xlinker` rather than `-Wl,-rpath,<d>` so commas in
                // the directory path are not split into extra linker options.
                link_cmd.args(["-Xlinker", "-rpath", "-Xlinker", d]);
            }
            LinkItem::Flag(f) => {
                link_cmd.arg(f);
            }
        }
    }

    // -B governs only the libraries named on the command line. The host driver
    // appends its own (libc, libgcc_s) after everything here, and those are not
    // usually available as archives, so binding is restored before them.
    if args.binding.as_deref() == Some("static") && gnu_binding {
        link_cmd.arg("-Wl,-Bdynamic");
    }

    if target.os == Os::MacOS {
        if let Some(ref sdk) = args.sysroot {
            link_cmd.args(["-isysroot", sdk]);
        }
        for flag in &args.mflags {
            if flag.starts_with("-mmacosx-version-min=") {
                link_cmd.arg(flag);
            }
        }
    }

    let strip = args.strip.then(|| StripBy::for_os(target.os));
    if strip == Some(StripBy::LinkerFlag) {
        link_cmd.arg("-s");
    }

    let driver_prog = linkargs::host_driver_program();
    let status = link_cmd.status().map_err(|e| {
        io::Error::new(
            e.kind(),
            format!("{driver_prog}: {}", plib::diag::io_error_text(&e)),
        )
    })?;
    if !status.success() {
        return Err(io::Error::other("linker failed"));
    }

    if strip == Some(StripBy::StripTool) {
        let strip_status = Command::new("strip").arg(exe_file).status().map_err(|e| {
            io::Error::new(
                e.kind(),
                format!("strip: {}", plib::diag::io_error_text(&e)),
            )
        })?;
        if !strip_status.success() {
            return Err(io::Error::other("strip failed"));
        }
    }

    if args.verbose {
        eprintln!("{}: {}", gettext("linked to"), exe_file);
    }
    Ok(())
}

impl Args {
    /// What `path` is to be read as: what the last `-x` before it said, or
    /// else what its suffix says.
    fn lang_of(&self, path: &str) -> Lang {
        let overridden = self.lang_overrides.iter().rev().find_map(|o| {
            o.split_once(':')
                .filter(|(_, p)| *p == path)
                .map(|(l, _)| l)
        });
        match overridden {
            Some("c") => Lang::C,
            Some("cpp-output") => Lang::Preprocessed,
            Some("assembler") => Lang::Asm,
            Some(_) => Lang::AsmCpp,
            None => lang_by_suffix(path),
        }
    }

    /// One value, so that what the optimizer does and what `__OPTIMIZE__`,
    /// `__OPTIMIZE_SIZE__` and `__NO_INLINE__` claim cannot drift apart.
    fn optimization(&self) -> opt::Optimization {
        let mut opt = self.opt_arg;
        if let Some(enabled) = self.inline_arg {
            opt.set_inlining(enabled);
        }
        opt
    }

    /// The maps the `-f*-prefix-map=` options build, in command-line order.
    fn prefix_maps(&self) -> PrefixMaps {
        PrefixMaps::from_options(&self.prefix_maps)
    }

    /// The `--param`s of `-fstack-clash-protection`.
    fn stack_clash_params(&self) -> target::StackClash {
        target::StackClash {
            guard_size: self.stack_clash_guard_size,
            probe_interval: self.stack_clash_probe_interval,
        }
    }

    /// What the unwind-table options ask for, `-fexceptions` among them.
    fn unwind_tables(&self) -> target::UnwindTables {
        target::UnwindTables::from_names(&self.unwind)
    }
}

/// The value of the internal `--c17-plain-char` option.
fn parse_plain_char(s: &str) -> Result<target::CharSignedness, String> {
    match s {
        "signed" => Ok(target::CharSignedness::Signed),
        "unsigned" => Ok(target::CharSignedness::Unsigned),
        _ => Err(format!("invalid plain char signedness '{s}'")),
    }
}

/// The value of the internal `--c17-cf-protection` option: a level already
/// validated by `preprocess_args_from`.
fn parse_cf_protection(s: &str) -> Result<target::CfProtection, String> {
    target::CfProtection::from_level(s).ok_or_else(|| format!("invalid cf-protection level '{s}'"))
}

/// The value of the internal `--c17-unwind` option: the `-f` name of an
/// unwind-table option.
fn parse_unwind_option(s: &str) -> Result<String, String> {
    match target::UnwindTables::default().after(s) {
        Some(_) => Ok(s.to_string()),
        None => Err(format!("not an unwind-table option: '{s}'")),
    }
}

/// The value of the internal `--c17-stack-protector` option: the `-f` name
/// of a stack-protector level.
fn parse_stack_protector(s: &str) -> Result<target::StackProtector, String> {
    target::StackProtector::from_option(s).ok_or_else(|| format!("not a stack protector: '{s}'"))
}

/// The value of the internal `--c17-pic` option: a member of the `-fpic`
/// family, in its gcc spelling.
fn parse_pic_flag(s: &str) -> Result<target::PositionIndependence, String> {
    target::PositionIndependence::from_flag(s).ok_or_else(|| format!("not a -fpic option: '{s}'"))
}

/// The value of the internal `--c17-tls-model` option: a model name already
/// validated by `preprocess_args_from`.
fn parse_tls_model(s: &str) -> Result<target::TlsModel, String> {
    target::TlsModel::from_name(s).ok_or_else(|| format!("unknown TLS model '{s}'"))
}

/// The model a `-ftls-model=` option names, as the value of
/// `--c17-tls-model`. A name gcc does not know is an error, in its words.
fn tls_model_name(model: &str) -> &str {
    if model.is_empty() {
        eprintln!("c17: error: missing argument to '-ftls-model='");
        std::process::exit(1);
    }
    if target::TlsModel::from_name(model).is_none() {
        eprintln!("c17: error: unknown TLS model '{model}'");
        eprintln!(
            "c17: note: valid arguments to '-ftls-model=' are: {}",
            target::TlsModel::NAMES
        );
        std::process::exit(1);
    }
    model
}

/// The value of the internal `--c17-prefix-map` option: a prefix-map
/// option in its gcc spelling, already validated by `preprocess_args_from`.
fn parse_prefix_map(s: &str) -> Result<MapOption, String> {
    MapOption::parse(s).unwrap_or_else(|| Err(format!("not a prefix map: '{s}'")))
}

/// The plain-`char` signedness a GCC `-f` flag selects, as the value of
/// `--c17-plain-char`: `-fno-signed-char` means unsigned and
/// `-fno-unsigned-char` means signed.
fn plain_char_flag(arg: &str) -> Option<&'static str> {
    match arg {
        "-fsigned-char" | "-fno-unsigned-char" => Some("signed"),
        "-funsigned-char" | "-fno-signed-char" => Some("unsigned"),
        _ => None,
    }
}

/// The level a `-fcf-protection` spelling selects, as the value of
/// `--c17-cf-protection`. The bare flag is gcc's `full`, and
/// `-fno-cf-protection` is `none`. A level gcc does not know is an error, in
/// its words.
fn cf_protection_level(arg: &str) -> &str {
    let level = match arg {
        "-fno-cf-protection" => "none",
        "-fcf-protection" => "full",
        _ => match arg.strip_prefix("-fcf-protection=") {
            Some(level) => level,
            None => {
                eprintln!("c17: {}: {}", gettext("unrecognized option"), arg);
                std::process::exit(1);
            }
        },
    };
    if target::CfProtection::from_level(level).is_none() {
        eprintln!(
            "c17: {}: {}",
            gettext("unknown Control-Flow Protection Level"),
            level
        );
        std::process::exit(1);
    }
    level
}

fn is_valid_opt_level(s: &str) -> bool {
    matches!(s, "s" | "z" | "fast" | "g")
        || (!s.is_empty() && s.bytes().all(|b| b.is_ascii_digit()))
}

/// Preprocess this process's command-line arguments for gcc compatibility.
///
/// `@file` response files are expanded first, so the rewriting below, clap and
/// `linkargs::scan` all read the same, complete argument vector.
fn preprocess_args() -> Vec<String> {
    match respfile::expand(plib::optarg::args_utf8("c17")).and_then(preprocess_args_from) {
        Ok(argv) => argv,
        Err(e) => {
            eprintln!("c17: {e}");
            std::process::exit(1);
        }
    }
}

/// gcc's one-dash spellings of the options `Args` declares long, because
/// clap would read `-include` as the short cluster `-i -n -c ...`. The
/// pre-pass hands each to clap with a second dash; everything else that
/// reports an option names it as written here.
const GCC_ONE_DASH_LONG: &[&str] = &[
    "-aux-info",
    "-dD",
    "-dM",
    "-fcommon",
    "-fdata-sections",
    "-fdiagnostics-show-option",
    "-ffunction-sections",
    "-fgnu89-inline",
    "-fmath-errno",
    "-fno-builtin",
    "-fno-common",
    "-fno-data-sections",
    "-fno-diagnostics-show-option",
    "-fno-function-sections",
    "-fno-gnu89-inline",
    "-fno-math-errno",
    "-fno-plt",
    "-fno-rounding-math",
    "-fno-semantic-interposition",
    "-fno-stack-usage",
    "-fno-trapping-math",
    "-fpermissive",
    "-fplt",
    "-frounding-math",
    "-fsemantic-interposition",
    "-fstack-usage",
    "-fsyntax-only",
    "-ftrapping-math",
    "-fverbose-asm",
    "-idirafter",
    "-imacros",
    "-include",
    "-iquote",
    "-isystem",
    "-MD",
    "-MF",
    "-MG",
    "-MM",
    "-MMD",
    "-MP",
    "-MT",
    "-nobuiltininc",
    "-nostdinc",
    "-shared",
    "-trigraphs",
    "-undef",
];

/// The preprocessor options gcc takes with their operand joined as well as
/// separate: `-isystemDIR` as `-isystem DIR`, `-includeFILE` as `-include
/// FILE`, `-MFfile` as `-MF file`, `-MTname` as `-MT name`.
const JOINED_INCLUDE_OPTIONS: &[&str] = &[
    "-idirafter",
    "-imacros",
    "-include",
    "-iquote",
    "-isystem",
    "-MF",
    "-MT",
];

/// A joined include option -- the option, and the operand joined to it.
fn joined_include_option(arg: &str) -> Option<(&'static str, &str)> {
    JOINED_INCLUDE_OPTIONS.iter().find_map(|&option| {
        let value = arg.strip_prefix(option)?;
        (!value.is_empty()).then_some((option, value))
    })
}

/// gcc's driver options that only choose what the link puts around the
/// objects: the startup files, the C library, libgcc and the kind of
/// executable. c17 links through the host driver and adds nothing of its own
/// there, so each goes to that driver as written. `-static` and
/// `-static-pie` also decide the link's leading option (`link_mode_flag`),
/// and `-r` that it has none.
/// clap would read every one as a short cluster (`-shared-libgcc` as
/// `-s -h ...`, which printed the help).
const HOST_LINK_OPTIONS: &[&str] = &[
    "-bundle",
    "-dynamiclib",
    "-nodefaultlibs",
    "-nolibc",
    "-nostartfiles",
    "-nostdlib",
    "-r",
    "-shared-libgcc",
    "-static",
    "-static-libgcc",
    "-static-libstdc++",
    "-static-pie",
];

/// `arg` as clap is given it: see [`GCC_ONE_DASH_LONG`].
fn clap_spelling(arg: &str) -> std::borrow::Cow<'_, str> {
    if GCC_ONE_DASH_LONG.contains(&arg) {
        format!("-{arg}").into()
    } else {
        arg.into()
    }
}

/// Whether `arg`, as the user wrote it, takes the next word as its
/// argument: one `Args` declares, or one the pre-pass consumes itself.
fn takes_next_word(arg: &str) -> bool {
    // Bare `-W` is `-Wextra`, given its value by the pre-pass.
    arg != "-W"
        && (takes_separate_value(&clap_spelling(arg))
            || matches!(
                arg,
                "-x" | "-MQ"
                    | "-Xlinker"
                    | "-Xassembler"
                    | "--param"
                    | "-z"
                    | "-isysroot"
                    | "-arch"
                    | "-framework"
                    | "-F"
                    | "-undefined"
                    | "-install_name"
                    | "-T"
                    | "-u"
                    | "-e"
                    | "--print-prog-name"
                    | "--print-file-name"
            ))
}

/// Preprocess command-line arguments for gcc compatibility.
/// - Converts -Wall → -W all, -Wextra → -W extra, etc.
/// - Handles -O flag: standalone -O followed by non-level becomes -O1
///
/// Takes the raw argument vector rather than reading the environment so the
/// unit tests exercise this exact function.
///
/// An option missing its argument at the end of the line is refused here, in
/// gcc's words and in the user's spelling: handed on, it would name the
/// internal spelling (`--MF`) and take as its argument whatever is appended
/// to the line below (`-o` wrote a file named `-D`).
fn preprocess_args_from(raw_args: Vec<String>) -> Result<Vec<String>, String> {
    let mut result = Vec::with_capacity(raw_args.len());
    let mut i = 0;
    let mut o_flag_idx: Option<usize> = None; // index into result of the -O flag
    let mut std_flag_idx: Option<usize> = None; // index into result of the -std= value

    // `-x LANG`: the language every operand after it is read as, until the
    // next `-x` (`none` restores reading by suffix).
    let mut lang: Option<&'static str> = None;
    // The operands `-x` applied to, appended once the scan is done: an
    // option's value is indistinguishable from an operand here, and a marker
    // pushed in place would separate `-o` from its file.
    let mut lang_overrides = Vec::new();
    // `-g` and its levels, last one wins: `-g3 -g0` is no debug information.
    let mut debug: Option<bool> = None;
    // `-fsignaling-nans`, last one wins.
    let mut signaling_nans = false;
    // The options accepted and ignored with a warning, which waits for the
    // parse: `-w` and `-Werror` decide what it is, wherever they stand.
    let mut ignored = Vec::new();
    // The `-f` options taken without their effect, by what each asks for
    // (`f_options::family`): a later one of a family replaces an earlier
    // one, and `-fno-<family>` withdraws it. Warned about after the parse.
    let mut unsupported: Vec<(String, String)> = Vec::new();
    // The sanitizers asked for, as (stem, name, option), less those a later
    // `-fno-<stem>=` withdrew; see `f_options::SANITIZERS`.
    let mut sanitizers: Vec<(String, String, String)> = Vec::new();
    // The unwind-table options, in order; see `target::UnwindTables`.
    let mut unwind = Vec::new();
    // `-fstack-clash-protection`, last one wins.
    let mut stack_clash = false;
    // `-fstack-check`, c17's alias of it, last of its own forms winning;
    // see `f_options::stack_check`.
    let mut stack_check = false;
    // `-fstack-protector`, its levels and `-fno-stack-protector`: last wins.
    let mut stack_protector = None;
    // `--param ssp-buffer-size=`, last wins.
    let mut ssp_buffer_size = None;
    // `-fno-dwarf2-cfi-asm`, unless a later `-fdwarf2-cfi-asm` withdraws it.
    let mut no_cfi_asm = false;
    // `--param stack-clash-protection-{guard-size,probe-interval}=`, the
    // last of each.
    let mut stack_clash_params: Vec<String> = Vec::new();
    // The `-W<name>` and `-f<name>` options refused as gcc refuses them: by
    // its driver, and -- only if the driver let everything through -- by
    // its compiler.
    let mut driver_errors = Vec::new();
    let mut werror_errors = Vec::new();
    // `-f[no-]omit-frame-pointer`, last one wins; only `-pg` asks.
    let mut omit_frame_pointer = false;
    // `-undef` / `--undef` seen in option position (not as an option's value
    // or after `--`).
    let mut undef = false;
    // Index of the real `--` option terminator in `result`, if any.
    let mut double_dash_idx: Option<usize> = None;

    if let Some(prog) = raw_args.first() {
        result.push(prog.clone());
        i = 1;
    }

    while i < raw_args.len() {
        let arg = &raw_args[i];
        if arg == "--" {
            double_dash_idx = Some(result.len());
            result.push(arg.clone());
            i += 1;
            while i < raw_args.len() {
                if let Some(l) = lang {
                    lang_overrides.push(format!("--c17-x={l}:{}", raw_args[i]));
                }
                result.push(raw_args[i].clone());
                i += 1;
            }
            break;
        }
        let f_spelling = two_dash_prefix_map(arg);
        let arg = f_spelling.as_ref().unwrap_or(arg);
        let spelled = clap_spelling(arg);
        match arg.as_str() {
            "-fomit-frame-pointer" => omit_frame_pointer = true,
            "-fno-omit-frame-pointer" => omit_frame_pointer = false,
            "-undef" | "--undef" => undef = true,
            _ => {}
        }

        if i + 1 == raw_args.len() && takes_next_word(arg) {
            return Err(format!("{} '{arg}'", gettext("error: missing argument to")));
        }
        if arg.starts_with("--c17-") {
            driver_errors.push(format!(
                "{} '{arg}'",
                gettext("error: unrecognized command-line option")
            ));
            i += 1;
            continue;
        }
        if arg == "-coverage" || arg == "--coverage" {
            unsupported.retain(|(f, _)| f != "coverage");
            unsupported.push(("coverage".to_string(), arg.clone()));
            i += 1;
            continue;
        }
        if arg == "-MQ" {
            result.push("--MT".to_string());
            result.push(escape_for_make(&raw_args[i + 1]));
            i += 2;
            continue;
        }
        if let Some(target_name) = arg.strip_prefix("-MQ") {
            result.push("--MT".to_string());
            result.push(escape_for_make(target_name));
            i += 1;
            continue;
        }
        if arg == "--dump-ir" {
            if raw_args
                .get(i + 1)
                .is_some_and(|next| DUMP_IR_STAGES.contains(&next.as_str()))
            {
                result.push("--dump-ir".to_string());
                result.push(raw_args[i + 1].clone());
                i += 2;
            } else {
                result.push("--dump-ir=post-opt".to_string());
                i += 1;
            }
            continue;
        }
        if arg == "-W" {
            // gcc's old spelling of `-Wextra`. Given its value here, `-W`
            // is an option like `-I` that always has one.
            result.push("-W".to_string());
            result.push("extra".to_string());
            i += 1;
        } else if let Some(value) = arg.strip_prefix("-B") {
            // POSIX's `-B dynamic|static`, in either spelling; any other
            // value is gcc's program prefix, `-B<prefix>` or `-B <prefix>`.
            let (value, used) = if value.is_empty() {
                (raw_args[i + 1].as_str(), 2)
            } else {
                (value, 1)
            };
            if matches!(value, "dynamic" | "static") {
                result.push("-B".to_string());
                result.push(value.to_string());
            } else {
                result.push(format!("--c17-prefix={value}"));
            }
            i += used;
        } else if let Some(list) = arg.strip_prefix("-Wa,") {
            // gcc splits at the commas and gives each word to `as`.
            result.extend(
                list.split(',')
                    .filter(|w| !w.is_empty())
                    .map(|w| format!("--c17-asm-option={w}")),
            );
            i += 1;
        } else if arg == "-Xassembler" {
            result.push(format!("--c17-asm-option={}", raw_args[i + 1]));
            i += 2;
        } else if let Some(list) = arg.strip_prefix("-Wp,") {
            result.extend(preprocessor_pass_through(arg, list)?);
            i += 1;
        } else if takes_separate_value(&spelled) {
            // `-I dir`, `-o file`, `-include file`, ...: the next word is the
            // value as written, even one that looks like an option
            // (`-I -I/common`), so none of the rewriting below may touch it.
            result.push(spelled.into_owned());
            result.push(raw_args[i + 1].clone());
            i += 2;
        } else if GCC_ONE_DASH_LONG.contains(&arg.as_str()) {
            result.push(spelled.into_owned());
            i += 1;
        } else if arg == "-O" {
            // Standalone -O: check if next arg is a valid optimization level
            let new_flag = if i + 1 < raw_args.len() && is_valid_opt_level(&raw_args[i + 1]) {
                let flag = format!("-O{}", raw_args[i + 1]);
                i += 2;
                flag
            } else {
                i += 1;
                "-O1".to_string()
            };
            // Last -O flag wins (GCC convention)
            if let Some(idx) = o_flag_idx {
                result[idx] = new_flag;
            } else {
                o_flag_idx = Some(result.len());
                result.push(new_flag);
            }
        } else if arg.starts_with("-O") && arg.len() > 2 {
            // -O0, -O1, -O2, -O3, -Os, -Og and the ones we refuse — last wins,
            // and the refusal happens in the parser so it can name the flag.
            if let Some(idx) = o_flag_idx {
                result[idx] = arg.clone();
            } else {
                o_flag_idx = Some(result.len());
                result.push(arg.clone());
            }
            i += 1;
        } else if arg.starts_with("-W") && arg.len() > 2 && !arg.starts_with("-Wl,") {
            // -Wall → -W all, -Wextra → -W extra, etc. -- once the name is
            // known to be one gcc would take.
            match warn_options::classify(&arg[2..]) {
                Verdict::DriverError(lines) => driver_errors.extend(lines),
                Verdict::CompilerError(line) => werror_errors.push(line),
                Verdict::Known(_) | Verdict::PassThrough | Verdict::UnknownNegation => {}
            }
            result.push("-W".to_string());
            result.push(arg[2..].to_string());
            i += 1;
        } else if arg.starts_with("-L") && arg.len() > 2 {
            // -L. → -L .
            result.push("-L".to_string());
            result.push(arg[2..].to_string());
            i += 1;
        } else if arg.starts_with("-l") && arg.len() > 2 {
            // -lz → -l z
            result.push("-l".to_string());
            result.push(arg[2..].to_string());
            i += 1;
        } else if arg.starts_with("-R") && arg.len() > 2 {
            // -R/opt/lib → -R /opt/lib
            result.push("-R".to_string());
            result.push(arg[2..].to_string());
            i += 1;
        } else if let Some(spec) = arg.strip_prefix("-std=") {
            // -std=c17 → --c17-std c17 (internal flag), so clap can see it.
            //
            // Last one wins, as in gcc. Passing each occurrence through would
            // make a second -std= a fatal "cannot be used multiple times",
            // and build systems routinely accumulate one from configure and
            // another from a makefile. -O just above does the same thing.
            if let Some(idx) = std_flag_idx {
                result[idx] = spec.to_string();
            } else {
                result.push("--c17-std".to_string());
                std_flag_idx = Some(result.len());
                result.push(spec.to_string());
            }
            i += 1;
        } else if arg == "-ansi" {
            // gcc's spelling of `-std=c90`, reported the same way.
            if let Some(idx) = std_flag_idx {
                result[idx] = "c90".to_string();
            } else {
                result.push("--c17-std".to_string());
                std_flag_idx = Some(result.len());
                result.push("c90".to_string());
            }
            i += 1;
        } else if arg == "-pedantic" || arg == "-pedantic-errors" {
            // -pedantic → -W pedantic, -pedantic-errors → -W pedantic-errors:
            // among the `-W` options, so `diag::Pedantic` folds them in
            // command-line order with `-Wpedantic` and `-Wno-pedantic`.
            result.push("-W".to_string());
            result.push(arg[1..].to_string());
            i += 1;
        } else if arg == "-x" || (arg.starts_with("-x") && arg.len() > 2) {
            let (name, used) = match arg.strip_prefix("-x").filter(|n| !n.is_empty()) {
                Some(name) => (name.to_string(), 1),
                None => (raw_args.get(i + 1).cloned().unwrap_or_default(), 2),
            };
            lang = match source_language(&name) {
                Some(l) => l,
                None => {
                    eprintln!(
                        "c17: {}: {}",
                        gettext("language not recognized"),
                        if name.is_empty() { "-x" } else { &name }
                    );
                    std::process::exit(1);
                }
            };
            i += used;
        } else if let Some(level) = debug_flag_level(arg) {
            debug = level.or(debug);
            i += 1;
        } else if arg.starts_with("-g") && arg.len() > 2 {
            if is_known_ignorable_g_flag(arg) {
                i += 1;
            } else if let Some((flags, takes_next)) = split_g_short_cluster(&arg[2..]) {
                // POSIX XBD 12.2 short-flag clustering (`-gc`, `-go prog`, ...).
                debug = Some(true);
                result.extend(flags);
                if takes_next {
                    let Some(val) = raw_args.get(i + 1) else {
                        let last = result.last().map(String::as_str).unwrap_or("-o");
                        return Err(format!(
                            "{} '{last}'",
                            gettext("error: missing argument to")
                        ));
                    };
                    result.push(val.clone());
                    i += 2;
                } else {
                    i += 1;
                }
            } else {
                driver_errors.push(format!(
                    "{} '{arg}'",
                    gettext("error: unrecognized command-line option")
                ));
                i += 1;
            }
        } else if target::PositionIndependence::from_flag(arg).is_some() {
            // The `-fpic` family, whose last member wins.
            result.push(format!("--c17-pic={arg}"));
            i += 1;
        } else if let Some(model) = arg.strip_prefix("-ftls-model=") {
            result.push(format!("--c17-tls-model={}", tls_model_name(model)));
            i += 1;
        } else if let Some(func) = arg.strip_prefix("-fno-builtin-") {
            // -fno-builtin-FUNC → --c17-fno-builtin-func FUNC
            result.push("--c17-fno-builtin-func".to_string());
            result.push(func.to_string());
            i += 1;
        } else if arg.starts_with("-m") && arg.len() > 2 {
            // Machine flags are judged once the target is known.
            result.push(format!("--c17-mflag={}", arg));
            i += 1;
        } else if let Some(how) = arg.strip_prefix("-fvisibility=") {
            // The visibility a definition gets when it names none; see
            // `ir::Module::apply_default_visibility`. gcc rejects a value it
            // does not know, and so does this.
            if !matches!(how, "default" | "hidden" | "internal" | "protected") {
                eprintln!("c17: {}: {}", gettext("unrecognized visibility value"), how);
                std::process::exit(1);
            }
            result.push(format!("--c17-visibility={}", how));
            i += 1;
        } else if arg == "-fno-dwarf2-cfi-asm" || arg == "-fdwarf2-cfi-asm" {
            no_cfi_asm = arg == "-fno-dwarf2-cfi-asm";
            i += 1;
        } else if arg == "-fno-inline" || arg == "-finline" {
            // Both spellings become one option so clap's last-wins applies,
            // as it does in GCC. Note `-fno-inline-functions` is a *different*
            // flag -- it only stops functions not declared `inline` from being
            // inlined, and does not define `__NO_INLINE__` -- so it falls
            // through to the catch-all below, accepted and ignored.
            result.push(format!("--c17-inline={}", arg == "-finline"));
            i += 1;
        } else if arg == "-fno-cf-protection" || arg.starts_with("-fcf-protection") {
            result.push(format!("--c17-cf-protection={}", cf_protection_level(arg)));
            i += 1;
        } else if let Some(signedness) = plain_char_flag(arg) {
            result.push(format!("--c17-plain-char={signedness}"));
            i += 1;
        } else if let Some(map) = MapOption::parse(arg) {
            // Diagnosed here, in gcc's words, rather than by clap, whose
            // message would name the internal spelling.
            if let Err(msg) = map {
                eprintln!("c17: {}: {}", gettext("error"), msg);
                std::process::exit(1);
            }
            result.push(format!("--c17-prefix-map={arg}"));
            i += 1;
        } else if arg == "-fsignaling-nans" || arg == "-fno-signaling-nans" {
            // Nothing c17 folds assumes a NaN is quiet, so the optimizer is
            // already what gcc's is under `-fsignaling-nans`: an identity
            // like `x * 1.0 -> x`, which would hand back a signalling `x`
            // where the multiplication quiets it, is not one it makes. What
            // the flag still changes is gcc's `__SUPPORT_SNAN__`, which
            // glibc's <math.h> and <fenv.h> read.
            signaling_nans = arg == "-fsignaling-nans";
            i += 1;
        } else if arg == "-fstack-clash-protection" || arg == "-fno-stack-clash-protection" {
            stack_clash = arg == "-fstack-clash-protection";
            i += 1;
        } else if let Some(on) = arg.strip_prefix("-f").and_then(f_options::stack_check) {
            stack_check = on;
            i += 1;
        } else if let Some(level) = arg
            .strip_prefix("-f")
            .and_then(target::StackProtector::from_option)
        {
            stack_protector = Some(level);
            i += 1;
        } else if arg.starts_with("-fuse-ld=")
            && f_options::classify(&arg[2..]) == f_options::Verdict::Known(Effect::Implemented)
        {
            // Which linker the host driver runs, so it goes to the link.
            result.push(format!("--c17-linker-flag={arg}"));
            i += 1;
        } else if let Some((stem, list)) = arg
            .strip_prefix("-f")
            .and_then(|name| name.split_once('='))
            .filter(|(stem, _)| {
                f_options::SANITIZERS.contains(&stem.strip_prefix("no-").unwrap_or(stem))
            })
        {
            // c17 instruments nothing. A request is kept until the scan is
            // done, as gcc keeps it, so that `-fno-sanitize=` can withdraw
            // it; whatever is left is refused below.
            let (withdraw, family) = match stem.strip_prefix("no-") {
                Some(family) => (true, family),
                None => (false, stem),
            };
            if list.is_empty() {
                driver_errors.push(format!("error: missing argument to '-f{stem}='"));
            }
            for name in list.split(',').filter(|n| !n.is_empty()) {
                if withdraw {
                    sanitizers.retain(|(f, n, _)| f != family || (name != "all" && n != name));
                } else {
                    sanitizers.push((family.to_string(), name.to_string(), arg.clone()));
                }
            }
            i += 1;
        } else if arg == "-framework" {
            // Apple linker option `-framework <Name>`: must come ahead of the
            // `-f` option classifier below.
            result.push("--c17-linker-flag=-framework".to_string());
            result.push(format!("--c17-linker-flag={}", raw_args[i + 1]));
            i += 2;
        } else if let Some(name) = arg.strip_prefix("-f") {
            // Every other `-f` option, as `f_options` classifies it: taken
            // in silence when c17's output already is what it asks for, taken
            // with a warning when its effect is missing, and refused in gcc's
            // words when gcc would not know it.
            match f_options::classify(name) {
                f_options::Verdict::Known(Effect::Accepted(_)) => {}
                f_options::Verdict::Known(Effect::Unsupported) => {
                    let family = f_options::family(name);
                    unsupported.retain(|(f, _)| f != family);
                    unsupported.push((family.to_string(), arg.clone()));
                }
                f_options::Verdict::Known(Effect::Implemented)
                    if f_options::CodeOptions::owns(name) =>
                {
                    result.push(format!("--c17-fopt={name}"));
                }
                f_options::Verdict::Known(Effect::Implemented) => {
                    debug_assert!(
                        target::UnwindTables::default().after(name).is_some(),
                        "{arg} is implemented, so parsed above"
                    );
                }
                f_options::Verdict::Known(Effect::ForLanguages(_)) => {
                    result.push(format!("--c17-other-language={arg}"));
                }
                f_options::Verdict::Error(lines) => driver_errors.extend(lines),
            }
            // `-fno-<family>` withdraws an earlier request.
            if let Some(family) = name.strip_prefix("no-") {
                unsupported.retain(|(f, _)| f != family);
            }
            // The unwind-table options, `-fexceptions` among them, which
            // needs the tables too; see `target::UnwindTables`.
            if target::UnwindTables::default().after(name).is_some() {
                unwind.push(format!("--c17-unwind={name}"));
            }
            i += 1;
        } else if arg == "--param" || arg.starts_with("--param=") {
            // `--param name=value` tunes a gcc heuristic -- inlining limits,
            // GC thresholds, unrolling budgets -- which nothing in c17
            // corresponds to, so a name gcc 13 knows is taken in silence and
            // any other refused in gcc's words. The separated spelling puts
            // the setting in the next argument, which is consumed with it.
            let setting = match arg.strip_prefix("--param=") {
                Some(setting) => setting,
                None => {
                    i += 1;
                    raw_args.get(i).map_or("", String::as_str)
                }
            };
            match posixutils_cc::param_options::check(setting) {
                // The one parameter that changes what c17 emits: the
                // threshold of plain `-fstack-protector`.
                Ok(()) => {
                    if let Some(bytes) = setting.strip_prefix("ssp-buffer-size=") {
                        ssp_buffer_size = Some(bytes.to_string());
                    }
                    for name in ["guard-size", "probe-interval"] {
                        let param = format!("stack-clash-protection-{name}=");
                        if let Some(log2) = setting.strip_prefix(&param) {
                            let flag = format!("--c17-stack-clash-{name}=");
                            stack_clash_params.retain(|f| !f.starts_with(&flag));
                            stack_clash_params.push(format!("{flag}{log2}"));
                        }
                    }
                }
                Err(lines) => driver_errors.extend(lines),
            }
            i += 1;
        } else if let Some((option, value)) = joined_include_option(arg) {
            // gcc takes the operand joined as well; guile writes `-iquote.`.
            result.push(format!("-{option}"));
            result.push(value.to_string());
            i += 1;
        } else if let Some(dir) = arg.strip_prefix("--sysroot=") {
            result.push("--sysroot".to_string());
            result.push(dir.to_string());
            i += 1;
        } else if arg == "-p" || arg == "-pg" {
            // gcc's two spellings are one on Linux: the code calls the
            // profiler, and the link takes the profiling startup file
            // (gcrt1.o) that writes `gmon.out`, which the host driver picks
            // for `-pg`.
            result.push("--c17-pg".to_string());
            result.push("--c17-linker-flag=-pg".to_string());
            i += 1;
        } else if arg == "-pipe" {
            // Misc GCC flags - silently ignore
            i += 1;
        } else if arg == "--static" {
            // gcc's second spelling of `-static`.
            result.push("--c17-linker-flag=-static".to_string());
            i += 1;
        } else if arg == "-pie" || arg == "-no-pie" {
            // Link options only: what the code is compiled as is the `-fpic`
            // family's business, as it is gcc's. See `link_mode_flag`.
            result.push(format!("--c17-linker-flag={arg}"));
            i += 1;
        } else if arg.starts_with("-Wl,") {
            // Handed to the host driver as written, which is what splits the
            // commas and gives each piece to the linker. Splitting here made
            // `-Wl,--as-needed` a driver option `--as-needed` it rejects, and
            // `-Wl,-soname,libx.so` two unrelated arguments.
            result.push(format!("--c17-linker-flag={}", arg));
            i += 1;
        } else if arg == "-z" {
            // `-z keyword`, gcc's linker option: the same pair, for the host
            // driver. Like every linker option it means nothing to `-c`.
            result.push("--c17-linker-flag=-z".to_string());
            result.push(format!("--c17-linker-flag={}", raw_args[i + 1]));
            i += 2;
        } else if arg.starts_with("-z") {
            // `-zkeyword`, the joined spelling gcc takes too.
            result.push(format!("--c17-linker-flag={arg}"));
            i += 1;
        } else if arg == "-isysroot" {
            // Apple clang's sysroot spelling: re-roots header search like `--sysroot`.
            result.push("--sysroot".to_string());
            result.push(raw_args[i + 1].clone());
            i += 2;
        } else if arg == "-arch" {
            // Apple clang's architecture flag: validated against the target.
            result.push(format!("--c17-arch={}", raw_args[i + 1]));
            i += 2;
        } else if matches!(
            arg.as_str(),
            "-F" | "-undefined" | "-install_name" | "-T" | "-u" | "-e"
        ) {
            // Apple and GNU 2-word linker flags forwarded to the host driver.
            result.push(format!("--c17-linker-flag={arg}"));
            result.push(format!("--c17-linker-flag={}", raw_args[i + 1]));
            i += 2;
        } else if (arg.starts_with("-F")
            || arg.starts_with("-T")
            || arg.starts_with("-u")
            || arg.starts_with("-e"))
            && arg.len() > 2
        {
            // Joined spellings: `-F<dir>`, `-T<script>`, `-u<sym>`, `-e<entry>`.
            result.push(format!("--c17-linker-flag={arg}"));
            i += 1;
        } else if arg == "-Xlinker" {
            // -Xlinker <arg> -> the same pair, for the host driver
            result.push("--c17-linker-flag=-Xlinker".to_string());
            result.push(format!("--c17-linker-flag={}", raw_args[i + 1]));
            i += 2;
        } else if arg == "-pthread" {
            // -pthread -> pass to linker and define _REENTRANT
            result.push("--c17-linker-flag=-pthread".to_string());
            result.push("-D".to_string());
            result.push("_REENTRANT".to_string());
            i += 1;
        } else if let Some(file) = arg.strip_prefix("-specs=") {
            // A gcc spec file, in gcc's driver language, so the host driver
            // that links reads it. Debian's are link specs (package notes,
            // `-no-pie`) and `-fno-PIE` self-specs, which change nothing a
            // link with c17's position-independent objects needs. gcc reads
            // the file whether or not it links, and a missing one is fatal.
            if let Err(e) = File::open(file) {
                eprintln!(
                    "c17: {} '{file}': {}",
                    gettext("fatal error: cannot read spec file"),
                    plib::diag::io_error_text(&e)
                );
                std::process::exit(1);
            }
            result.push(format!("--c17-linker-flag={arg}"));
            i += 1;
        } else if arg == "-rdynamic" {
            // -rdynamic -> pass to linker
            result.push("--c17-linker-flag=-rdynamic".to_string());
            i += 1;
        } else if HOST_LINK_OPTIONS.contains(&arg.as_str()) {
            result.push(format!("--c17-linker-flag={arg}"));
            i += 1;
        } else if matches!(arg.as_str(), "--print-prog-name" | "--print-file-name") {
            // gcc's two-dash spelling with the name in the next word, which
            // gcc-14's configure uses: `--print-prog-name liblto_plugin.so`.
            let query = format!("{arg}={}", raw_args[i + 1]);
            std::process::exit(answer_driver_query(&query, &raw_args).unwrap_or(1));
        } else if let Some(status) = answer_driver_query(arg, &raw_args) {
            std::process::exit(status);
        } else {
            // An operand, or an option's value -- the two cannot be told apart
            // here, and recording a language for a value is harmless, since
            // only operands are ever classified.
            if let Some(l) = lang {
                if !arg.starts_with('-') || arg == "-" {
                    lang_overrides.push(format!("--c17-x={l}:{arg}"));
                }
            }
            result.push(arg.clone());
            i += 1;
        }
    }

    // A sanitizer still asked for is refused, once per option.
    let mut unsanitized: Vec<String> = Vec::new();
    for (_, _, option) in sanitizers {
        if !unsanitized.contains(&option) {
            unsanitized.push(option);
        }
    }
    driver_errors.extend(
        unsanitized
            .iter()
            .map(|option| format!("error: '{option}' is not supported")),
    );

    // gcc writes the unwind tables itself under `-fno-dwarf2-cfi-asm`, where
    // c17 can only write `.cfi_*` directives for the assembler to build them.
    if no_cfi_asm {
        driver_errors.push(gettext(
            "error: '-fno-dwarf2-cfi-asm' is not supported: c17 writes call frame \
             information only as '.cfi' directives",
        ));
    }

    // A configure probe passes a `-W` or `-f` option to learn whether the
    // compiler takes it, so one c17 does not know fails the run as gcc's
    // would.
    let refused = if driver_errors.is_empty() {
        werror_errors
    } else {
        driver_errors
    };
    if !refused.is_empty() {
        for line in refused {
            eprintln!("c17: {line}");
        }
        std::process::exit(1);
    }

    // Options gathered over the whole scan, placed ahead of any `--`, after
    // which everything is an operand.
    let mut trailer = lang_overrides;
    trailer.append(&mut ignored);
    trailer.append(&mut unwind);
    trailer.extend(
        unsupported
            .into_iter()
            .map(|(_, arg)| format!("--c17-unsupported={arg}")),
    );
    if stack_clash || stack_check {
        trailer.push("--c17-stack-clash".to_string());
    }
    if omit_frame_pointer {
        trailer.push("--c17-omit-frame-pointer".to_string());
    }
    if let Some(bytes) = ssp_buffer_size {
        trailer.push(format!("--c17-ssp-buffer-size={bytes}"));
    }
    trailer.extend(stack_clash_params);
    // The option macros below are gcc's predefined ones, which `-undef`
    // leaves out as it does the rest.
    if let Some(level) = stack_protector {
        trailer.push(format!("--c17-stack-protector={}", level.option()));
        // gcc's `__SSP__` family, defined as gcc defines it.
        if let Some((name, value)) = level.predefined_macro().filter(|_| !undef) {
            trailer.push("-D".to_string());
            trailer.push(format!("{name}={value}"));
        }
    }
    if debug == Some(true) {
        trailer.push("-g".to_string());
    }
    if signaling_nans && !undef {
        trailer.push("-D".to_string());
        trailer.push("__SUPPORT_SNAN__".to_string());
    }
    if let Some(idx) = o_flag_idx {
        match result[idx].as_str() {
            "-Ofast" => trailer.push("--c17-opt-note=fast".to_string()),
            "-Oz" => trailer.push("--c17-opt-note=z".to_string()),
            _ => {}
        }
    }
    let at = double_dash_idx.unwrap_or(result.len());
    result.splice(at..at, trailer);
    Ok(result)
}

/// The options a `-Wp,<list>` gives the preprocessor, as c17's own.
///
/// gcc splits the list at its commas and hands the words to the
/// preprocessor, where `-MD <file>` and `-MMD <file>` take the file as the
/// next word: Kbuild compiles every object with `-Wp,-MMD,./.x.o.d`, which
/// is `-MMD -MF ./.x.o.d`. The other options taken are the ones that mean the
/// same to c17's driver: `-D`, `-U` and `-I`, their value attached or the
/// next word, and `-MF`, `-MT` and `-MP`. Anything else is refused rather
/// than dropped, since the preprocessor would not have done what it says.
fn preprocessor_pass_through(arg: &str, list: &str) -> Result<Vec<String>, String> {
    let words: Vec<&str> = list.split(',').filter(|w| !w.is_empty()).collect();
    let mut out = Vec::new();
    let mut i = 0;
    while i < words.len() {
        let word = words[i];
        let mut value = || {
            i += 1;
            words.get(i).map(|v| v.to_string()).ok_or_else(|| {
                format!("{} '{word}' ({arg})", gettext("error: missing argument to"))
            })
        };
        match word {
            "-MD" | "-MMD" => {
                let file = value()?;
                out.extend([format!("-{word}"), "--MF".to_string(), file]);
            }
            "-MF" | "-MT" => {
                let v = value()?;
                out.extend([format!("-{word}"), v]);
            }
            "-MP" => out.push("--MP".to_string()),
            "-D" | "-U" | "-I" => {
                let v = value()?;
                out.extend([word.to_string(), v]);
            }
            _ if ["-D", "-U", "-I"].iter().any(|o| word.starts_with(o)) => {
                out.extend([word[..2].to_string(), word[2..].to_string()]);
            }
            _ => {
                return Err(format!(
                    "{}: '{word}' ({arg})",
                    gettext("error: preprocessor option not supported")
                ))
            }
        }
        i += 1;
    }
    Ok(out)
}

/// The `-f` spelling of a path prefix map written `--NAME=VALUE`.
///
/// gcc's driver takes `--NAME` for `-fNAME`, and gmp passes
/// `--debug-prefix-map=` that way when it assembles its `.s` files. The prefix
/// maps are the options real builds spell so, and the only ones taken.
fn two_dash_prefix_map(arg: &str) -> Option<String> {
    let f = format!("-f{}", arg.strip_prefix("--")?);
    MapOption::parse(&f).is_some().then_some(f)
}

/// Answer one of gcc's driver queries, returning the exit status, or `None`
/// when `arg` is not one.
///
/// Build systems run these alone and use the answer verbatim -- in a `-D`
/// macro, a library search path, a cross-compile check -- so each prints
/// exactly the answer and nothing else. The target ones honour `--target`
/// wherever it stands on the line; the link ones go to the host driver, which
/// does the linking. `-dumpversion` is the major version alone, as since gcc
/// 7. (`-v` with no operands is in `compile_main`, since only clap knows
/// what an operand is.)
fn answer_driver_query(arg: &str, raw_args: &[String]) -> Option<i32> {
    // gcc takes every `-print-` query with two dashes as well.
    let query = arg
        .strip_prefix('-')
        .filter(|q| q.starts_with("-print-"))
        .unwrap_or(arg);
    match query {
        "-dumpmachine" => println!("{}", query_target(raw_args).gcc_triple()),
        "-print-multiarch" => {
            if let Some(tuple) = query_target(raw_args).multiarch() {
                println!("{tuple}");
            }
        }
        "-dumpversion" => println!("{}", token::preprocess::GNUC_VERSION[0]),
        "-dumpfullversion" => println!("{}", token::preprocess::GNUC_VERSION.join(".")),
        // c17 takes no `-m32` or `-mx32`, so the only library layout is the
        // default one, which gcc calls `.`.
        "-print-multi-directory" => println!("."),
        "-print-multi-lib" => println!(".;"),
        // Nothing at all without a `--sysroot`, as from a gcc built without
        // one.
        "-print-sysroot" => {
            if let Some(dir) = query_sysroot(raw_args) {
                println!("{dir}");
            }
        }
        "-print-search-dirs" | "-print-libgcc-file-name" | "-print-multi-os-directory" => {
            return Some(forward_to_host_driver(query));
        }
        // The host driver names its own programs (`collect2`,
        // `liblto_plugin.so`) by their full paths, and others as asked.
        _ if query.starts_with("-print-file-name=") || query.starts_with("-print-prog-name=") => {
            return Some(forward_to_host_driver(query));
        }
        _ => return None,
    }
    Some(0)
}

/// The directory the last `--sysroot` names, in either spelling.
fn query_sysroot(raw_args: &[String]) -> Option<&str> {
    let mut dir = None;
    let mut it = raw_args.iter().skip(1);
    while let Some(arg) = it.next() {
        if arg == "--" {
            break;
        }
        if let Some(d) = arg.strip_prefix("--sysroot=") {
            dir = Some(d);
        } else if arg == "--sysroot" || arg == "-isysroot" {
            dir = it.next().map(String::as_str);
        } else if takes_next_word(arg) {
            let _ = it.next();
        }
    }
    dir
}

/// The target named by `--target` in either spelling, last one winning, or
/// the host. An unknown triple ends the run, as it would a compile.
fn query_target(raw_args: &[String]) -> Target {
    let mut triple = None;
    let mut it = raw_args.iter().skip(1);
    while let Some(arg) = it.next() {
        if arg == "--" {
            break;
        }
        if let Some(t) = arg.strip_prefix("--target=") {
            triple = Some(t);
        } else if arg == "--target" {
            triple = it.next().map(String::as_str);
        } else if takes_next_word(arg) {
            let _ = it.next();
        }
    }
    let Some(triple) = triple else {
        return Target::host();
    };
    Target::from_triple(triple).unwrap_or_else(|| {
        eprintln!("c17: {}: {}", gettext("unsupported target"), triple);
        std::process::exit(1);
    })
}

/// gcc's `-v` report of where `#include` looks, in the order c17 looks there.
///
/// Programs read it to learn the compiler's header directories: perl's h2ph
/// converts the headers it finds in them (`cc -v -E - </dev/null`), CMake
/// records them as implicit. Only existing directories are listed, as gcc
/// lists them. The bundled headers have no directory of their own; their
/// slot names the one c17 answers for `-print-file-name=include` -- the host
/// driver's, whose files those headers stand in for -- and is left out when
/// that is not a directory or the bundled headers are off.
fn include_search_list(args: &Args, target: &Target) -> String {
    let search = system_search(args);
    let mut system: Vec<String> = search.isystem.to_vec();
    if !search.no_std_inc {
        system.extend(os::get_include_paths(target, search.sysroot));
    }
    system.extend(search.idirafter.iter().cloned());
    let chain = token::preprocess::search_chain(search.iquote, &args.include_paths, &system);

    let mut angle = chain.bracket;
    if !args.no_std_inc && !args.no_builtin_inc {
        angle.extend(linkargs::host_include_dir().map(str::to_string));
    }
    angle.extend(chain.system);

    let exists = |dir: &&String| Path::new(dir).is_dir();
    let entry = |dir: &String| format!(" {dir}\n");
    let mut out = String::from("#include \"...\" search starts here:\n");
    out.extend(chain.iquote.iter().filter(exists).map(entry));
    out.push_str("#include <...> search starts here:\n");
    out.extend(angle.iter().filter(exists).map(entry));
    out.push_str("End of search list.\n");
    out
}

/// Put `query` to the host driver and pass on its answer and exit status.
fn forward_to_host_driver(query: &str) -> i32 {
    match linkargs::host_driver().arg(query).output() {
        Ok(out) => {
            let _ = io::stdout().write_all(&out.stdout);
            let _ = io::stderr().write_all(&out.stderr);
            out.status.code().unwrap_or(1)
        }
        Err(e) => {
            eprintln!("c17: cc: {e}");
            1
        }
    }
}

/// Whether `arg` takes exactly one value, given as its own word or joined.
///
/// These are the options POSIX.2024 XBD 12.2 Guidelines 6 and 7 speak of:
/// the word after one is its option-argument, whatever it looks like. An
/// optional-valued option (`-O`, `--dump-ir`) is not one: its value is only
/// ever joined.
fn takes_one_value(arg: &clap::Arg) -> bool {
    !arg.is_positional()
        && arg.get_action().takes_values()
        && arg
            .get_num_args()
            .is_none_or(|n| n.min_values() == 1 && n.max_values() == 1)
}

/// The spellings, in the rewritten vector, of every option that takes its
/// value as the next word: `-I`, `-o`, `--isystem` and the rest, read off
/// `Args` so that adding an option there is all it takes.
fn separate_value_options() -> &'static [String] {
    static SPELLINGS: std::sync::OnceLock<Vec<String>> = std::sync::OnceLock::new();
    SPELLINGS.get_or_init(|| {
        Args::command()
            .get_arguments()
            .filter(|a| takes_one_value(a))
            .flat_map(|a| {
                let short = a.get_short().map(|c| format!("-{c}"));
                let long = a.get_long().map(|l| format!("--{l}"));
                short.into_iter().chain(long)
            })
            .collect()
    })
}

/// Whether the word after `arg` is its option-argument; see
/// [`separate_value_options`].
fn takes_separate_value(arg: &str) -> bool {
    separate_value_options().iter().any(|s| s == arg)
}

/// Parse a rewritten command line with clap.
///
/// Every option that takes one value takes the next word as it even when that
/// word begins with `-` (XBD 12.2, Guideline 7: an option-argument is not
/// optional), as gcc does: a Makefile whose variable is empty passes
/// `-I -I/common`, which is the directory `-I/common`. clap would otherwise
/// read the second word as an option and call the first one's value missing.
///
/// An attached argument beginning with '=' is kept whole, `-I=dir` being the
/// directory "=dir" as in gcc without a configured sysroot (XBD 12.1).
fn try_parse(argv: &[String]) -> Result<Args, clap::Error> {
    let command = || {
        Args::command().mut_args(|a| {
            if takes_one_value(&a) {
                a.allow_hyphen_values(true)
            } else {
                a
            }
        })
    };
    let argv = argv.iter().map(std::ffi::OsString::from).collect();
    let argv = plib::optarg::keep_leading_equals_with(argv, command);
    let mut matches = command().try_get_matches_from(argv)?;
    Args::from_arg_matches_mut(&mut matches)
}

/// Parse the rewritten command line, refusing it as gcc's driver would.
///
/// clap's own refusal named no program, followed it with a usage block, and
/// named only the letter it stopped at: configure's `-qversion` probe logged
/// `error: unexpected argument '-q' found`. Build logs are read by people
/// looking for which program said what, so every refusal carries `c17:`, and
/// an unknown option is refused in gcc's words. (A missing value never
/// reaches clap: `preprocess_args_from` refuses it, in the user's spelling.)
/// The status is gcc's 1, not clap's 2.
fn parse_args(argv: Vec<String>) -> Args {
    use clap::error::ErrorKind;
    match try_parse(&argv) {
        Ok(args) if !args.has_input() => {
            eprintln!("c17: {}", gettext("fatal error: no input files"));
            std::process::exit(1);
        }
        Ok(args) => args,
        Err(e) => match e.kind() {
            ErrorKind::DisplayHelp
            | ErrorKind::DisplayVersion
            | ErrorKind::DisplayHelpOnMissingArgumentOrSubcommand => plib::optarg::exit(e),
            _ => {
                eprintln!("c17: {}", parse_error_text(&e, &argv));
                std::process::exit(1);
            }
        },
    }
}

/// The text of a parse refusal, without the `c17: ` it is printed after.
fn parse_error_text(e: &clap::Error, argv: &[String]) -> String {
    use clap::error::{ContextKind, ContextValue, ErrorKind};
    let context = |kind| match e.get(kind) {
        Some(ContextValue::String(s)) => Some(s.as_str()),
        _ => None,
    };
    let invalid_arg = context(ContextKind::InvalidArg).unwrap_or_default();
    match e.kind() {
        ErrorKind::UnknownArgument => format!(
            "{} '{}'",
            gettext("error: unrecognized command-line option"),
            unknown_option_culprit(argv, invalid_arg)
        ),
        // clap's first paragraph is the message; the rest is usage and help.
        _ => {
            let text = e.render().to_string();
            let message = text.split("\n\n").next().unwrap_or_default();
            message.trim_end().to_string()
        }
    }
}

/// The argument that held the unknown option clap stopped at.
///
/// clap reads `-qversion` as the short options `-q -v -e ...` and reports the
/// first letter it does not know, so `-q`, where gcc names the whole
/// argument. The argument is the first one that, parsed alone, fails on that
/// same letter: a value such as `-I/q` that merely contains it parses.
fn unknown_option_culprit<'a>(argv: &'a [String], reported: &'a str) -> &'a str {
    use clap::error::{ContextKind, ContextValue, ErrorKind};
    if reported.starts_with("--") || reported.len() != 2 {
        return reported;
    }
    let fails_on_reported = |arg: &str| {
        let Err(e) = try_parse(&[argv[0].clone(), arg.to_string()]) else {
            return false;
        };
        e.kind() == ErrorKind::UnknownArgument
            && matches!(e.get(ContextKind::InvalidArg),
                Some(ContextValue::String(s)) if s == reported)
    };
    argv.iter()
        .skip(1)
        .take_while(|a| *a != "--")
        .filter(|a| a.starts_with('-') && !a.starts_with("--") && a.len() > 1)
        .find(|a| *a == reported || fails_on_reported(a))
        .map_or(reported, String::as_str)
}

/// gcc's `-v` banner, printed when `-v` is given with nothing to compile.
///
/// libtool and autoconf run `$CC -v` and log what it says, and probes that
/// want to know which compiler this is look for the line `gcc version`, so
/// that line carries the version `__GNUC__` claims, with c17 in the place
/// gcc puts its package version. `Target:` and `Thread model:` are spelled
/// as gcc spells them.
fn version_banner(target: &Target) -> String {
    format!(
        "c17 version {pkg}\nTarget: {triple}\nThread model: posix\ngcc version {gnuc} (c17 {pkg})\n",
        pkg = env!("CARGO_PKG_VERSION"),
        triple = target.gcc_triple(),
        gnuc = token::preprocess::GNUC_VERSION.join("."),
    )
}

/// Refuse the `-m` flags that ask for code c17 does not generate.
///
/// What stays is what changes nothing c17 cannot honour: the target's own
/// word size, choosing or tuning for a CPU, and on x86-64 gcc's
/// instruction-set options (`-mavx2`, `-mno-mmx`, ...), which say what the
/// target has (`target::X86Isa`). A CPU choice claims no more than SSE4.2
/// and POPCNT of what it has, so code that tests `__AVX2__` and friends
/// takes its baseline path. `-msse`, `-msse2` and `-mfpmath=sse` name the
/// baseline itself; `-msse2avx` is the assembler's, and `-mvzeroupper` and
/// `-mprefer-vector-width=` speak of code c17 never generates.
/// `-mlong-double-80` is c17's `long double`, and `-mtls-dialect=gnu2`
/// (aarch64's `desc`) the TLS descriptors it reaches a dynamic thread-local
/// through. x86-64's `-mtls-dialect=gnu` is gcc's default there and is taken
/// as well: the descriptor sequence links and runs wherever the
/// `__tls_get_addr` one does, so nothing a build can observe changes.
/// Everything else -- an ABI or code-model change, x87 arithmetic
/// (`-mfpmath=387`), a `long double` of 64 or 128 bits, aarch64's
/// `-mtls-dialect=trad` -- would make the code different from what was
/// asked, so it is an error. gcc's aarch64 driver does not know the x86-64
/// instruction-set options at all, and nor does c17's.
fn check_machine_flags(flags: &[String], target: &Target) {
    // Options the other architecture's gcc driver does not know at all.
    let foreign = |f: &str| match target.arch {
        target::Arch::Aarch64 => {
            // aarch64 gcc has its own `-mgeneral-regs-only`, `-mcmodel=`,
            // `-mharden-sls=` and stack-guard options.
            let own = f == "-mgeneral-regs-only"
                || f.starts_with("-mcmodel=")
                || f.starts_with("-mharden-sls=")
                || f.starts_with("-mstack-protector-guard");
            !own && (target::is_isa_flag(f)
                || machine::X86Options::owns(f)
                || matches!(f, "-msse2avx" | "-mvzeroupper" | "-mno-vzeroupper"))
        }
        target::Arch::X86_64 => {
            f.starts_with("-mbranch-protection=") || f.starts_with("-msign-return-address=")
        }
    };
    if let Some(flag) = flags.iter().find(|f| foreign(f)) {
        eprintln!(
            "c17: {} '{}'",
            gettext("error: unrecognized command-line option"),
            flag
        );
        std::process::exit(1);
    }
    if target.arch == target::Arch::X86_64 {
        if let Some(flag) = flags.iter().find(|f| target::is_unsupported_isa_flag(f)) {
            eprintln!(
                "c17: error: unsupported option '{}' (AVX/FMA extensions are not supported)",
                flag
            );
            std::process::exit(1);
        }
    }
    if let Err(lines) = machine::check_tls_dialect(flags, target.arch) {
        for line in lines {
            eprintln!("c17: {line}");
        }
        std::process::exit(1);
    }
    for flag in flags {
        for (prefix, allow_generic) in [("-march=", false), ("-mtune=", true), ("-mcpu=", true)] {
            if let Some(val) = flag.strip_prefix(prefix) {
                let valid = match target.arch {
                    target::Arch::X86_64 => {
                        posixutils_cc::target_attr::is_valid_x86_cpu(val, allow_generic)
                    }
                    target::Arch::Aarch64 => {
                        if prefix == "-march=" {
                            posixutils_cc::target_attr::is_valid_aarch64_arch(val)
                        } else {
                            posixutils_cc::target_attr::is_valid_aarch64_cpu(val)
                        }
                    }
                };
                if !valid {
                    eprintln!("c17: error: bad value '{}' for '{}' switch", val, prefix);
                    std::process::exit(1);
                }
            }
        }
    }
    let accepted = |flag: &str| {
        flag.starts_with("-march=")
            || flag.starts_with("-mtune=")
            || flag.starts_with("-mcpu=")
            || match target.arch {
                target::Arch::X86_64 => {
                    target::is_isa_flag(flag)
                        || machine::X86Options::owns(flag)
                        || matches!(
                            flag,
                            "-m64"
                                | "-msse2avx"
                                | "-mvzeroupper"
                                | "-mno-vzeroupper"
                                | "-mfpmath=sse"
                                | "-mlong-double-80"
                                | "-mtls-dialect=gnu"
                                | "-mtls-dialect=gnu2"
                                | "-mprefer-vector-width=none"
                                | "-mprefer-vector-width=128"
                                | "-mprefer-vector-width=256"
                                | "-mprefer-vector-width=512"
                        )
                        || target::Profiling::MACHINE_FLAGS.contains(&flag)
                }
                target::Arch::Aarch64 => {
                    matches!(
                        flag,
                        "-mabi=lp64"
                            | "-mlittle-endian"
                            | "-mcmodel=small"
                            | "-mtls-dialect=desc"
                    )
                        || flag.starts_with("-mbranch-protection=")
                        || flag.starts_with("-msign-return-address=")
                }
            }
            // Both are no-ops. Every function's prologue sets up the frame
            // pointer, leaf or not -- `emit_prologue` in `arch/*/frame.rs`
            // pushes %rbp, or stores x29 and x30, unconditionally -- so the
            // `-mno-` form asks for what is already so, and the other only
            // permits an omission c17 never makes.
            || matches!(
                flag,
                "-mno-omit-leaf-frame-pointer" | "-momit-leaf-frame-pointer"
            )
            || (target.os == target::Os::MacOS && flag.starts_with("-mmacosx-version-min="))
    };
    let refused: Vec<&String> = flags.iter().filter(|f| !accepted(f)).collect();
    if refused.is_empty() {
        return;
    }
    for flag in refused {
        eprintln!("c17: {}: {}", gettext("unsupported machine flag"), flag);
    }
    std::process::exit(1);
}

/// x86-64's machine options (`machine::X86Options`), refused in gcc's words
/// where gcc refuses them, alone or beside the rest of the command line.
fn x86_options(args: &Args, target: &Target) -> machine::X86Options {
    let fail = |lines: Vec<String>| -> ! {
        for line in lines {
            eprintln!("c17: {line}");
        }
        std::process::exit(1);
    };
    let options = machine::X86Options::from_flags(&args.mflags, target.os == target::Os::MacOS)
        .unwrap_or_else(|e| fail(e));
    let pic = producing_shared(args) || position_independence(args, target).is_pic();
    let cf_return = args.cf_protection.unwrap_or_default().ret;
    let conflicts = options.conflicts(pic, cf_return);
    if !conflicts.is_empty() {
        fail(conflicts);
    }
    options
}

/// aarch64's `-mbranch-protection=`, the last one given, refused in gcc's
/// words when gcc would refuse it, and on Darwin, which has no property note
/// to carry it, when it asks for a protection. gcc 13 no longer supports the
/// older `-msign-return-address=`: it warns and ignores it.
fn branch_protection(flags: &[String], target: &Target) -> target::BranchProtection {
    for flag in flags {
        if flag.starts_with("-msign-return-address=") {
            driver_warning(&gettext_args(
                "switch '{0}' is no longer supported",
                &[flag],
            ));
        }
    }
    let fail = |msg: String| -> ! {
        eprintln!("c17: {}: {}", gettext("error"), msg);
        std::process::exit(1);
    };
    let protection = target::BranchProtection::from_flags(flags).unwrap_or_else(|e| fail(e));
    if protection.protects() && target.os == target::Os::MacOS {
        let value = flags
            .iter()
            .rev()
            .find_map(|f| f.strip_prefix("-mbranch-protection="))
            .unwrap_or_default();
        fail(gettext_args(
            "'-mbranch-protection={0}' is not supported for this target",
            &[value],
        ));
    }
    protection
}

/// Refuse what `-fcf-protection` and `-pg` cannot do here, in gcc's words:
/// a protection the target has no CET for, `-pg` without a frame pointer or
/// on Darwin, and `-mnop-mcount`'s nop in position-independent code, which
/// gcc refuses whether or not `-pg` is given. And the stack-clash `--param`s
/// aarch64 cannot use, refused whether or not the protection is asked for.
fn check_instrumentation(args: &Args, target: &Target) {
    let cf = args.cf_protection.unwrap_or_default();
    let mut errors = Vec::new();
    if target.arch == target::Arch::Aarch64 {
        errors.extend(args.stack_clash_params().aarch64_errors());
    }
    if !cf.supported_on(target) {
        errors.push(gettext_args(
            "'-fcf-protection={0}' is not supported for this target",
            &[cf.level()],
        ));
    }
    if args.profile && target.os == target::Os::MacOS {
        errors.push(gettext("'-pg' is not supported for this target"));
    }
    if args.profile && args.omit_frame_pointer && !args.preprocess_only {
        errors.push(gettext("-pg and -fomit-frame-pointer are incompatible"));
    }
    let pic = producing_shared(args) || position_independence(args, target).is_pic();
    if target.arch == target::Arch::X86_64 && pic && target::Profiling::from_flags(&args.mflags).nop
    {
        errors.push(gettext("'-mnop-mcount' is not implemented for '-fPIC'"));
    }
    if errors.is_empty() {
        return;
    }
    for error in errors {
        eprintln!("c17: {}: {}", gettext("error"), error);
    }
    std::process::exit(1);
}

/// The language a `-x` name selects: `Some(None)` for `none`, which goes back
/// to reading operands by suffix; `None` for a language c17 does not compile.
fn source_language(name: &str) -> Option<Option<&'static str>> {
    match name {
        "c" => Some(Some("c")),
        "cpp-output" => Some(Some("cpp-output")),
        "assembler" => Some(Some("assembler")),
        "assembler-with-cpp" => Some(Some("assembler-with-cpp")),
        "none" => Some(None),
        _ => None,
    }
}

/// What a `-g` option does to debug information: `Some(Some(on))` for one
/// that turns it on or off, `Some(None)` for none of c17's business, `None`
/// when `arg` is not one of these.
///
/// Every level from 1 up, `-ggdb` and `-gdwarf[-N]` are the DWARF c17 emits;
/// level 0 is none. The level's detail (macro definitions at 3, line tables
/// only at 1) is not something c17 varies.
fn debug_flag_level(arg: &str) -> Option<Option<bool>> {
    let level = match arg {
        "-g" | "-ggdb" | "-gdwarf" => return Some(Some(true)),
        _ => arg
            .strip_prefix("-ggdb")
            .or_else(|| arg.strip_prefix("-gdwarf-"))
            .or_else(|| arg.strip_prefix("-g"))?,
    };
    match level {
        "0" if !arg.starts_with("-gdwarf") => Some(Some(false)),
        "1" | "2" | "3" => Some(Some(true)),
        "4" | "5" if arg.starts_with("-gdwarf-") => Some(Some(true)),
        _ => None,
    }
}

/// Split the suffix of a `-g...` argument as a POSIX short-flag cluster
/// (`-gc` -> `["-c"]`, `-go` -> `["-o"]` taking the next word), returning
/// `None` if any character is not a valid c17 short flag.
fn split_g_short_cluster(rest: &str) -> Option<(Vec<String>, bool)> {
    let mut flags = Vec::new();
    let mut chars = rest.chars();
    while let Some(c) = chars.next() {
        match c {
            'c' | 'S' | 'E' | 's' | 'v' | 'w' | 'P' | 'C' | 'M' | 'g' => {
                if c != 'g' {
                    flags.push(format!("-{c}"));
                }
            }
            'o' => {
                let tail: String = chars.collect();
                if tail.is_empty() {
                    flags.push("-o".to_string());
                    return Some((flags, true));
                }
                flags.push("-o".to_string());
                flags.push(tail);
                return Some((flags, false));
            }
            _ => return None,
        }
    }
    Some((flags, false))
}

/// `-g` options that tune how debug information is laid out rather than
/// whether there is any.
fn is_known_ignorable_g_flag(arg: &str) -> bool {
    matches!(
        arg,
        "-gsplit-dwarf"
            | "-gz"
            | "-grecord-gcc-switches"
            | "-gno-record-gcc-switches"
            | "-gstrict-dwarf"
            | "-gno-strict-dwarf"
            | "-gcolumn-info"
            | "-gno-column-info"
            | "-gline-tables-only"
            | "-gpubnames"
            | "-gno-pubnames"
    ) || arg.starts_with("-gz=")
}

/// Check if a file is a C source file (by extension)
fn is_source_file(path: &str) -> bool {
    path.ends_with(".c") || path.ends_with(".i") || path == "-"
}

/// A `.i` operand is already the output of `c17 -E` (POSIX c17, OPERANDS).
///
/// Standard input is not one of these: like GCC, c17 reads `-` as ordinary
/// C source, there being no suffix to say otherwise.
fn is_preprocessed_file(path: &str) -> bool {
    path.ends_with(".i")
}

/// Suffixes gcc hands to a front end c17 does not have, each with what c17
/// says about it. gcc fails on these when that front end is not installed
/// ("cannot execute 'cc1plus'"), so c17 fails too, rather than passing a
/// source file to the linker. A C++ header (`.hpp`, ...) is C++ here: gcc
/// precompiles it with the C++ front end.
const FOREIGN_SUFFIXES: &[(&str, &[&str])] = &[
    (
        "c17 does not compile C++",
        &[
            "cc", "cp", "cxx", "cpp", "CPP", "c++", "C", "ii", "hh", "H", "hp", "hxx", "hpp",
            "HPP", "h++", "tcc",
        ],
    ),
    ("c17 does not compile Objective-C", &["m", "mi"]),
    ("c17 does not compile Objective-C++", &["mm", "M", "mii"]),
    (
        "c17 does not compile Fortran",
        &[
            "f", "for", "ftn", "F", "FOR", "FTN", "fpp", "FPP", "f90", "f95", "f03", "f08", "F90",
            "F95", "F03", "F08",
        ],
    ),
    ("c17 does not compile Go", &["go"]),
    ("c17 does not compile D", &["d", "di", "dd"]),
    ("c17 does not compile Ada", &["ads", "adb"]),
    ("c17 does not compile Modula-2", &["mod"]),
];

/// What an operand's suffix says it is, as gcc reads suffixes. One that names
/// no language is a linker input -- an object or library under any name, a
/// linker script, a version script -- which gcc passes to the linker as-is.
fn lang_by_suffix(path: &str) -> Lang {
    if is_preprocessed_file(path) {
        return Lang::Preprocessed;
    }
    if is_source_file(path) {
        return Lang::C;
    }
    let suffix = Path::new(path).extension().and_then(|s| s.to_str());
    match suffix {
        Some("S" | "sx") => Lang::AsmCpp,
        Some("s") => Lang::Asm,
        Some("h") => Lang::Header,
        Some(suffix) => FOREIGN_SUFFIXES
            .iter()
            .find(|(_, suffixes)| suffixes.contains(&suffix))
            .map_or(Lang::LinkerInput, |(why, _)| Lang::Foreign(why)),
        None => Lang::LinkerInput,
    }
}

/// What kind of thing a pathname operand names.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum OperandKind {
    /// `.c`, `.i`, or a bare `-`; or a `.h` under `-E`, `-M` or `-MM`.
    Source,
    /// `.s`, `.S` or `.sx`.
    Asm,
    /// Anything the linker reads: an object or library, a linker script, or
    /// whatever else names no language. It goes to the linker in its place.
    LinkerInput,
    /// A language c17 does not compile, with what to say about it.
    Foreign(&'static str),
    /// Under `-E`, `-M` or `-MM`, an input that is not preprocessed -- plain
    /// assembler, or C already preprocessed: gcc passes it over without
    /// opening it, writing nothing.
    PassedOver,
}

/// A pathname operand together with its kind, keeping argument order.
#[derive(Debug, Clone)]
struct Operand {
    path: String,
    kind: OperandKind,
}

/// What an operand is read as: by `-x` when one applied to it, else by its
/// suffix.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum Lang {
    /// C source: `.c`, `-`, or `-x c`.
    C,
    /// Already preprocessed: `.i`, or `-x cpp-output`.
    Preprocessed,
    /// Assembly: `.s`, or `-x assembler`.
    Asm,
    /// Assembly to preprocess first: `.S`, `.sx`, or
    /// `-x assembler-with-cpp`.
    AsmCpp,
    /// A C header, `.h`: gcc preprocesses it under `-E`, `-M` and `-MM`, and
    /// otherwise writes a precompiled header.
    Header,
    /// A suffix that names no language: for the linker.
    LinkerInput,
    /// A language gcc compiles and c17 does not, with what to say about it.
    Foreign(&'static str),
}

/// Whether a linker-input operand never reaches the linker in this run, so
/// that the driver itself must check it exists.
///
/// gcc errors "linker input file not found" for a missing linker input when
/// nothing is linked (`-c`, `-S`, `-E`); a build naming a file it never made
/// must fail, not succeed with a warning. When linking, the linker reports a
/// missing input itself.
fn bypasses_linker(kind: OperandKind, link_phase: bool) -> bool {
    match kind {
        OperandKind::LinkerInput => !link_phase,
        OperandKind::Source
        | OperandKind::Asm
        | OperandKind::Foreign(_)
        | OperandKind::PassedOver => false,
    }
}

impl Operand {
    fn classify(path: String, args: &Args) -> Self {
        let preprocessing = args.preprocess_only || args.dependencies_replace_output();
        let kind = match args.lang_of(&path) {
            Lang::Asm | Lang::Preprocessed if preprocessing => OperandKind::PassedOver,
            Lang::C | Lang::Preprocessed => OperandKind::Source,
            Lang::Header if preprocessing => OperandKind::Source,
            Lang::Header => OperandKind::Foreign("c17 does not write precompiled headers"),
            Lang::Asm | Lang::AsmCpp => OperandKind::Asm,
            Lang::LinkerInput => OperandKind::LinkerInput,
            Lang::Foreign(why) => OperandKind::Foreign(why),
        };
        Operand { path, kind }
    }
}

/// Name a scratch file inside the per-run temporary directory.
///
/// The directory itself is created by `tempfile`, which is why these names
/// need no PID or randomness of their own: the directory is unpredictable,
/// created with `O_EXCL`, and removed when the run ends.
///
/// The name is prefixed with the operand's position because one run compiles
/// every operand into this one directory, and a file stem is not unique across
/// them: `c17 a/util.c b/util.c` names both outputs `util.o`.
fn scratch_path(scratch: &Path, operand_id: usize, stem: &str, ext: &str) -> String {
    scratch
        .join(format!("{}-{}.{}", operand_id, stem, ext))
        .to_string_lossy()
        .into_owned()
}

/// The file stem used to name a source operand's outputs.
fn operand_stem(path: &str) -> &str {
    if path == "-" {
        return "stdin";
    }
    Path::new(path)
        .file_stem()
        .and_then(|s| s.to_str())
        .unwrap_or("a")
}

/// Decide where a source operand's object file goes.
fn source_object_name(path: &str, args: &Args, scratch: &Path, operand_id: usize) -> ObjectName {
    let stem = operand_stem(path);
    if args.compile_only {
        // -c writes an object the user keeps. `-o` names it; otherwise it is
        // $(basename operand .c).o in the current directory.
        ObjectName::Keep(args.output.clone().unwrap_or_else(|| format!("{}.o", stem)))
    } else {
        ObjectName::Temp(scratch_path(scratch, operand_id, stem, "o"))
    }
}

/// Assemble a `.s`/`.S` operand.
///
/// Returns the object path, or `None` when `-c` wrote a named object that is
/// not a link input.
fn assemble_operand(
    path: &str,
    args: &Args,
    target: &Target,
    scratch: &Path,
    operand_id: usize,
) -> Result<Option<String>, StepError> {
    let stem = operand_stem(path);
    let obj_file = if args.compile_only {
        args.output.clone().unwrap_or_else(|| format!("{}.o", stem))
    } else {
        scratch_path(scratch, operand_id, stem, "o")
    };

    // .S files need preprocessing, .s files do not.
    let needs_cpp = args.lang_of(path) == Lang::AsmCpp;
    let (asm_to_assemble, _asm_guard) = if needs_cpp {
        let temp_s = scratch_path(scratch, operand_id, stem, "s");
        let guard = Some(plib::tmp::SignalUnlinkGuard::new(Path::new(&temp_s)));
        let preprocessed = preprocess_asm(path, args, target)?;
        std::fs::write(&temp_s, &preprocessed).map_err(|e| {
            StepError::Attributed(format!("{temp_s}: {}", plib::diag::io_error_text(&e)))
        })?;
        (temp_s, guard)
    } else {
        (path.to_string(), None)
    };

    let status =
        AssemblerCommand::new(target.os, &args.asm_settings(), &asm_to_assemble, &obj_file)
            .run()?;

    if needs_cpp {
        let _ = std::fs::remove_file(&asm_to_assemble);
    }

    if !status.success() {
        return Err(StepError::Operand(io::Error::other("assembler failed")));
    }

    if args.compile_only {
        Ok(None)
    } else {
        Ok(Some(obj_file))
    }
}

/// How to assemble one `.s` file: the program and its arguments.
///
/// Normally this is `as`: the first one in a `-B` prefix, else the system's.
/// Every `.s` is assembled so -- the code generated for a `.c` too -- so the
/// `-Wa,` options reach the assembler whatever the operand was. On Darwin
/// with a debug prefix map in effect it is the host driver instead: Apple's
/// assembler is clang's integrated assembler, which records its own working
/// directory in the DWARF line table unless it is told the mapping, and only
/// the driver forwards `-fdebug-prefix-map` to it. GNU `as` records no such
/// directory.
#[derive(Debug, Clone, PartialEq, Eq)]
struct AssemblerCommand {
    program: String,
    args: Vec<String>,
}

/// What every assembler run of one invocation is given, whatever the
/// operand: a `.s`, a preprocessed `.S`, or the code generated for a `.c`.
struct AsmSettings<'a> {
    debug: bool,
    debug_map: PrefixMap,
    /// `-Wa,` and `-Xassembler`, passed on in order as gcc passes them.
    options: &'a [String],
    /// gcc's `-B` prefixes, searched for the assembler.
    prefixes: &'a [String],
    /// `-msse2avx`: GNU `as` is to encode every SSE instruction with a VEX
    /// prefix. gcc's spec passes it on unless `-mavx` is given, under which
    /// gcc writes the VEX forms itself.
    sse2avx: bool,
}

impl Args {
    fn asm_settings(&self) -> AsmSettings<'_> {
        let given = |flag: &str| self.mflags.iter().any(|f| f == flag);
        AsmSettings {
            debug: self.debug > 0,
            debug_map: self.prefix_maps().debug,
            options: &self.asm_options,
            prefixes: &self.prefixes,
            sse2avx: given("-msse2avx") && !given("-mavx"),
        }
    }
}

/// The program `name` as gcc's driver finds it: the first `-B` prefix that
/// holds it, the prefix and the name simply concatenated (`-B/x/foo-` names
/// `/x/foo-as`), else `name` alone, found on PATH. A prefix naming a
/// directory without its trailing `/` is given one, as gcc gives it.
fn find_subprogram(prefixes: &[String], name: &str) -> String {
    prefixes
        .iter()
        .map(|prefix| {
            if !prefix.ends_with('/') && Path::new(prefix).is_dir() {
                format!("{prefix}/{name}")
            } else {
                format!("{prefix}{name}")
            }
        })
        .find(|candidate| is_executable_file(Path::new(candidate)))
        .unwrap_or_else(|| name.to_string())
}

/// Whether `path` is a regular file this process may run.
fn is_executable_file(path: &Path) -> bool {
    let Ok(meta) = std::fs::metadata(path) else {
        return false;
    };
    #[cfg(unix)]
    {
        use std::os::unix::fs::PermissionsExt;
        meta.is_file() && meta.permissions().mode() & 0o111 != 0
    }
    #[cfg(not(unix))]
    {
        meta.is_file()
    }
}

impl AssemblerCommand {
    fn new(os: Os, settings: &AsmSettings, input: &str, output: &str) -> Self {
        let mut args = Vec::new();
        let program = if os == Os::MacOS && !settings.debug_map.is_empty() {
            args.extend(["-c", "-x", "assembler", input, "-o", output].map(String::from));
            if settings.debug {
                args.push("-g".to_string());
            }
            args.extend(
                settings
                    .debug_map
                    .entries()
                    .map(|(old, new)| format!("-fdebug-prefix-map={old}={new}")),
            );
            // The driver finds its assembler by the prefixes too, and hands
            // it each option whole.
            args.extend(settings.prefixes.iter().map(|p| format!("-B{p}")));
            for option in settings.options {
                args.extend(["-Xassembler".to_string(), option.clone()]);
            }
            linkargs::HOST_DRIVER.to_string()
        } else {
            if settings.debug {
                args.push("-g".to_string());
            }
            // GNU `as` only: Apple's assembler has no such option, and the
            // encoding is a matter of speed, not of what the code does.
            if settings.sse2avx && os != Os::MacOS {
                args.push("-msse2avx".to_string());
            }
            args.extend(settings.options.iter().cloned());
            args.extend(["-o", output, input].map(String::from));
            find_subprogram(settings.prefixes, "as")
        };
        AssemblerCommand { program, args }
    }

    fn command(&self) -> Command {
        let mut cmd = Command::new(&self.program);
        cmd.args(&self.args);
        cmd
    }

    fn run(&self) -> Result<std::process::ExitStatus, StepError> {
        self.command().status().map_err(|e| {
            StepError::Attributed(format!(
                "{}: {}",
                self.program,
                plib::diag::io_error_text(&e)
            ))
        })
    }
}

/// Whether `a` and `b` refer to the same regular file on disk (by `(dev, ino)`
/// on Unix), used to prevent `-o` from clobbering an input file (DRIVER-1).
fn same_regular_file(a: &Path, b: &Path) -> bool {
    let (Ok(ma), Ok(mb)) = (std::fs::metadata(a), std::fs::metadata(b)) else {
        return false;
    };
    if !ma.is_file() || !mb.is_file() {
        return false;
    }
    #[cfg(unix)]
    {
        use std::os::unix::fs::MetadataExt;
        ma.dev() == mb.dev() && ma.ino() == mb.ino()
    }
    #[cfg(not(unix))]
    {
        std::fs::canonicalize(a).ok() == std::fs::canonicalize(b).ok()
    }
}

/// Refuse any invocation whose planned output file resolves to the same
/// regular file as an input operand (DRIVER-1).
fn check_output_not_input(operands: &[Operand], args: &Args, link_phase: bool) {
    let mut outputs: Vec<String> = Vec::new();
    if let Some(ref out) = args.output {
        if out != "-" {
            outputs.push(out.clone());
        }
    } else if link_phase {
        outputs.push("a.out".to_string());
    } else if args.asm_only {
        for op in operands {
            if op.kind == OperandKind::Source {
                outputs.push(format!("{}.s", operand_stem(&op.path)));
            }
        }
    } else if args.compile_only {
        for op in operands {
            if matches!(op.kind, OperandKind::Source | OperandKind::Asm) {
                outputs.push(format!("{}.o", operand_stem(&op.path)));
            }
        }
    }
    if let Some(ref mf) = args.deps_file {
        if mf != "-" {
            outputs.push(mf.clone());
        }
    }
    for out in &outputs {
        let out_path = Path::new(out);
        for op in operands {
            if op.path == "-" || op.kind == OperandKind::PassedOver {
                continue;
            }
            if same_regular_file(Path::new(&op.path), out_path) {
                eprintln!(
                    "c17: fatal error: input file '{}' is the same as output file",
                    op.path
                );
                std::process::exit(1);
            }
        }
    }
}

/// Build the final link line from the rescanned argument order.
///
/// `operand_objects` is indexed by pathname-operand position and holds the
/// object each operand contributes, if any. Walking `scanned` therefore places
/// every `-L`/`-l`/`-R` exactly where it appeared relative to the operands.
///
/// If the rescan disagrees with what clap collected — which would mean the
/// rescan read an option's value as an operand, or the reverse — the ordering
/// is not trustworthy, so this falls back to the unordered shape (every object, then
/// every `-L`, then every `-l`, then every `-R`) rather than emitting a
/// scrambled link line.
fn build_link_line(
    scanned: &[linkargs::LinkArg],
    args: &Args,
    operand_objects: &[Option<String>],
) -> Vec<LinkItem> {
    let scanned_operands: Vec<&String> = scanned
        .iter()
        .filter_map(|a| match a {
            linkargs::LinkArg::Operand(p) => Some(p),
            _ => None,
        })
        .collect();

    let ordering_recovered = scanned_operands.len() == args.files.len()
        && scanned_operands
            .iter()
            .zip(&args.files)
            .all(|(a, b)| *a == b);

    if !ordering_recovered {
        let mut out: Vec<LinkItem> = operand_objects
            .iter()
            .flatten()
            .cloned()
            .map(LinkItem::Object)
            .collect();
        out.extend(args.lib_paths.iter().cloned().map(LinkItem::LibPath));
        out.extend(args.libraries.iter().cloned().map(LinkItem::Library));
        out.extend(args.run_paths.iter().cloned().map(LinkItem::RunPath));
        out.extend(args.linker_flags.iter().cloned().map(LinkItem::Flag));
        return out;
    }

    let mut out = Vec::new();
    let mut operand_idx = 0;
    for item in scanned {
        match item {
            linkargs::LinkArg::Operand(_) => {
                if let Some(Some(obj)) = operand_objects.get(operand_idx) {
                    out.push(LinkItem::Object(obj.clone()));
                }
                operand_idx += 1;
            }
            linkargs::LinkArg::LibPath(d) => out.push(LinkItem::LibPath(d.clone())),
            linkargs::LinkArg::Library(l) => out.push(LinkItem::Library(l.clone())),
            linkargs::LinkArg::RunPath(d) => out.push(LinkItem::RunPath(d.clone())),
            linkargs::LinkArg::Flag(f) => out.push(LinkItem::Flag(f.clone())),
        }
    }
    out
}

/// Whether the output is a shared object.
///
/// POSIX spells this `-G`; `--shared` is the GCC-compatible long form that
/// predates it. They mean the same thing.
fn producing_shared(args: &Args) -> bool {
    args.shared || args.shared_object
}

/// The position independence this compilation generates code with, and its
/// `__PIC__`/`__PIE__` macros describe: the last of the `-fpic` family, or
/// the target's default. `-shared` is a link option and changes neither, as
/// in gcc; the code generator makes shared-object code of its own accord
/// (see `process_file`).
fn position_independence(args: &Args, target: &Target) -> target::PositionIndependence {
    args.pic_flag
        .unwrap_or_else(|| target::PositionIndependence::target_default(target))
}

/// The stack the compiler runs on.
///
/// The front end descends recursively through the source: about fifteen Rust
/// frames for every `(` of an expression, one per nested `struct`, and one per
/// `case` label, since a labeled statement holds the statement it labels. C17
/// 5.2.4.1 asks for 63 levels of parenthesised expression and 63 of nested
/// structure, and real generated source goes far past that -- the torture
/// suite alone has a `switch` with a thousand consecutive labels.
///
/// The default 8 MB is not enough for those, and running out of it is a Rust
/// panic about a stack overflow rather than a diagnostic naming a translation
/// limit. Running the compile on a thread of our own makes the size ours to
/// choose rather than the shell's.
const COMPILER_STACK_BYTES: usize = 256 * 1024 * 1024;

fn run_compiler_thread() -> i32 {
    match compile_main() {
        Ok(()) => 0,
        Err(e) => {
            if let Some(io_err) = e.downcast_ref::<io::Error>() {
                eprintln!("c17: {}", plib::diag::io_error_text(io_err));
            } else {
                eprintln!("c17: {e}");
            }
            1
        }
    }
}

thread_local! {
    /// Current source operand being compiled on this thread, for ICE diagnostics.
    static CURRENT_OPERAND: std::cell::RefCell<Option<String>> =
        const { std::cell::RefCell::new(None) };
}

fn install_ice_panic_hook() {
    std::panic::set_hook(Box::new(|info| {
        let msg = if let Some(s) = info.payload().downcast_ref::<&str>() {
            *s
        } else if let Some(s) = info.payload().downcast_ref::<String>() {
            s.as_str()
        } else {
            "unexpected compiler panic"
        };
        let operand = CURRENT_OPERAND.with(|c| c.borrow().clone());
        match operand {
            Some(op) => eprintln!("c17: internal compiler error: {msg} (in '{op}')"),
            None => eprintln!("c17: internal compiler error: {msg}"),
        }
        if let Some(loc) = info.location() {
            eprintln!(
                "c17: note: panicked at {}:{}:{}",
                loc.file(),
                loc.line(),
                loc.column()
            );
        }
    }));
}

fn main() -> ! {
    plib::io::ensure_std_fds_open();
    install_ice_panic_hook();
    // `RUST_MIN_STACK` is honoured, so a build that needs still more has a way
    // to say so without a rebuild. Fall back to the default stack size if a
    // tight `RLIMIT_AS` or overcommit policy refuses the large reservation.
    let stack = std::env::var("RUST_MIN_STACK")
        .ok()
        .and_then(|v| v.parse().ok())
        .unwrap_or(COMPILER_STACK_BYTES);
    // The error is reported on the compiler thread and turned into a status
    // there: `Box<dyn Error>` is not `Send`, and there is nothing useful to
    // carry back across the join anyway.
    std::thread::Builder::new()
        .stack_size(stack)
        .spawn(run_compiler_thread)
        .or_else(|_| std::thread::Builder::new().spawn(run_compiler_thread))
        .expect("failed to start the compiler thread")
        .join()
        .map(std::process::exit)
        .unwrap_or_else(|_| std::process::exit(4))
}

fn compile_main() -> Result<(), Box<dyn std::error::Error>> {
    plib::diag::init_locale("c17");

    if std::env::var_os(linkargs::LINK_GUARD_ENV).is_some() {
        eprintln!(
            "c17: fatal error: host driver '{}' resolved back to c17; set {} to another C driver",
            linkargs::HOST_DRIVER,
            linkargs::HOST_DRIVER_ENV
        );
        std::process::exit(1);
    }

    let argv = preprocess_args();
    // Rescan for the -L/-l/-R order relative to the operands, which clap's
    // per-flag collection cannot preserve. Done before parsing so a parse
    // failure still exits the usual way.
    let scanned = linkargs::scan(argv.iter().cloned(), takes_separate_value);
    let mut args = parse_args(argv);

    if let Some(stage) = &args.dump_ir {
        if let Err(msg) = validate_dump_ir_stage(stage) {
            eprintln!("c17: error: {msg}");
            std::process::exit(1);
        }
    }
    if args.deps_generated && !args.dependencies_replace_output() {
        eprintln!(
            "c17: {}",
            gettext("error: '-MG' may only be used with '-M' or '-MM'")
        );
        std::process::exit(1);
    }

    if args.no_warnings {
        diag::suppress_warnings();
    }
    if !args.no_warnings {
        match args.opt_note.as_deref() {
            Some("fast") => eprintln!(
                "c17: {}",
                gettext(
                    "-Ofast: compiling at -O3; IEEE arithmetic is not relaxed, \
                     c17 has no fast-math mode"
                )
            ),
            Some("z") => eprintln!(
                "c17: {}",
                gettext("-Oz: compiling at -Os; c17 has no smaller tier")
            ),
            _ => {}
        }
    }
    if args.fpermissive {
        diag::set_permissive();
    }
    if args.fno_diagnostics_show_option {
        diag::set_show_option(false);
    }
    // Both of these were parsed into fields nothing read, so the flags were
    // accepted and did nothing. They now mean what they mean to gcc: the
    // builtins whose names do not begin with `__builtin_` stop being builtins.
    if args.fno_builtin {
        builtins::set_no_builtin();
    }
    // `-fno-gnu89-inline` is the default, and `overrides_with` makes the last
    // of the pair on the command line the one that survives.
    if args.fgnu89_inline {
        builtins::set_gnu89_inline(true);
    }
    if !args.fno_builtin_funcs.is_empty() {
        builtins::set_no_builtin_funcs(args.fno_builtin_funcs.iter().cloned().collect());
    }
    // The `-W` options reach the places that emit warnings, which are
    // nowhere near here: the groups `-Wno-<name>` turns off, `-Wpedantic`
    // and `-pedantic-errors`, and `-Werror` with its relatives.
    let warning_options: Vec<&str> = args.warnings.iter().map(String::as_str).collect();
    diag::set_warning_options(&warning_options);

    // Set when `-Werror` makes an error of a command-line warning; see
    // `driver_leniency`. Every such warning is given before stopping.
    let mut refused = false;
    for option in &args.ignored_options {
        refused |= driver_leniency(&format!(
            "{}: {}",
            gettext("unrecognized option, ignored"),
            option
        ));
    }
    for option in &args.other_language_options {
        if let f_options::Verdict::Known(Effect::ForLanguages(languages)) =
            f_options::classify(&option[2..])
        {
            refused |= driver_leniency(&gettext_args(
                "command-line option '{0}' is valid for {1} but not for C",
                &[option, languages],
            ));
        }
    }
    for option in &args.unsupported_options {
        refused |= diag::command_line_group_warning(
            f_options::UNSUPPORTED_WARNING,
            &gettext_args("'{0}' is not supported; ignored", &[option]),
        );
    }

    // Validate -std= alongside the other argument checks, before any
    // early-return path, so a typo is never silently accepted.
    match args.std_request() {
        Err(spec) => {
            eprintln!(
                "c17: {}: '{}'",
                gettext("unrecognized C standard for -std="),
                spec
            );
            std::process::exit(1);
        }
        // Say plainly that C90 was not honoured.
        // c17 compiles C17 and only C17, so the flag is accepted -- build
        // systems pass it unconditionally -- but silently ignoring it is what
        // let __STDC_VERSION__ disagree with the binary's own name once
        // already. A C99 or C11 program is a C17 program, so asking for
        // either is met.
        Ok(Some(StdRequest::Ignored)) if diag::warning_group_enabled(STD_DIALECT_WARNING) => {
            let spec = args.c17_std.as_deref().unwrap_or_default();
            driver_warning(&gettext_args(
                "'-std={0}' ignored; c17 compiles C17 (ISO/IEC 9899:2018) only",
                &[spec],
            ));
        }
        Ok(_) => {}
    }

    // Handle --print-targets
    if args.print_targets {
        println!("  Registered Targets:");
        println!("    aarch64    - AArch64 (little endian)");
        println!("    x86-64     - 64-bit X86: EM64T and AMD64");
        return Ok(());
    }

    // Detect target (use --target if specified, otherwise detect host)
    let mut target = if let Some(ref triple) = args.target {
        match Target::from_triple(triple) {
            Some(t) => t,
            None => {
                eprintln!("c17: {}: {}", gettext("unsupported target"), triple);
                std::process::exit(1);
            }
        }
    } else {
        Target::host()
    };

    if args.verbose && args.files.is_empty() && !args.has_link_input() {
        eprint!("{}", version_banner(&target));
        return Ok(());
    }

    // Validate Apple `-arch` flags against the target architecture (DRIVER-12).
    for arch_name in &args.arch_flags {
        let matches_target = match target.arch {
            target::Arch::X86_64 => arch_name == "x86_64",
            target::Arch::Aarch64 => matches!(arch_name.as_str(), "arm64" | "aarch64"),
        };
        if !matches_target {
            eprintln!(
                "c17: error: unsupported or conflicting '-arch {}' for target '{}'",
                arch_name,
                target.gcc_triple()
            );
            std::process::exit(1);
        }
    }

    // On macOS, honor SDKROOT when neither `--sysroot` nor `-isysroot` was given.
    if target.os == Os::MacOS && args.sysroot.is_none() {
        if let Ok(sdk) = std::env::var("SDKROOT") {
            if !sdk.is_empty() {
                args.sysroot = Some(sdk);
            }
        }
    }

    check_machine_flags(&args.mflags, &target);
    check_instrumentation(&args, &target);
    if target.arch == target::Arch::X86_64 {
        target.x86_isa = target::X86Isa::from_flags(&args.mflags);
        target.x86 = x86_options(&args, &target);
    } else {
        target.branch_protection = branch_protection(&args.mflags, &target);
        target.aarch64_isa = target::Aarch64Isa::from_flags(target.os, &args.mflags);
    }
    let code_options =
        f_options::CodeOptions::from_names(&args.fopts, &target).unwrap_or_else(|lines| {
            for line in lines {
                eprintln!("c17: {line}");
            }
            std::process::exit(1);
        });
    target.short_wchar = code_options.short_wchar;
    if code_options.freestanding {
        // gcc's `-ffreestanding` implies `-fno-builtin`.
        builtins::set_no_builtin();
        builtins::set_freestanding();
    }
    // Before anything reads it: the type system, the predefined macros and
    // the preprocessor's character constants all take it from the target.
    if let Some(signedness) = args.plain_char {
        target.plain_char = signedness;
    }

    // Classify operands in a single pass so that argument order survives.
    // The spec deviates from XBD 12.2 to make that order significant
    // (OPTIONS), and EXAMPLE 3 depends on it.
    let operands: Vec<Operand> = args
        .files
        .iter()
        .map(|f| Operand::classify(f.clone(), &args))
        .collect();

    let source_count = operands
        .iter()
        .filter(|o| o.kind == OperandKind::Source)
        .count();
    let compile_count = operands
        .iter()
        .filter(|o| matches!(o.kind, OperandKind::Source | OperandKind::Asm))
        .count();

    if args.verbose && compile_count > 0 {
        eprint!("{}", include_search_list(&args, &target));
    }

    // A single -o names one output. With -c or -S and several inputs it would
    // name each of them in turn, so every output but the last is overwritten.
    // The spec leaves `-c -o` with several inputs unspecified (RATIONALE);
    // say so rather than silently producing one file.
    if args.compile_only && args.output.is_some() && compile_count > 1 {
        refused |= driver_leniency(&format!(
            "{} ({})",
            gettext("-o applies only to the last source operand with -c"),
            compile_count
        ));
    }
    if args.asm_only && args.output.is_some() && source_count > 1 {
        refused |= driver_leniency(&format!(
            "{} ({})",
            gettext("-o applies only to the last source operand with -S"),
            source_count
        ));
    }

    // `-M`/`-MM` is the one combination that cannot be reduced to a warning.
    // The other two leave *something* usable behind -- the last object, or the
    // concatenated `-E` text -- but a dependency file is read by make, and a
    // `.d` holding only the last source's rule is silently wrong: make sees no
    // prerequisites for the others and stops rebuilding them. There is no
    // partial answer worth writing, so refuse instead. `-MF` names the same
    // single file for the same reason, and `-o` also stands in for it here
    // (`dependency_sink`), so both spellings are caught.
    let deps_to_one_file = match args.deps_file.as_deref() {
        Some(p) => p != "-",
        None => args.output.as_deref().is_some_and(|p| p != "-"),
    };
    if args.dependencies_replace_output() && deps_to_one_file && source_count > 1 {
        eprintln!(
            "c17: {} ({})",
            gettext("cannot write the dependency rules for several sources to one file"),
            source_count
        );
        std::process::exit(1);
    }

    // -E is the other unspecified combination, and it resolves the other way:
    // the operands share one output stream, so they concatenate rather than
    // overwrite. Still worth saying, since a makefile expecting one .i per
    // source gets one file holding all of them.
    if args.preprocess_only && args.output.is_some() && source_count > 1 {
        refused |= driver_leniency(&format!(
            "{} ({})",
            gettext("-o collects every source operand into one file with -E"),
            source_count
        ));
    }
    if refused {
        std::process::exit(1);
    }

    let link_phase = !args.compile_only
        && !args.asm_only
        && !args.preprocess_only
        && !args.dependencies_replace_output()
        && !args.dump_tokens
        && !args.dump_ast
        && !args.syntax_only
        && args.dump_ir.is_none();

    // DRIVER-1: refuse any output path that resolves to the same regular file
    // (by `(dev, ino)`) as an input operand BEFORE opening or truncating any
    // output (especially `-E -o`, which truncates ahead of reading inputs).
    check_output_not_input(&operands, &args, link_phase);

    // DRIVER-11: refuse assembling or linking for a non-host target unless the
    // caller explicitly pointed at a cross toolchain (`-B` or `C17_HOST_CC`).
    let host = Target::host();
    if target.arch != host.arch || target.os != host.os {
        let needs_as = (args.compile_only || link_phase) && compile_count > 0;
        let has_host_cc_override = std::env::var(linkargs::HOST_DRIVER_ENV)
            .ok()
            .is_some_and(|s| !s.is_empty());
        if (needs_as && args.prefixes.is_empty())
            || (link_phase && args.prefixes.is_empty() && !has_host_cc_override)
        {
            eprintln!(
                "c17: error: cannot assemble or link for '{}' with the host toolchain; use -S",
                target.gcc_triple()
            );
            std::process::exit(1);
        }
    }

    // Lazily created scratch directory so `-E`, `-M`, and `-fsyntax-only`
    // never leave a directory behind on SIGPIPE or early exit.
    let mut scratch = LazyScratch::new();

    // Opened once, before the loop, so several source operands concatenate
    // into one `-E` output rather than each truncating the last.
    let writes = operands.iter().any(|o| o.kind != OperandKind::PassedOver);
    let mut pp_out = PreprocessSink::open(&args, writes)?;
    // The object each operand contributes to the link, by operand index.
    // `None` means the operand contributes nothing (`-c`, an early-exit mode,
    // or a language c17 does not compile).
    let mut operand_objects: Vec<Option<String>> = vec![None; operands.len()];
    // POSIX c17, CONSEQUENCES OF ERRORS: diagnose, keep compiling the
    // remaining operands, skip the link, exit non-zero.
    let mut failed = false;
    let mut pp_failed = false;
    let mut pp_wrote = false;
    let mut had_ice = false;

    for (idx, op) in operands.iter().enumerate() {
        if op.kind == OperandKind::LinkerInput && !link_phase {
            unused_linker_input(&op.path);
        }
        if bypasses_linker(op.kind, link_phase) {
            if let Err(e) = std::fs::metadata(&op.path) {
                eprintln!(
                    "c17: {}: {}: {}: {}",
                    gettext("error"),
                    op.path,
                    gettext("linker input file not found"),
                    plib::diag::io_error_text(&e)
                );
                failed = true;
                continue;
            }
        }
        CURRENT_OPERAND.with(|c| *c.borrow_mut() = Some(op.path.clone()));
        let step = std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| match op.kind {
            OperandKind::Foreign(why) => {
                eprintln!("c17: {}: {}: {}", gettext("error"), op.path, gettext(why));
                failed = true;
            }
            OperandKind::LinkerInput => operand_objects[idx] = Some(op.path.clone()),
            OperandKind::PassedOver => {}
            // POSIX c17, OPTIONS: with -E "no compilation shall be performed",
            // so an assembler operand is never handed to `as`. One to
            // preprocess (`.S`) is preprocessed and its text written, as gcc
            // does; plain assembler is `PassedOver`.
            OperandKind::Asm if args.preprocess_only || args.dependencies_replace_output() => {
                let result = preprocess_asm_operand(&op.path, &args, &target, &mut *pp_out.writer);
                diag::finish_unit();
                match result {
                    Ok(()) => pp_wrote = true,
                    Err(e) => {
                        eprintln!("c17: {}: {}", op.path, plib::diag::io_error_text(&e));
                        failed = true;
                        pp_failed = true;
                    }
                }
                diag::reset_counts();
            }
            OperandKind::Asm if args.asm_only => {
                // `-S` stops before assembly: plain `.s` needs nothing, while
                // `.S` is still preprocessed for errors and `-MD` rules.
                if args.lang_of(&op.path) == Lang::AsmCpp {
                    let result = preprocess_asm(&op.path, &args, &target);
                    diag::finish_unit();
                    if let Err(e) = result {
                        eprintln!("c17: {}: {}", op.path, plib::diag::io_error_text(&e));
                        failed = true;
                    }
                    diag::reset_counts();
                }
            }
            OperandKind::Asm => {
                let result = scratch
                    .path()
                    .and_then(|dir| assemble_operand(&op.path, &args, &target, dir, idx));
                diag::finish_unit();
                match result {
                    Ok(Some(obj)) => {
                        scratch.track_file(&obj);
                        operand_objects[idx] = Some(obj);
                    }
                    Ok(None) => {}
                    Err(e) => {
                        e.report(&op.path);
                        failed = true;
                    }
                }
                diag::reset_counts();
            }
            OperandKind::Source => {
                let needs_scratch = !args.preprocess_only
                    && !args.dependencies_replace_output()
                    && !args.dump_tokens
                    && !args.dump_ast
                    && !args.syntax_only
                    && !args.asm_only
                    && args.dump_ir.is_none();
                let result = if needs_scratch {
                    scratch.path().and_then(|dir| {
                        let obj_name = source_object_name(&op.path, &args, dir, idx);
                        let mut outputs = Outputs {
                            object: &obj_name,
                            preprocessed: &mut *pp_out.writer,
                        };
                        process_file(&op.path, &args, &target, &mut outputs, dir, idx)
                    })
                } else {
                    let obj_name = ObjectName::Temp(String::new());
                    let mut outputs = Outputs {
                        object: &obj_name,
                        preprocessed: &mut *pp_out.writer,
                    };
                    process_file(&op.path, &args, &target, &mut outputs, Path::new(""), idx)
                };
                // gcc's "warnings being treated as errors" closes the unit's
                // own diagnostics, ahead of the driver's verdict on it.
                diag::finish_unit();
                match result {
                    Ok(Compiled::Nothing) => {
                        if args.preprocess_only || args.dependencies_replace_output() {
                            pp_wrote = true;
                        }
                    }
                    Ok(Compiled::Object { path, temporary }) => {
                        if temporary {
                            scratch.track_file(&path);
                            operand_objects[idx] = Some(path);
                        }
                    }
                    Err(e) => {
                        e.report(&op.path);
                        failed = true;
                        if args.preprocess_only || args.dependencies_replace_output() {
                            pp_failed = true;
                        }
                    }
                }
                // Error state is global and sticky, so clear it before the
                // next operand — otherwise one bad file fails all the rest.
                diag::reset_counts();
            }
        }));
        CURRENT_OPERAND.with(|c| *c.borrow_mut() = None);
        if step.is_err() {
            had_ice = true;
            failed = true;
            pp_failed = true;
            diag::reset_counts();
        }
    }

    let link_line = build_link_line(&scanned, &args, &operand_objects);

    // Something for the linker: an object, or one of the options gcc counts
    // as an input file.
    let has_input =
        args.has_link_input() || link_line.iter().any(|i| matches!(i, LinkItem::Object(_)));

    if !failed && link_phase && has_input {
        let exe_file = args.output.clone().unwrap_or_else(|| "a.out".to_string());
        if let Err(e) = link_objects(&link_line, &exe_file, &args, &target) {
            eprintln!("c17: {}", plib::diag::io_error_text(&e));
            failed = true;
        }
    }

    if failed {
        // process::exit skips Drop, so flush valid `-E` output produced by
        // other operands (e.g. `-E -o out missing.o ok.c`) and discard the
        // `-o` file only when preprocessing itself failed or wrote nothing.
        if pp_failed || !pp_wrote {
            pp_out.discard();
        } else {
            pp_out.flush();
        }
        drop(scratch);
        std::process::exit(if had_ice { 4 } else { 1 });
    }

    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;

    /// `-s` reaches GNU ld as a flag; on macOS, whose ld64 ignores it, the
    /// output is run through `strip` instead.
    #[test]
    fn test_strip_by_os() {
        assert_eq!(StripBy::for_os(Os::Linux), StripBy::LinkerFlag);
        assert_eq!(StripBy::for_os(Os::FreeBSD), StripBy::LinkerFlag);
        assert_eq!(StripBy::for_os(Os::MacOS), StripBy::StripTool);
    }

    /// Only a linker input the linker will not see is checked by the driver:
    /// one named when nothing is linked.
    #[test]
    fn test_bypasses_linker() {
        for link_phase in [false, true] {
            assert!(!bypasses_linker(OperandKind::Source, link_phase));
            assert!(!bypasses_linker(OperandKind::Asm, link_phase));
            assert!(!bypasses_linker(OperandKind::Foreign("x"), link_phase));
        }
        assert!(bypasses_linker(OperandKind::LinkerInput, false));
        assert!(!bypasses_linker(OperandKind::LinkerInput, true));
    }

    /// Objects and libraries under their usual names, and everything else
    /// that names no language, are for the linker.
    #[test]
    fn test_lang_by_suffix_linker_input() {
        for path in [
            "foo.o",
            "/path/to/bar.o",
            "libfoo.a",
            "libfoo.so",
            "libfoo.dylib",
            "libz.so.1.3.1",
            "/usr/lib/libssl.so.3",
            "f.weird",
            "extra.ld",
            "exports.map",
            "baz.txt",
            "t.def",
            "noext",
            "dir.d/noext",
        ] {
            assert_eq!(lang_by_suffix(path), Lang::LinkerInput, "{path}");
        }
    }

    #[test]
    fn test_lang_by_suffix_languages() {
        assert_eq!(lang_by_suffix("a.c"), Lang::C);
        assert_eq!(lang_by_suffix("-"), Lang::C);
        assert_eq!(lang_by_suffix("a.i"), Lang::Preprocessed);
        assert_eq!(lang_by_suffix("a.s"), Lang::Asm);
        assert_eq!(lang_by_suffix("a.S"), Lang::AsmCpp);
        assert_eq!(lang_by_suffix("a.sx"), Lang::AsmCpp);
        assert_eq!(lang_by_suffix("a.h"), Lang::Header);
    }

    /// Every suffix gcc gives another front end is refused, naming it.
    #[test]
    fn test_lang_by_suffix_foreign() {
        for (path, why) in [
            ("a.cpp", "c17 does not compile C++"),
            ("a.cc", "c17 does not compile C++"),
            ("a.c++", "c17 does not compile C++"),
            ("a.C", "c17 does not compile C++"),
            ("a.ii", "c17 does not compile C++"),
            ("a.hpp", "c17 does not compile C++"),
            ("a.m", "c17 does not compile Objective-C"),
            ("a.mm", "c17 does not compile Objective-C++"),
            ("a.f90", "c17 does not compile Fortran"),
            ("a.F", "c17 does not compile Fortran"),
            ("a.go", "c17 does not compile Go"),
            ("a.d", "c17 does not compile D"),
            ("a.adb", "c17 does not compile Ada"),
            ("a.mod", "c17 does not compile Modula-2"),
        ] {
            assert_eq!(lang_by_suffix(path), Lang::Foreign(why), "{path}");
        }
    }

    // Tests for is_source_file()

    #[test]
    fn test_is_source_file_c() {
        assert!(is_source_file("foo.c"));
        assert!(is_source_file("/path/to/bar.c"));
    }

    #[test]
    fn test_is_source_file_preprocessed() {
        assert!(is_source_file("foo.i"));
        assert!(is_source_file("/path/to/bar.i"));
    }

    #[test]
    fn test_is_source_file_stdin() {
        assert!(is_source_file("-"));
    }

    #[test]
    fn test_is_source_file_negative() {
        assert!(!is_source_file("foo.o"));
        assert!(!is_source_file("bar.h"));
        assert!(!is_source_file("baz.cpp"));
    }

    // Tests for preprocess_args()

    fn run_preprocess(args: &[&str]) -> Vec<String> {
        let raw_args: Vec<String> = std::iter::once("c17".to_string())
            .chain(args.iter().map(|s| s.to_string()))
            .collect();
        preprocess_args_from(raw_args).expect("preprocess")
    }

    /// The pre-pass's refusal of `args`.
    fn preprocess_err(args: &[&str]) -> String {
        let raw_args: Vec<String> = std::iter::once("c17")
            .chain(args.iter().copied())
            .map(String::from)
            .collect();
        preprocess_args_from(raw_args).expect_err("refused")
    }

    #[test]
    fn test_preprocess_std_is_forwarded_not_dropped() {
        let result = run_preprocess(&["-std=c11", "foo.c"]);
        assert!(result.contains(&"--c17-std".to_string()));
        assert!(result.contains(&"c11".to_string()));
        assert!(!result.iter().any(|a| a.starts_with("-std=")));
        // The operand survives alongside it.
        assert!(result.contains(&"foo.c".to_string()));
    }

    #[test]
    fn test_preprocess_std_keeps_unknown_spelling_for_diagnosis() {
        // The rewriter does not validate; `main` reports the bad spelling so
        // the diagnostic can quote it.
        let result = run_preprocess(&["-std=c42", "foo.c"]);
        assert!(result.contains(&"--c17-std".to_string()));
        assert!(result.contains(&"c42".to_string()));
    }

    #[test]
    fn test_std_request_from_args() {
        let parse = |argv: &[&str]| {
            let argv = run_preprocess(argv);
            Args::parse_from(argv)
        };

        // No -std= at all is not a request; the language is C17 either way.
        assert_eq!(parse(&["foo.c"]).std_request(), Ok(None));
        assert_eq!(
            parse(&["-std=c17", "foo.c"]).std_request(),
            Ok(Some(StdRequest::Compiled))
        );
        // A C99 program is a C17 program.
        assert_eq!(
            parse(&["-std=c99", "foo.c"]).std_request(),
            Ok(Some(StdRequest::Compiled))
        );
        // Recognized but not C17's: accepted, and reported as not honoured.
        assert_eq!(
            parse(&["-std=c90", "foo.c"]).std_request(),
            Ok(Some(StdRequest::Ignored))
        );
        // A typo is still an error, not a silently ignored value.
        assert_eq!(parse(&["-std=c42", "foo.c"]).std_request(), Err("c42"));
        // So is a revision after C17, which c17 cannot compile.
        assert_eq!(parse(&["-std=c23", "foo.c"]).std_request(), Err("c23"));
    }

    #[test]
    fn test_preprocess_plain_char_spellings() {
        for (flag, want) in [
            ("-funsigned-char", "unsigned"),
            ("-fno-signed-char", "unsigned"),
            ("-fsigned-char", "signed"),
            ("-fno-unsigned-char", "signed"),
        ] {
            let result = run_preprocess(&[flag, "foo.c"]);
            assert!(
                result.contains(&format!("--c17-plain-char={want}")),
                "{flag}: {result:?}"
            );
            assert!(!result.contains(&flag.to_string()), "{flag}");
        }
    }

    #[test]
    fn test_plain_char_last_flag_wins() {
        use target::CharSignedness::{Signed, Unsigned};
        let parse = |argv: &[&str]| Args::parse_from(run_preprocess(argv)).plain_char;
        assert_eq!(parse(&["foo.c"]), None);
        assert_eq!(parse(&["-funsigned-char", "foo.c"]), Some(Unsigned));
        assert_eq!(parse(&["-fno-unsigned-char", "foo.c"]), Some(Signed));
        assert_eq!(
            parse(&["-fsigned-char", "-funsigned-char", "foo.c"]),
            Some(Unsigned)
        );
        assert_eq!(
            parse(&["-funsigned-char", "-fsigned-char", "foo.c"]),
            Some(Signed)
        );
        assert_eq!(
            parse(&["-funsigned-char", "foo.c", "-fno-unsigned-char"]),
            Some(Signed)
        );
        assert_eq!(
            parse(&["-fsigned-char", "-fno-signed-char", "foo.c"]),
            Some(Unsigned)
        );
    }

    /// `-fcf-protection[=level]` and `-fno-cf-protection` are one option,
    /// the last occurrence winning. No flag is `none`, the bare flag is
    /// `full`, and `check` asks for no protection, as in gcc.
    #[test]
    fn test_cf_protection_last_flag_wins() {
        use target::CfProtection;
        let parse = |argv: &[&str]| {
            let result = run_preprocess(argv);
            assert!(
                !result
                    .iter()
                    .any(|a| a.starts_with("-fcf") || a.starts_with("-fno-cf")),
                "{result:?}"
            );
            Args::parse_from(result).cf_protection.unwrap_or_default()
        };
        let none = CfProtection::default();
        let full = CfProtection {
            branch: true,
            ret: true,
            check: false,
        };
        let branch = CfProtection {
            branch: true,
            ..none
        };
        let ret = CfProtection { ret: true, ..none };
        let check = CfProtection {
            check: true,
            ..none
        };
        assert_eq!(parse(&["foo.c"]), none);
        assert_eq!(parse(&["-fcf-protection", "foo.c"]), full);
        assert_eq!(parse(&["-fcf-protection=full", "foo.c"]), full);
        assert_eq!(parse(&["-fcf-protection=branch", "foo.c"]), branch);
        assert_eq!(parse(&["-fcf-protection=return", "foo.c"]), ret);
        assert_eq!(parse(&["-fcf-protection=none", "foo.c"]), none);
        assert_eq!(parse(&["-fcf-protection=check", "foo.c"]), check);
        assert!(!check.protects());
        assert_eq!(
            parse(&["-fcf-protection=full", "-fcf-protection=check", "foo.c"]),
            check
        );
        for c in [none, full, branch, ret, check] {
            assert_eq!(CfProtection::from_level(c.level()), Some(c));
        }
        assert_eq!(parse(&["-fno-cf-protection", "foo.c"]), none);
        assert_eq!(
            parse(&["-fcf-protection", "-fno-cf-protection", "foo.c"]),
            none
        );
        assert_eq!(
            parse(&["-fno-cf-protection", "foo.c", "-fcf-protection=return"]),
            ret
        );
        assert_eq!(
            parse(&["-fcf-protection=branch", "-fcf-protection=none", "foo.c"]),
            none
        );
        assert_eq!(
            parse(&["-fcf-protection=none", "-fcf-protection=branch", "foo.c"]),
            branch
        );
        assert_eq!(CfProtection::from_level("bogus"), None);
        assert_eq!(CfProtection::from_level(""), None);
        assert_eq!(CfProtection::from_level("Full"), None);
    }

    #[test]
    fn test_prefix_maps_keep_command_line_order() {
        // The three spellings share one list, so a later `-fdebug-prefix-map`
        // overrides an earlier `-ffile-prefix-map` for debug info only.
        let args = Args::parse_from(run_preprocess(&[
            "-ffile-prefix-map=/b=.",
            "foo.c",
            "-fdebug-prefix-map=/b=/D",
            "-fmacro-prefix-map=/a=b=/M",
        ]));
        let maps = args.prefix_maps();
        assert_eq!(maps.debug.apply("/b/t.c"), "/D/t.c");
        assert_eq!(maps.macros.apply("/b/t.c"), "./t.c");
        assert_eq!(maps.macros.apply("/a=b/t.c"), "/M/t.c");
        assert_eq!(maps.debug.apply("/a=b/t.c"), "/a=b/t.c");
        assert_eq!(args.files, ["foo.c"]);
    }

    fn assembler(os: Os, debug: bool, map: &[(&str, &str)]) -> (String, Vec<String>) {
        assembler_with(os, debug, map, &[])
    }

    fn assembler_with(
        os: Os,
        debug: bool,
        map: &[(&str, &str)],
        options: &[String],
    ) -> (String, Vec<String>) {
        let mut debug_map = PrefixMap::default();
        for (old, new) in map {
            debug_map.push(old, new);
        }
        let settings = AsmSettings {
            debug,
            debug_map,
            options,
            prefixes: &[],
            sse2avx: false,
        };
        let cmd = AssemblerCommand::new(os, &settings, "t.s", "t.o");
        (cmd.program, cmd.args)
    }

    /// `-Wa,` words go to `as` ahead of its operands, and through the
    /// driver each goes whole with `-Xassembler`.
    #[test]
    fn test_assembler_options_are_passed_on() {
        let opts = ["--defsym".to_string(), "A=1,2".to_string()];
        let (program, args) = assembler_with(Os::Linux, false, &[], &opts);
        assert_eq!(program, "as");
        assert_eq!(args, ["--defsym", "A=1,2", "-o", "t.o", "t.s"]);
        let (_, args) = assembler_with(Os::MacOS, false, &[("/b", ".")], &opts);
        assert!(args.ends_with(&[
            "-Xassembler".to_string(),
            "--defsym".to_string(),
            "-Xassembler".to_string(),
            "A=1,2".to_string()
        ]));
    }

    /// `-Wa,` is split at its commas, empty words dropped; `-Xassembler`
    /// is not split. `-Wp,` becomes the driver's own options.
    #[test]
    fn test_preprocess_wa_and_wp() {
        let r = run_preprocess(&[
            "-Wa,--noexecstack,,--defsym,X=1",
            "-Xassembler",
            "a,b",
            "f.c",
        ]);
        assert_eq!(
            r[1..],
            [
                "--c17-asm-option=--noexecstack",
                "--c17-asm-option=--defsym",
                "--c17-asm-option=X=1",
                "--c17-asm-option=a,b",
                "f.c"
            ]
        );
        let r = run_preprocess(&["-Wp,-MMD,.f.d,-DA=1,-U,B", "f.c"]);
        assert_eq!(
            r[1..],
            ["--MMD", "--MF", ".f.d", "-D", "A=1", "-U", "B", "f.c"]
        );
        assert!(preprocess_err(&["-Wp,-dD", "f.c"]).contains("'-dD'"));
        assert!(preprocess_err(&["-Wp,-MD", "f.c"]).contains("missing argument"));
    }

    /// `-B` is POSIX's binding for `dynamic` and `static`, gcc's prefix for
    /// anything else, in both spellings.
    #[test]
    fn test_preprocess_b_binding_or_prefix() {
        for (argv, want) in [
            (&["-Bstatic"][..], &["-B", "static"][..]),
            (&["-B", "dynamic"], &["-B", "dynamic"]),
            (&["-B/x/"], &["--c17-prefix=/x/"]),
            (&["-B", "/x"], &["--c17-prefix=/x"]),
            (&["-B", "-Wall"], &["--c17-prefix=-Wall"]),
        ] {
            let mut full = argv.to_vec();
            full.push("f.c");
            let mut want = want.to_vec();
            want.push("f.c");
            assert_eq!(run_preprocess(&full)[1..], want, "{argv:?}");
        }
    }

    #[test]
    fn test_darwin_prefix_map_assembles_with_the_driver() {
        // Apple's integrated assembler records its own cwd in the line table
        // unless the driver forwards the map to it, in command-line order.
        let (program, args) = assembler(Os::MacOS, true, &[("/b", "."), ("/b/x", "/X")]);
        assert_eq!(program, "cc");
        assert_eq!(
            args,
            [
                "-c",
                "-x",
                "assembler",
                "t.s",
                "-o",
                "t.o",
                "-g",
                "-fdebug-prefix-map=/b=.",
                "-fdebug-prefix-map=/b/x=/X",
            ]
        );
        let (program, args) = assembler(Os::MacOS, false, &[("/b", ".")]);
        assert_eq!(program, "cc");
        assert_eq!(
            args,
            [
                "-c",
                "-x",
                "assembler",
                "t.s",
                "-o",
                "t.o",
                "-fdebug-prefix-map=/b=."
            ]
        );
    }

    #[test]
    fn test_assembler_is_plain_as_otherwise() {
        // Darwin without a map, and GNU as with one, are unchanged.
        for (os, map) in [
            (Os::MacOS, &[][..]),
            (Os::Linux, &[("/b", ".")][..]),
            (Os::FreeBSD, &[("/b", ".")][..]),
        ] {
            assert_eq!(
                assembler(os, true, map),
                (
                    "as".to_string(),
                    vec!["-g".into(), "-o".into(), "t.o".into(), "t.s".into()]
                ),
                "{os:?}"
            );
            assert_eq!(
                assembler(os, false, map),
                (
                    "as".to_string(),
                    vec!["-o".into(), "t.o".into(), "t.s".into()]
                ),
                "{os:?}"
            );
        }
    }

    #[test]
    fn test_preprocess_fpic_uppercase() {
        let result = run_preprocess(&["-fPIC", "foo.c"]);
        assert!(result.contains(&"--c17-pic=-fPIC".to_string()));
        assert!(!result.contains(&"-fPIC".to_string()));
    }

    #[test]
    fn test_preprocess_fpic_lowercase() {
        let result = run_preprocess(&["-fpic", "foo.c"]);
        assert!(result.contains(&"--c17-pic=-fpic".to_string()));
        assert!(!result.contains(&"-fpic".to_string()));
    }

    #[test]
    fn test_preprocess_shared() {
        let result = run_preprocess(&["-shared", "foo.c"]);
        assert!(result.contains(&"--shared".to_string()));
    }

    #[test]
    fn test_preprocess_library_path() {
        let result = run_preprocess(&["-L/usr/local/lib", "foo.c"]);
        assert!(result.contains(&"-L".to_string()));
        assert!(result.contains(&"/usr/local/lib".to_string()));
    }

    #[test]
    fn test_preprocess_library() {
        let result = run_preprocess(&["-lz", "foo.c"]);
        assert!(result.contains(&"-l".to_string()));
        assert!(result.contains(&"z".to_string()));
    }

    #[test]
    fn test_preprocess_warning() {
        let result = run_preprocess(&["-Wall", "foo.c"]);
        assert!(result.contains(&"-W".to_string()));
        assert!(result.contains(&"all".to_string()));
    }

    #[test]
    fn test_preprocess_combined() {
        let result = run_preprocess(&["-fPIC", "-shared", "-lz", "-L.", "foo.c"]);
        assert!(result.contains(&"--c17-pic=-fPIC".to_string()));
        assert!(result.contains(&"--shared".to_string()));
        assert!(result.contains(&"-l".to_string()));
        assert!(result.contains(&"z".to_string()));
        assert!(result.contains(&"-L".to_string()));
        assert!(result.contains(&".".to_string()));
    }

    // Tests for silently-ignored flags

    #[test]
    fn test_preprocess_fvisibility_is_kept() {
        let result = run_preprocess(&["-fvisibility=hidden", "foo.c"]);
        assert!(result.contains(&"--c17-visibility=hidden".to_string()));
        assert!(!result.contains(&"-fvisibility=hidden".to_string()));
        assert!(result.contains(&"foo.c".to_string()));
    }

    /// An option whose effect c17 does not provide reaches the driver as a
    /// request to warn, the last of its family winning and a later `-fno-`
    /// withdrawing it.
    #[test]
    fn test_preprocess_unsupported_f_flags_are_kept_for_the_warning() {
        for flag in &["-fharden-compares", "-ftrapv"] {
            let result = run_preprocess(&[flag, "foo.c"]);
            assert!(
                result.contains(&format!("--c17-unsupported={flag}")),
                "{flag}: {result:?}"
            );
            assert!(result.contains(&"foo.c".to_string()));
        }
        let unsupported = |args: &[&str]| -> Vec<String> {
            run_preprocess(args)
                .into_iter()
                .filter(|a| a.starts_with("--c17-unsupported="))
                .collect()
        };
        assert_eq!(
            unsupported(&["-fpack-struct=2", "-fpack-struct=4"]),
            ["--c17-unsupported=-fpack-struct=4"]
        );
        assert!(unsupported(&["-ftrapv", "-fno-trapv"]).is_empty());
        assert_eq!(
            unsupported(&["-fno-trapv", "-ftrapv"]),
            ["--c17-unsupported=-ftrapv"]
        );
    }

    /// The stack protector's options become one, the last named winning,
    /// with gcc's macro for the level, and `-fno-stack-protector` leaves
    /// neither a level nor a macro.
    #[test]
    fn test_preprocess_stack_protector_last_wins() {
        let ssp = |args: &[&str]| -> Vec<String> {
            run_preprocess(args)
                .into_iter()
                .filter(|a| a.starts_with("--c17-stack-protector=") || a.starts_with("__SSP"))
                .collect()
        };
        assert_eq!(
            ssp(&["-fstack-protector", "-fstack-protector-strong", "foo.c"]),
            [
                "--c17-stack-protector=stack-protector-strong",
                "__SSP_STRONG__=3"
            ]
        );
        assert_eq!(
            ssp(&["-fstack-protector-all", "-fno-stack-protector", "foo.c"]),
            ["--c17-stack-protector=no-stack-protector"]
        );
        assert_eq!(
            ssp(&[
                "-fno-stack-protector",
                "-fstack-protector-explicit",
                "foo.c"
            ]),
            [
                "--c17-stack-protector=stack-protector-explicit",
                "__SSP_EXPLICIT__=4"
            ]
        );
        assert!(ssp(&["foo.c"]).is_empty());
        let args = Args::parse_from(run_preprocess(&["-fstack-protector-all", "foo.c"]));
        assert_eq!(args.stack_protector, Some(target::StackProtector::All));
    }

    /// What c17's output already is is taken in silence, and leaves nothing
    /// behind.
    #[test]
    fn test_preprocess_accepted_f_flags_leave_nothing() {
        for flag in &[
            "-fno-reorder-blocks-and-partition",
            "-feliminate-dwarf2-dups",
            "-fdiagnostics-color=always",
            "-flto=auto",
            "-ffat-lto-objects",
        ] {
            let result = run_preprocess(&[flag, "foo.c"]);
            assert_eq!(result, ["c17", "foo.c"], "{flag}");
        }
    }

    /// Every option the table says the driver implements is parsed before
    /// the table is consulted: a debug build asserts it.
    #[test]
    fn test_preprocess_implemented_f_flags_are_parsed() {
        for flag in &[
            "-fPIC",
            "-fno-pie",
            "-fcf-protection",
            "-fcf-protection=branch",
            "-fno-cf-protection",
            "-ffile-prefix-map=/a=/b",
            "-fdebug-prefix-map=/a=/b",
            "-fmacro-prefix-map=/a=/b",
            "-fgnu89-inline",
            "-fno-gnu89-inline",
            "-fhosted",
            "-finline",
            "-fno-inline",
            "-fmath-errno",
            "-fno-math-errno",
            "-fno-builtin",
            "-fno-builtin-memcpy",
            "-fpermissive",
            "-fsignaling-nans",
            "-fno-signaling-nans",
            "-fsigned-char",
            "-fno-unsigned-char",
            "-fstack-clash-protection",
            "-fno-stack-clash-protection",
            "-fstack-check",
            "-fstack-check=specific",
            "-fstack-check=generic",
            "-fstack-check=no",
            "-fno-stack-check",
            "-fstack-usage",
            "-fno-stack-usage",
            "-ftls-model=initial-exec",
            "-ftrapping-math",
            "-fno-trapping-math",
            "-fuse-ld=lld",
            "-fverbose-asm",
            "-fsyntax-only",
            "-fvisibility=hidden",
        ] {
            assert_eq!(
                posixutils_cc::f_options::classify(&flag[2..]),
                posixutils_cc::f_options::Verdict::Known(Effect::Implemented),
                "{flag}"
            );
            run_preprocess(&[flag, "foo.c"]);
        }
        let result = run_preprocess(&["-fuse-ld=lld", "foo.c"]);
        assert!(result.contains(&"--c17-linker-flag=-fuse-ld=lld".to_string()));
        assert!(run_preprocess(&["-fstack-clash-protection"]).contains(&"--c17-stack-clash".into()));
        assert!(
            !run_preprocess(&["-fstack-clash-protection", "-fno-stack-clash-protection"])
                .contains(&"--c17-stack-clash".into())
        );
        // `-fstack-check` is its alias, withdrawn by its own `-fno-`.
        assert!(run_preprocess(&["-fstack-check"]).contains(&"--c17-stack-clash".into()));
        assert!(!run_preprocess(&["-fstack-check", "-fstack-check=no"])
            .contains(&"--c17-stack-clash".into()));
        assert!(
            run_preprocess(&["-fstack-check", "-fno-stack-clash-protection"])
                .contains(&"--c17-stack-clash".into())
        );
    }

    #[test]
    fn test_preprocess_m_flags_are_kept_for_the_target_check() {
        let result = run_preprocess(&["-msse2", "foo.c"]);
        assert!(result.contains(&"--c17-mflag=-msse2".to_string()));
        assert!(result.contains(&"foo.c".to_string()));
    }

    #[test]
    fn test_preprocess_x_applies_to_later_operands() {
        let result = run_preprocess(&[
            "a.h",
            "-x",
            "c",
            "b.h",
            "-xassembler-with-cpp",
            "c.asm",
            "-x",
            "none",
            "d.c",
        ]);
        assert!(!result.iter().any(|a| a.ends_with(":a.h")));
        assert!(result.contains(&"--c17-x=c:b.h".to_string()));
        assert!(result.contains(&"--c17-x=assembler-with-cpp:c.asm".to_string()));
        assert!(!result.iter().any(|a| a.ends_with(":d.c")));
        for operand in ["a.h", "b.h", "c.asm", "d.c"] {
            assert!(result.contains(&operand.to_string()), "{operand}");
        }
    }

    #[test]
    fn test_preprocess_debug_levels_last_wins() {
        for (flags, want) in [
            (&["-g3"][..], true),
            (&["-ggdb"][..], true),
            (&["-gdwarf-4"][..], true),
            (&["-g1", "-g0"][..], false),
            (&["-g0", "-g2"][..], true),
            (&["-gsplit-dwarf"][..], false),
        ] {
            let mut argv = flags.to_vec();
            argv.push("foo.c");
            let result = run_preprocess(&argv);
            assert_eq!(result.contains(&"-g".to_string()), want, "{flags:?}");
            assert!(
                !result.iter().any(|a| a.starts_with("-g") && a != "-g"),
                "{flags:?}"
            );
        }
    }

    #[test]
    fn test_preprocess_ansi_and_pedantic() {
        let result = run_preprocess(&["-ansi", "-pedantic-errors", "-pedantic", "foo.c"]);
        assert!(result
            .windows(2)
            .any(|w| w[0] == "--c17-std" && w[1] == "c90"));
        assert!(result
            .windows(2)
            .any(|w| w[0] == "-W" && w[1] == "pedantic-errors"));
        assert!(result
            .windows(2)
            .any(|w| w[0] == "-W" && w[1] == "pedantic"));
        assert!(!result.iter().any(|a| a.starts_with("-pedantic")));
    }

    #[test]
    fn test_preprocess_pipe_ignored() {
        let result = run_preprocess(&["-pipe", "foo.c"]);
        assert!(!result.contains(&"-pipe".to_string()));
        assert!(result.contains(&"foo.c".to_string()));
    }

    /// The `-fpic` family is one option, the last member winning: every
    /// `-fno-` spelling is position-dependent code, PIE included, and the link
    /// options `-pie`, `-no-pie` and `-static-pie` are not members.
    #[test]
    fn test_pic_family_last_one_wins() {
        use target::{PicLevel, PositionIndependence as P};
        let linux = Target::new(target::Arch::X86_64, Os::Linux);
        let position = |argv: &[&str]| {
            let args = Args::parse_from(run_preprocess(argv));
            position_independence(&args, &linux)
        };
        assert_eq!(position(&["foo.c"]), P::Pie(PicLevel::Large));
        assert_eq!(position(&["-fpic", "foo.c"]), P::Pic(PicLevel::Small));
        assert_eq!(position(&["-fPIE", "foo.c"]), P::Pie(PicLevel::Large));
        for flag in ["-fno-pic", "-fno-PIC", "-fno-pie", "-fno-PIE"] {
            assert_eq!(position(&[flag, "foo.c"]), P::Absolute, "{flag}");
        }
        assert_eq!(position(&["-fPIC", "-fno-pie", "foo.c"]), P::Absolute);
        assert_eq!(
            position(&["-fno-pic", "-fpie", "foo.c"]),
            P::Pie(PicLevel::Small)
        );
        assert_eq!(
            position(&["-fpie", "-fPIC", "foo.c"]),
            P::Pic(PicLevel::Large)
        );
        for link in ["-pie", "-no-pie", "-static-pie", "-shared"] {
            assert_eq!(
                position(&[link, "foo.c"]),
                P::Pie(PicLevel::Large),
                "{link}"
            );
        }
        let mac = Target::new(target::Arch::Aarch64, Os::MacOS);
        let args = Args::parse_from(run_preprocess(&["foo.c"]));
        assert_eq!(position_independence(&args, &mac), P::Absolute);
    }

    #[test]
    fn test_preprocess_pic_family_keeps_its_spelling() {
        for flag in ["-fpic", "-fPIC", "-fpie", "-fPIE", "-fno-pic", "-fno-PIE"] {
            let result = run_preprocess(&[flag, "foo.c"]);
            assert!(result.contains(&format!("--c17-pic={flag}")), "{result:?}");
            assert!(!result.contains(&flag.to_string()), "{result:?}");
        }
    }

    #[test]
    fn test_preprocess_pie_is_a_linker_flag() {
        for flag in ["-pie", "-no-pie", "-static-pie"] {
            let result = run_preprocess(&[flag, "foo.c"]);
            assert!(result.contains(&format!("--c17-linker-flag={flag}")));
            assert!(!result.iter().any(|a| a.starts_with("--c17-pic")), "{flag}");
        }
    }

    #[test]
    fn test_preprocess_static_is_a_linker_flag() {
        // Not the short cluster `-s -t -a -t -i -c`.
        let result = run_preprocess(&["-static", "foo.c"]);
        assert!(result.contains(&"--c17-linker-flag=-static".to_string()));
        assert!(!result.contains(&"-static".to_string()));
    }

    /// A static link leads with `-no-pie` whatever PIE request came with it;
    /// only `-static-pie` makes a static PIE. Otherwise the last of `-pie`
    /// and `-no-pie` decides, and without either, position-dependent code is
    /// linked into a position-dependent executable.
    #[test]
    fn test_link_mode_flag() {
        let linux = Target::new(target::Arch::X86_64, Os::Linux);
        let mode = |argv: &[&str]| {
            let args = Args::parse_from(run_preprocess(argv));
            link_mode_flag(&args, &linux)
        };
        assert_eq!(mode(&["foo.c"]), Some("-pie"));
        assert_eq!(mode(&["-no-pie", "foo.c"]), Some("-no-pie"));
        assert_eq!(mode(&["-no-pie", "-pie", "foo.c"]), Some("-pie"));
        assert_eq!(mode(&["-pie", "-no-pie", "foo.c"]), Some("-no-pie"));
        assert_eq!(mode(&["-fno-pic", "foo.c"]), Some("-no-pie"));
        assert_eq!(mode(&["-fno-pic", "-pie", "foo.c"]), Some("-pie"));
        assert_eq!(mode(&["-fPIC", "foo.c"]), Some("-pie"));
        assert_eq!(mode(&["-fPIE", "-no-pie", "foo.c"]), Some("-no-pie"));
        assert_eq!(mode(&["-static", "foo.c"]), Some("-no-pie"));
        assert_eq!(mode(&["-pie", "-static", "foo.c"]), Some("-no-pie"));
        assert_eq!(mode(&["-static", "-fPIE", "foo.c"]), Some("-no-pie"));
        assert_eq!(mode(&["-static-pie", "foo.c"]), Some("-static-pie"));
        assert_eq!(mode(&["-shared", "-static", "foo.c"]), Some("-shared"));
    }

    /// A Mach-O executable on arm64 is always position independent, and
    /// Apple's driver ignores `-pie`/`-no-pie` with "argument unused during
    /// compilation": no executable link mode is passed there, whatever was
    /// asked. A shared library still says so.
    #[test]
    fn test_link_mode_flag_macos() {
        let macos = Target::new(target::Arch::Aarch64, Os::MacOS);
        let mode = |argv: &[&str]| {
            let args = Args::parse_from(run_preprocess(argv));
            link_mode_flag(&args, &macos)
        };
        for argv in [
            &["foo.c"][..],
            &["-fno-pic", "foo.c"],
            &["-no-pie", "foo.c"],
            &["-pie", "foo.c"],
            &["-fPIC", "foo.c"],
            &["-static", "foo.c"],
            &["-static-pie", "foo.c"],
        ] {
            assert_eq!(mode(argv), None, "{argv:?}");
        }
        assert_eq!(mode(&["-shared", "foo.c"]), Some("-shared"));
    }

    // Tests for linker passthrough flags

    #[test]
    fn test_preprocess_wl_flags() {
        // Kept whole: the host driver splits the commas, and the pieces of
        // `-z,now` only mean something together.
        let result = run_preprocess(&["-Wl,-z,now", "foo.c"]);
        assert!(result.contains(&"--c17-linker-flag=-Wl,-z,now".to_string()));
        assert!(!result.contains(&"-Wl,-z,now".to_string()));
    }

    #[test]
    fn test_preprocess_xlinker() {
        let result = run_preprocess(&["-Xlinker", "--hash-style=gnu", "foo.c"]);
        let at = result
            .iter()
            .position(|a| a == "--c17-linker-flag=-Xlinker")
            .expect("-Xlinker kept");
        assert_eq!(result[at + 1], "--c17-linker-flag=--hash-style=gnu");
        assert!(!result.contains(&"-Xlinker".to_string()));
    }

    /// `-z keyword` and `-zkeyword`, gcc's linker option, go to the link.
    #[test]
    fn test_preprocess_z() {
        let result = run_preprocess(&["-z", "noexecstack", "-zrelro", "foo.c"]);
        let at = result
            .iter()
            .position(|a| a == "--c17-linker-flag=-z")
            .expect("-z kept");
        assert_eq!(result[at + 1], "--c17-linker-flag=noexecstack");
        assert!(result.contains(&"--c17-linker-flag=-zrelro".to_string()));
        assert!(!result.iter().any(|a| a == "-z" || a == "noexecstack"));
    }

    #[test]
    fn test_preprocess_pthread() {
        let result = run_preprocess(&["-pthread", "foo.c"]);
        assert!(result.contains(&"--c17-linker-flag=-pthread".to_string()));
        // Should also define _REENTRANT
        assert!(result.contains(&"-D".to_string()));
        assert!(result.contains(&"_REENTRANT".to_string()));
    }

    /// `-fsignaling-nans` defines gcc's `__SUPPORT_SNAN__`, the last of it
    /// and `-fno-signaling-nans` wins, and neither is passed on.
    #[test]
    fn test_preprocess_signaling_nans() {
        let defines = |args: &[&str]| {
            let result = run_preprocess(args);
            assert!(!result.iter().any(|a| a.contains("signaling-nans")));
            result.contains(&"__SUPPORT_SNAN__".to_string())
        };
        assert!(defines(&["-fsignaling-nans", "foo.c"]));
        assert!(!defines(&["foo.c"]));
        assert!(!defines(&[
            "-fsignaling-nans",
            "-fno-signaling-nans",
            "foo.c"
        ]));
        assert!(defines(&[
            "-fno-signaling-nans",
            "-fsignaling-nans",
            "foo.c"
        ]));
        // Ahead of `--`, after which everything is an operand.
        let result = run_preprocess(&["-fsignaling-nans", "--", "foo.c"]);
        let snan = result.iter().position(|a| a == "__SUPPORT_SNAN__");
        let dashes = result.iter().position(|a| a == "--");
        assert!(snan < dashes, "{result:?}");
    }

    #[test]
    fn test_preprocess_rdynamic() {
        let result = run_preprocess(&["-rdynamic", "foo.c"]);
        assert!(result.contains(&"--c17-linker-flag=-rdynamic".to_string()));
    }

    #[test]
    fn test_preprocess_last_o_flag_wins() {
        // GCC convention: last -O flag wins
        let result = run_preprocess(&["-O3", "-Wall", "-O0"]);
        assert!(result.contains(&"-O0".to_string()));
        assert!(!result.contains(&"-O3".to_string()));

        let result = run_preprocess(&["-O0", "-O2"]);
        assert!(result.contains(&"-O2".to_string()));
        assert!(!result.contains(&"-O0".to_string()));

        // Standalone -O followed by -O2
        let result = run_preprocess(&["-O", "1", "-O2"]);
        assert!(result.contains(&"-O2".to_string()));
        assert!(!result.contains(&"-O1".to_string()));
    }

    #[test]
    fn test_preprocess_cpython_flags_combined() {
        // Simulate a typical CPython configure compiler probe
        let result = run_preprocess(&[
            "-fvisibility=hidden",
            "-fno-semantic-interposition",
            "-fstack-protector-strong",
            "-fno-plt",
            "-pipe",
            "-pthread",
            "-Wl,-z,now",
            "-rdynamic",
            "foo.c",
        ]);
        // Only foo.c and the passthrough flags should remain
        assert!(result.contains(&"foo.c".to_string()));
        // Silently-ignored flags should NOT appear
        assert!(!result.contains(&"-fvisibility=hidden".to_string()));
        assert!(!result.contains(&"-fno-semantic-interposition".to_string()));
        assert!(!result.contains(&"-fno-plt".to_string()));
        assert!(result.contains(&"--c17-stack-protector=stack-protector-strong".to_string()));
        assert!(!result.iter().any(|a| a.starts_with("--c17-unsupported=")));
        assert!(!result.contains(&"-pipe".to_string()));
        // Linker flags should be passed through
        assert!(result.iter().any(|a| a.starts_with("--c17-linker-flag=")));
    }

    /// Every option that takes a value takes the next word as it, even one
    /// that begins with `-` (XBD 12.2, Guidelines 6 and 7), in each spelling
    /// gcc gives it. `-Wall` would be rewritten if the rewriting reached it.
    #[test]
    fn option_argument_may_begin_with_a_hyphen() {
        let v = "-Wall";
        let parse = |opt: &str| {
            let args = try_parse(&run_preprocess(&[opt, v, "foo.c"]))
                .unwrap_or_else(|e| panic!("{opt} {v}: {e}"));
            assert_eq!(args.files, ["foo.c"], "{opt}");
            assert!(args.warnings.is_empty(), "{opt}");
            args
        };
        let one = |o: Option<String>| o.into_iter().collect::<Vec<_>>();
        type Field = fn(Args) -> Vec<String>;
        let cases: &[(&str, Field)] = &[
            ("-I", |a| a.include_paths),
            ("-D", |a| a.defines),
            ("-U", |a| a.undefines),
            ("-L", |a| a.lib_paths),
            ("-l", |a| a.libraries),
            ("-R", |a| a.run_paths),
            ("-iquote", |a| a.iquote_paths),
            ("-isystem", |a| a.isystem_paths),
            ("-idirafter", |a| a.idirafter_paths),
            ("-include", |a| a.pre_includes),
            ("-imacros", |a| a.imacros),
            ("-MT", |a| a.deps_target),
            ("--dump-ir-func", |a| a.dump_ir_func.into_iter().collect()),
        ];
        for (opt, field) in cases {
            assert_eq!(field(parse(opt)), [v], "{opt}");
        }
        assert_eq!(one(parse("-o").output), [v]);
        assert_eq!(one(parse("-MF").deps_file), [v]);
        assert_eq!(one(parse("-aux-info").aux_info), [v]);
        assert_eq!(one(parse("--sysroot").sysroot), [v]);
        assert_eq!(one(parse("--target").target), [v]);
        // Joined spellings are untouched.
        let args = try_parse(&run_preprocess(&["-I-I/common", "-L-Lx", "foo.c"])).unwrap();
        assert_eq!(args.include_paths, ["-I/common"]);
        assert_eq!(args.lib_paths, ["-Lx"]);
    }

    /// Each include option gcc takes joined reaches the field its separate
    /// spelling fills, and the operand keeps whatever it starts with.
    #[test]
    fn include_options_take_their_operand_joined() {
        let args = try_parse(&run_preprocess(&[
            "-idirafter/a",
            "-imacrosm.h",
            "-include-x.h",
            "-iquote.",
            "-isystem/s",
            "foo.c",
        ]))
        .unwrap();
        assert_eq!(args.idirafter_paths, ["/a"]);
        assert_eq!(args.imacros, ["m.h"]);
        assert_eq!(args.pre_includes, ["-x.h"]);
        assert_eq!(args.iquote_paths, ["."]);
        assert_eq!(args.isystem_paths, ["/s"]);
        assert_eq!(args.files, ["foo.c"]);
    }

    /// An option with nothing after it is still missing its argument, in
    /// gcc's words, naming the option as the user wrote it -- not as the
    /// internal spelling clap is handed (`--MF`) -- and before anything the
    /// pre-pass appends to the line could be taken as its argument.
    #[test]
    fn option_at_the_end_is_missing_its_argument() {
        let opts = [
            "-I",
            "-D",
            "-U",
            "-o",
            "-l",
            "-L",
            "-MF",
            "-MT",
            "-include",
            "-imacros",
            "--print-prog-name",
            "--print-file-name",
            "-iquote",
            "-isystem",
            "-idirafter",
            "-aux-info",
            "--sysroot",
            "-Xlinker",
            "-x",
            "--param",
        ];
        for opt in opts {
            for before in [&[][..], &["-g", "-fsignaling-nans"]] {
                let mut args = before.to_vec();
                args.extend(["foo.c", opt]);
                assert_eq!(
                    preprocess_err(&args),
                    format!("error: missing argument to '{opt}'"),
                    "{args:?}"
                );
            }
        }
        // As an argument itself, an option is not missing one.
        let args = try_parse(&run_preprocess(&["-c", "foo.c", "-o", "-MF"])).unwrap();
        assert_eq!(args.output.as_deref(), Some("-MF"));
    }

    /// Every one-dash gcc spelling clap is given as a long option is one
    /// clap declares.
    #[test]
    fn one_dash_long_options_are_declared() {
        let command = Args::command();
        for opt in GCC_ONE_DASH_LONG {
            let long = opt.strip_prefix('-').unwrap();
            assert!(
                command.get_arguments().any(|a| a.get_long() == Some(long)),
                "{opt}"
            );
        }
    }

    /// Bare `-W` is gcc's `-Wextra`, and takes no word after it.
    #[test]
    fn bare_w_is_wextra_and_takes_no_argument() {
        let args = try_parse(&run_preprocess(&["-W", "-c", "foo.c"])).unwrap();
        assert_eq!(args.warnings, ["extra"]);
        assert!(args.compile_only);
        let args = try_parse(&run_preprocess(&["foo.c", "-W"])).unwrap();
        assert_eq!(args.warnings, ["extra"]);
    }

    /// The link-order rescan knows the same options as the parser: a value is
    /// never an operand, and one that looks like an option is still a value.
    #[test]
    fn link_rescan_reads_values_as_the_parser_does() {
        use linkargs::LinkArg;
        let scan = |argv: &[&str]| linkargs::scan(run_preprocess(argv), takes_separate_value);
        assert_eq!(
            scan(&["-std=c17", "-iquote", "inc", "a.c", "-l", "m"]),
            [LinkArg::Operand("a.c".into()), LinkArg::Library("m".into())]
        );
        assert_eq!(
            scan(&["-L", "-Lx", "a.c", "-l", "-lfoo", "-I", "-I/common"]),
            [
                LinkArg::LibPath("-Lx".into()),
                LinkArg::Operand("a.c".into()),
                LinkArg::Library("-lfoo".into()),
            ]
        );
    }

    #[test]
    fn coverage_mq_mg_joined_mf_mt_and_dump_ir_parsing() {
        // -coverage and --coverage are unsupported flags, never `-c -o verage`.
        let args = try_parse(&run_preprocess(&["-coverage", "cov.c"])).unwrap();
        assert!(!args.compile_only);
        assert!(args.output.is_none());
        assert_eq!(args.unsupported_options, ["-coverage"]);

        let args = try_parse(&run_preprocess(&["--coverage", "cov.c"])).unwrap();
        assert_eq!(args.unsupported_options, ["--coverage"]);

        // Joined -MFfile, -MTname, and -MQ (escaped for make).
        let args = try_parse(&run_preprocess(&[
            "-MD",
            "-MFfoo.d",
            "-MTraw$t.o",
            "-MQ",
            "sp ace$#.o",
            "-MQjoin$x.o",
            "a.c",
        ]))
        .unwrap();
        assert_eq!(args.deps_file.as_deref(), Some("foo.d"));
        assert_eq!(
            args.deps_target,
            ["raw$t.o", "sp\\ ace$$\\#.o", "join$$x.o"]
        );

        // -MG is parsed as --MG, never as -M -G.
        let args = try_parse(&run_preprocess(&["-M", "-MG", "a.c"])).unwrap();
        assert!(args.deps_only);
        assert!(args.deps_generated);

        // Bare `--dump-ir a.c` must not swallow `a.c` as the stage name.
        let args = try_parse(&run_preprocess(&["--dump-ir", "a.c"])).unwrap();
        assert_eq!(args.dump_ir.as_deref(), Some("post-opt"));
        assert_eq!(args.files, ["a.c"]);

        // `--dump-ir=post-tls` is a valid stage.
        assert!(validate_dump_ir_stage("post-tls").is_ok());

        // -Ofast sets opt_note only when it wins.
        let args = try_parse(&run_preprocess(&["-Ofast", "a.c"])).unwrap();
        assert_eq!(args.opt_note.as_deref(), Some("fast"));
        let args = try_parse(&run_preprocess(&["-Ofast", "-O2", "a.c"])).unwrap();
        assert!(args.opt_note.is_none());
    }
}
