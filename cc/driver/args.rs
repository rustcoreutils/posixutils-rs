//
// Copyright (c) 2025-2026 Jeff Garzik
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//
// Command-line argument definition, GCC-compatibility argument rewriting,
// and clap parsing shared between `c17` and `test_compile`.
//

use std::fs::File;
use std::io::{self, Write};
use std::path::Path;

use clap::{CommandFactory, FromArgMatches, Parser};
use gettextrs::gettext;

use crate::f_options::{self, Effect};
use crate::linkargs;
use crate::opt;
use crate::prefix_map::{MapOption, PrefixMaps};
use crate::target::{self, classify_std, StdRequest, Target};
use crate::token;
use crate::warn_options::{self, Verdict};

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
pub struct Args {
    /// May be empty; `has_input` says when that leaves nothing to do.
    #[arg(help = gettext("Input files"))]
    pub files: Vec<String>,

    /// Print registered targets
    #[arg(long = "print-targets", help = gettext("Display available target architectures"))]
    pub print_targets: bool,

    /// Dump tokens (for debugging tokenizer)
    #[arg(long = "dump-tokens", help = gettext("Dump tokens to stdout"))]
    pub dump_tokens: bool,

    /// Run preprocessor and dump result
    #[arg(short = 'E', help = gettext("Preprocess only, output to stdout"))]
    pub preprocess_only: bool,

    /// Inhibit the `# <line> "<file>"` markers in `-E` output.
    ///
    /// Wanted whenever the result is read by something that is not a C
    /// compiler -- a linker script, an assembler, a kernel build's generated
    /// headers.
    #[arg(short = 'P', help = gettext("Do not emit line markers in preprocessed output"))]
    pub no_line_markers: bool,

    /// `-C` keeps the comments of the `-E` output's text, `-CC` (the option
    /// given twice) those of macro definitions too.
    #[arg(short = 'C', action = clap::ArgAction::Count, help = gettext("Keep comments in preprocessed output (-CC: in macros too)"))]
    pub keep_comments: u8,

    /// Dump every macro definition instead of the preprocessed text (`-dM`).
    #[arg(long = "dM", help = gettext("Dump macro definitions instead of output"))]
    pub dump_macros: bool,

    /// Keep every `#define` and `#undef` in the preprocessed text (`-dD`).
    #[arg(long = "dD", help = gettext("Keep macro definitions in the output"))]
    pub dump_definitions: bool,

    /// Write a make rule naming every header the source depends on, instead of
    /// compiling it (`-M`).
    #[arg(short = 'M', help = gettext("Write a make dependency rule instead of compiling"))]
    pub deps_only: bool,

    /// As `-M`, but leave out headers found on a system path (`-MM`).
    #[arg(long = "MM", help = gettext("Like -M, but omit system headers"))]
    pub deps_only_user: bool,

    /// Write the dependency rule *as well as* compiling (`-MD`).
    #[arg(long = "MD", help = gettext("Write a dependency rule and still compile"))]
    pub deps_side: bool,

    /// As `-MD`, but leave out system headers (`-MMD`).
    #[arg(long = "MMD", help = gettext("Like -MD, but omit system headers"))]
    pub deps_side_user: bool,

    /// Where the dependency rule goes (`-MF`). Defaults to stdout for `-M`
    /// and `-MM`, and to the source renamed `.d` for `-MD` and `-MMD`.
    #[arg(long = "MF", value_name = "file", help = gettext("Write dependencies to <file>"))]
    pub deps_file: Option<String>,

    /// The rule's target (`-MT`), in place of the source renamed `.o`.
    #[arg(
        long = "MT",
        value_name = "target",
        action = clap::ArgAction::Append,
        help = gettext("Name the dependency rule's target")
    )]
    pub deps_target: Vec<String>,

    /// Add a bare rule for each header, so removing one does not break the
    /// build until the makefile is regenerated (`-MP`).
    #[arg(long = "MP", help = gettext("Add a phony target for each dependency"))]
    pub deps_phony: bool,

    /// Treat missing headers as generated files when used with `-M` or `-MM` (`-MG`).
    #[arg(long = "MG", help = gettext("Treat missing headers as generated files"))]
    pub deps_generated: bool,

    /// gcc's `-aux-info`: record every function declared or defined at file
    /// scope in `<file>`. libselinux's Python binding is generated from it.
    #[arg(
        long = "aux-info",
        value_name = "file",
        help = gettext("Write the declarations of every function to <file>")
    )]
    pub aux_info: Option<String>,

    /// Process a file as if `#include "<file>"` were the first line
    /// (`-include`). Repeatable, applied in order.
    #[arg(
        long = "include",
        value_name = "file",
        action = clap::ArgAction::Append,
        help = gettext("Process <file> as if it were the first #include")
    )]
    pub pre_includes: Vec<String>,

    /// Process a file for its macro definitions alone, discarding its text,
    /// before every `-include` (`-imacros`). Repeatable, applied in order.
    #[arg(
        long = "imacros",
        value_name = "file",
        action = clap::ArgAction::Append,
        help = gettext("Take the macros of <file>, discarding its text")
    )]
    pub imacros: Vec<String>,

    /// `-undef`: predefine only the macros the C standard names.
    #[arg(long = "undef", help = gettext("Predefine no system- or compiler-specific macro"))]
    pub undef: bool,

    /// Dump AST (for debugging parser)
    #[arg(long = "dump-ast", help = gettext("Parse and dump AST to stdout"))]
    pub dump_ast: bool,

    /// `-fsyntax-only`: preprocess and parse, diagnose, and write nothing.
    #[arg(long = "fsyntax-only", help = gettext("Check the source for errors; write nothing"))]
    pub syntax_only: bool,

    /// Dump IR at a named stage (for debugging)
    /// Stages: post-linearize, post-tls, optimized-ssa, post-mapping, post-opt, post-lower, all
    /// Bare --dump-ir = post-opt (backward compat)
    #[arg(long = "dump-ir", value_name = "stage", default_missing_value = "post-opt",
          num_args = 0..=1, help = gettext("Dump IR at stage (post-linearize, post-tls, optimized-ssa, post-mapping, post-opt, post-lower, all)"))]
    pub dump_ir: Option<String>,

    /// Filter IR dumps to a specific function name
    #[arg(long = "dump-ir-func", value_name = "name", help = gettext("Only dump IR for this function"))]
    pub dump_ir_func: Option<String>,

    /// Verbose output (include position info)
    #[arg(
        short = 'v',
        long = "verbose",
        help = gettext("Verbose output with position info")
    )]
    pub verbose: bool,

    #[arg(short = 'D', action = clap::ArgAction::Append, value_name = "macro", help = gettext("Define a macro (-D name or -D name=value)"))]
    pub defines: Vec<String>,

    #[arg(short = 'U', action = clap::ArgAction::Append, value_name = "macro", help = gettext("Undefine a macro"))]
    pub undefines: Vec<String>,

    #[arg(short = 'I', action = clap::ArgAction::Append, value_name = "dir", help = gettext("Add include path"))]
    pub include_paths: Vec<String>,

    /// Re-root the target's system include directories under this prefix.
    ///
    /// Without it `--target` names the *host's* directories whatever target
    /// was asked for, so cross-compiling anything that includes a system
    /// header fails on the first header that header includes.
    #[arg(long = "sysroot", value_name = "dir", help = gettext("Use dir as the root of the target's system directories"))]
    pub sysroot: Option<String>,

    /// Include directories searched for `#include "..."` only, ahead of `-I`.
    #[arg(long = "iquote", action = clap::ArgAction::Append, value_name = "dir", help = gettext("Add an include path for #include \"...\" only, searched before -I"))]
    pub iquote_paths: Vec<String>,

    /// System include directories searched ahead of the target's own.
    #[arg(long = "isystem", action = clap::ArgAction::Append, value_name = "dir", help = gettext("Add a system include path, searched before the target's own"))]
    pub isystem_paths: Vec<String>,

    /// System include directories searched behind the target's own.
    #[arg(long = "idirafter", action = clap::ArgAction::Append, value_name = "dir", help = gettext("Add a system include path, searched after the target's own"))]
    pub idirafter_paths: Vec<String>,

    /// Annotate the generated assembly with what each instruction came from.
    #[arg(long = "fverbose-asm", help = gettext("Annotate the generated assembly"))]
    pub verbose_asm: bool,

    /// Disable all standard include paths (system and builtin), as gcc does.
    #[arg(long = "nostdinc", help = gettext("Disable standard system include paths"))]
    pub no_std_inc: bool,

    /// Disable builtin include paths only (keep system paths)
    #[arg(long = "nobuiltininc", help = gettext("Disable builtin #include directories"))]
    pub no_builtin_inc: bool,

    /// Compile and assemble, but do not link
    #[arg(short = 'c', help = gettext("Compile and assemble, but do not link"))]
    pub compile_only: bool,

    /// Compile only; do not assemble or link (output assembly)
    #[arg(short = 'S', help = gettext("Compile only; output assembly"))]
    pub asm_only: bool,

    /// Place output in file
    #[arg(short = 'o', value_name = "file", help = gettext("Place output in file"))]
    pub output: Option<String>,

    /// Generate debug information (DWARF)
    /// Allow multiple -g flags (common in build systems)
    #[arg(short = 'g', action = clap::ArgAction::Count, help = gettext("Generate debug information"))]
    pub debug: u8,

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
    pub unwind: Vec<String>,

    /// The `-f` options `f_options::CodeOptions` folds, as their `-f` names
    /// in command-line order, carried by `preprocess_args_from`.
    #[arg(
        long = "c17-fopt",
        hide = true,
        action = clap::ArgAction::Append,
        value_name = "option"
    )]
    pub fopts: Vec<String>,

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
    pub pic_flag: Option<target::PositionIndependence>,

    /// `-ftls-model=<model>`, validated by `preprocess_args_from`; the last
    /// one given wins.
    #[arg(
        long = "c17-tls-model",
        hide = true,
        value_name = "model",
        value_parser = parse_tls_model,
        overrides_with = "tls_model"
    )]
    pub tls_model: Option<target::TlsModel>,

    /// Produce a shared library
    #[arg(long = "shared", help = gettext("Produce a shared library"))]
    pub shared: bool,

    /// Target triple (e.g., aarch64-apple-darwin, x86_64-unknown-linux-gnu)
    #[arg(long = "target", value_name = "triple", help = gettext("Target triple for cross-compilation"))]
    pub target: Option<String>,

    /// Optimization level: `-O0` none, `-O` / `-O1` / `-O2` / `-O3`, plus
    /// `-Os` (size) and `-Og` (debugging). `-O` alone means `-O1`.
    #[arg(short = 'O', default_value = "0", default_missing_value = "1",
          num_args = 0..=1, value_name = "level",
          value_parser = opt::Optimization::from_flag,
          help = gettext("Optimization level"))]
    pub opt_arg: opt::Optimization,

    /// `-fno-inline` / `-finline`, rewritten by `preprocess_args_from` so the
    /// two spellings share one option and the last occurrence wins.
    #[arg(
        long = "c17-inline",
        hide = true,
        value_name = "enabled",
        overrides_with = "inline_arg"
    )]
    pub inline_arg: Option<bool>,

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
    pub plain_char: Option<target::CharSignedness>,

    /// `-fcf-protection[=level]` and `-fno-cf-protection`, rewritten by
    /// `preprocess_args_from` into one option, the last occurrence winning.
    #[arg(
        long = "c17-cf-protection",
        hide = true,
        value_name = "level",
        value_parser = parse_cf_protection,
        overrides_with = "cf_protection"
    )]
    pub cf_protection: Option<target::CfProtection>,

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
    pub prefix_maps: Vec<MapOption>,

    #[arg(short = 'W', action = clap::ArgAction::Append, value_name = "warning",
          help = gettext("Warning flags (e.g., -Wall, -Wextra, -Wno-unused)"))]
    pub warnings: Vec<String>,

    #[arg(short = 'w', help = gettext("Suppress all warnings"))]
    pub no_warnings: bool,

    /// C standard dialect, from `-std=` (rewritten by `preprocess_args_from`).
    ///
    /// Hidden because the user-facing spelling is `-std=`, which clap cannot
    /// express directly.
    #[arg(long = "c17-std", hide = true, value_name = "std")]
    pub c17_std: Option<String>,

    /// Print compilation statistics (for capacity tuning)
    #[arg(long = "stats", help = gettext("Print compilation statistics"))]
    pub stats: bool,

    #[arg(short = 'L', action = clap::ArgAction::Append, value_name = "dir", help = gettext("Add library search path (passed to linker)"))]
    pub lib_paths: Vec<String>,

    #[arg(short = 'l', action = clap::ArgAction::Append, value_name = "library", help = gettext("Link library (passed to linker)"))]
    pub libraries: Vec<String>,

    /// Runtime (dynamic linker) search path — POSIX -R.
    #[arg(short = 'R', action = clap::ArgAction::Append, value_name = "dir", help = gettext("Add directory to the runtime library search path"))]
    pub run_paths: Vec<String>,

    /// Library binding preference — POSIX -B dynamic|static. Any other
    /// `-B` value is gcc's program prefix, rewritten by
    /// `preprocess_args_from` into `--c17-prefix`.
    #[arg(short = 'B', value_name = "mode",
          value_parser = clap::builder::PossibleValuesParser::new(["dynamic", "static"]),
          help = gettext("Library binding: 'dynamic' or 'static'"))]
    pub binding: Option<String>,

    /// gcc's `-B<prefix>`: where the assembler and the link's programs and
    /// startup files are looked for first (rewritten by
    /// `preprocess_args_from`), in command-line order.
    #[arg(long = "c17-prefix", action = clap::ArgAction::Append, value_name = "prefix",
          allow_hyphen_values = true, hide = true)]
    pub prefixes: Vec<String>,

    /// The options `-Wa,` and `-Xassembler` give the assembler, one word
    /// each, in command-line order (rewritten by `preprocess_args_from`).
    #[arg(long = "c17-asm-option", action = clap::ArgAction::Append, value_name = "option",
          allow_hyphen_values = true, hide = true)]
    pub asm_options: Vec<String>,

    /// The `-f` options gcc takes only for another language, each warned
    /// about as gcc warns once `-w` and `-Werror` are known (rewritten by
    /// `preprocess_args_from`).
    #[arg(long = "c17-other-language", action = clap::ArgAction::Append, value_name = "option",
          allow_hyphen_values = true, hide = true)]
    pub other_language_options: Vec<String>,

    /// Produce a shared object — POSIX -G. Equivalent to --shared.
    #[arg(short = 'G', help = gettext("Produce a shared object"))]
    pub shared_object: bool,

    /// Strip symbol and line information from the output — POSIX -s.
    #[arg(short = 's', help = gettext("Strip symbol table and relocation information"))]
    pub strip: bool,

    #[arg(long, help = gettext("Enable strict C17 translation rules, namespace isolation, and pedantic diagnostics"))]
    pub strict: bool,

    /// Enable translation phase 1 trigraph replacement.
    ///
    /// Off by default: the replacement applies everywhere, including inside
    /// string literals, so `"What??!"` would silently become `"What|"`.
    #[arg(long = "trigraphs", help = gettext("Enable trigraph replacement (C17 5.2.1.1)"))]
    pub trigraphs: bool,

    // Internal policy lives in `diag::permissive`.
    /// Accept implicit `int` and implicit function declarations as warnings.
    ///
    /// Both were removed by C99 and are errors here by default. This does not
    /// select an older language dialect.
    #[arg(long = "fpermissive", help = gettext("Accept pre-C99 implicit int and implicit function declarations"))]
    pub fpermissive: bool,

    /// Disable recognition of unprefixed standard library functions as builtins.
    #[arg(long = "fno-builtin", help = gettext("Disable builtin function recognition"))]
    pub fno_builtin: bool,

    /// Disable specific builtin function (GCC compatibility)
    /// Accepts -fno-builtin-FUNC format via preprocess_args
    #[arg(long = "c17-fno-builtin-func", action = clap::ArgAction::Append, value_name = "func", hide = true)]
    pub fno_builtin_funcs: Vec<String>,

    /// GNU89 inline semantics: a plain `inline` emits an out-of-line body and
    /// `extern inline` does not, which is the opposite of C99's rule.
    #[arg(long = "fgnu89-inline", help = gettext("Use GNU89 inline semantics"))]
    pub fgnu89_inline: bool,

    /// Undo `-fgnu89-inline`. Accepted so the last flag on the line wins.
    #[arg(long = "fno-gnu89-inline", overrides_with = "fgnu89_inline", help = gettext("Use C99 inline semantics (default)"))]
    pub fno_gnu89_inline: bool,

    /// `-fno-diagnostics-show-option`: no `[-W<name>]` after a diagnostic.
    #[arg(long = "fno-diagnostics-show-option", overrides_with = "fdiagnostics_show_option", help = gettext("Do not name the option that controls a diagnostic"))]
    pub fno_diagnostics_show_option: bool,

    /// Undo `-fno-diagnostics-show-option`, the last of the pair winning.
    #[arg(long = "fdiagnostics-show-option", overrides_with = "fno_diagnostics_show_option", help = gettext("Name the option that controls a diagnostic (default)"))]
    pub fdiagnostics_show_option: bool,

    /// A libm function computed in place need not set `errno` for a domain
    /// error, so `sqrt` keeps no call for a negative argument.
    #[arg(long = "fno-math-errno", help = gettext("Do not set errno after math functions computed in place"))]
    pub fno_math_errno: bool,

    /// Undo `-fno-math-errno`: the default. Accepted so the last flag on the
    /// line wins.
    #[arg(long = "fmath-errno", overrides_with = "fno_math_errno", help = gettext("Set errno after math functions computed in place (default)"))]
    pub fmath_errno: bool,

    /// The program does not look at floating-point exception flags, so a
    /// comparison whose answer no operand can change -- `x > +Inf` -- may
    /// be folded although a NaN `x` would have raised `FE_INVALID`.
    #[arg(long = "fno-trapping-math", help = gettext("Assume floating-point operations do not raise exceptions the program observes"))]
    pub fno_trapping_math: bool,

    /// `-frounding-math`: the program may change the rounding direction, so
    /// only an exact floating-point result is folded.
    #[arg(long = "frounding-math", help = gettext("Fold no floating-point operation whose result depends on the rounding direction"))]
    pub frounding_math: bool,

    /// Undo `-frounding-math`: the default.
    #[arg(long = "fno-rounding-math", overrides_with = "frounding_math", help = gettext("Assume the default rounding direction (default)"))]
    pub fno_rounding_math: bool,

    /// `-fno-semantic-interposition`: an exported definition in a shared
    /// object is the one its own calls reach, so its body may be inlined.
    #[arg(long = "fno-semantic-interposition", help = gettext("Assume a shared object's exported functions are not replaced at load time"))]
    pub fno_semantic_interposition: bool,

    /// Undo `-fno-semantic-interposition`: the default.
    #[arg(long = "fsemantic-interposition", overrides_with = "fno_semantic_interposition", help = gettext("Let another object replace a shared object's exported functions (default)"))]
    pub fsemantic_interposition: bool,

    /// `-ffunction-sections`: each function in a section of its own.
    #[arg(long = "ffunction-sections", help = gettext("Place each function in a section of its own"))]
    pub ffunction_sections: bool,

    /// Undo `-ffunction-sections`: the default.
    #[arg(long = "fno-function-sections", overrides_with = "ffunction_sections", help = gettext("Place the functions together in .text (default)"))]
    pub fno_function_sections: bool,

    /// `-fdata-sections`: each object in a section of its own.
    #[arg(long = "fdata-sections", help = gettext("Place each object in a section of its own"))]
    pub fdata_sections: bool,

    /// Undo `-fdata-sections`: the default.
    #[arg(long = "fno-data-sections", overrides_with = "fdata_sections", help = gettext("Place the objects together in .data, .bss and .rodata (default)"))]
    pub fno_data_sections: bool,

    /// `-fcommon`: a tentative definition is a common symbol.
    #[arg(long = "fcommon", help = gettext("Make a tentative definition a common symbol"))]
    pub fcommon: bool,

    /// Undo `-fcommon`: the default.
    #[arg(long = "fno-common", overrides_with = "fcommon", help = gettext("Make a tentative definition an ordinary definition (default)"))]
    pub fno_common: bool,

    /// `-fstack-usage`: write each function's stack use to a `.su` file,
    /// as gcc does; see [`stack_usage_file`].
    #[arg(long = "fstack-usage", help = gettext("Write each function's stack use to a .su file"))]
    pub fstack_usage: bool,

    /// Undo `-fstack-usage`: the default.
    #[arg(long = "fno-stack-usage", overrides_with = "fstack_usage", help = gettext("Write no .su file (default)"))]
    pub fno_stack_usage: bool,

    /// `-fno-plt`: call a function that may be defined elsewhere through
    /// its GOT entry.
    #[arg(long = "fno-plt", help = gettext("Call external functions through the GOT, not the PLT"))]
    pub fno_plt: bool,

    /// Undo `-fno-plt`: the default.
    #[arg(long = "fplt", overrides_with = "fno_plt", help = gettext("Call external functions through the PLT (default)"))]
    pub fplt: bool,

    /// Undo `-fno-trapping-math`: the default. Accepted so the last flag on
    /// the line wins.
    #[arg(long = "ftrapping-math", overrides_with = "fno_trapping_math", help = gettext("Keep every floating-point exception the program can observe (default)"))]
    pub ftrapping_math: bool,

    /// Extra flags to pass through to the linker (set by preprocess_args)
    #[arg(long = "c17-linker-flag", action = clap::ArgAction::Append, value_name = "flag", hide = true)]
    pub linker_flags: Vec<String>,

    /// `-pg` or `-p`: call the profiler at every function's entry.
    #[arg(long = "c17-pg", hide = true)]
    pub profile: bool,

    /// `-fomit-frame-pointer` was the last of it and its `-fno-` form, which
    /// `-pg` forbids.
    #[arg(long = "c17-omit-frame-pointer", hide = true)]
    pub omit_frame_pointer: bool,
    #[arg(long = "c17-keep-frame-pointer", hide = true)]
    pub keep_frame_pointer: bool,

    /// Machine (`-m`) flags captured by preprocess_args, judged against the
    /// target once it is known: see [`check_machine_flags`].
    #[arg(long = "c17-mflag", action = clap::ArgAction::Append, value_name = "flag", hide = true)]
    pub mflags: Vec<String>,

    /// Apple `-arch <name>` flags captured by preprocess_args, validated
    /// against the target architecture (DRIVER-12).
    #[arg(long = "c17-arch", action = clap::ArgAction::Append, value_name = "arch", hide = true)]
    pub arch_flags: Vec<String>,

    /// `-fvisibility=`: the visibility of every definition that names none.
    #[arg(long = "c17-visibility", value_name = "visibility", hide = true)]
    pub default_visibility: Option<String>,

    /// `-x LANG` as it applied to each operand after it, as `LANG:path`
    /// (rewritten by `preprocess_args_from`); see [`Args::lang_of`].
    #[arg(long = "c17-x", action = clap::ArgAction::Append, value_name = "lang:path", hide = true)]
    pub lang_overrides: Vec<String>,

    /// The options accepted and ignored, each warned about once `-w` and
    /// `-Werror` are known (rewritten by `preprocess_args_from`).
    #[arg(long = "c17-ignored", action = clap::ArgAction::Append, value_name = "option",
          allow_hyphen_values = true, hide = true)]
    pub ignored_options: Vec<String>,

    /// The `-f` options c17 takes without doing what they ask, each warned
    /// about once `-w` and the `-W` options are known (rewritten by
    /// `preprocess_args_from`).
    #[arg(long = "c17-unsupported", action = clap::ArgAction::Append, value_name = "option",
          allow_hyphen_values = true, hide = true)]
    pub unsupported_options: Vec<String>,

    /// `-fstack-clash-protection`, last of it and `-fno-` winning, or
    /// `-fstack-check`, its alias (rewritten by `preprocess_args_from`):
    /// probe the stack wherever it could jump the guard page.
    #[arg(long = "c17-stack-clash", hide = true)]
    pub stack_clash: bool,

    /// The last `--param stack-clash-protection-guard-size=`, rewritten.
    #[arg(long = "c17-stack-clash-guard-size", hide = true, value_name = "log2")]
    pub stack_clash_guard_size: Option<u32>,

    /// The last `--param stack-clash-protection-probe-interval=`, rewritten.
    #[arg(
        long = "c17-stack-clash-probe-interval",
        hide = true,
        value_name = "log2"
    )]
    pub stack_clash_probe_interval: Option<u32>,

    /// The last of `-fstack-protector`, its levels and `-fno-stack-protector`
    /// (rewritten by `preprocess_args_from`), as its `-f` name.
    #[arg(
        long = "c17-stack-protector",
        hide = true,
        value_name = "option",
        value_parser = parse_stack_protector
    )]
    pub stack_protector: Option<target::StackProtector>,

    /// The last `--param ssp-buffer-size=` (rewritten by
    /// `preprocess_args_from`): plain `-fstack-protector`'s threshold.
    #[arg(long = "c17-ssp-buffer-size", hide = true, value_name = "bytes")]
    pub ssp_buffer_size: Option<u64>,

    /// Set when the winning `-O` flag was `-Ofast` or `-Oz`, so the driver
    /// prints its fallback note once after `-w` has been applied.
    #[arg(long = "c17-opt-note", hide = true, value_name = "kind")]
    pub opt_note: Option<String>,
}

impl Args {
    /// Classify `-std=`, if one was given.
    ///
    /// c17 compiles one language, so this cannot select anything -- it only
    /// separates a spelling we recognize from a typo. Returns the offending
    /// spelling on failure so the caller can name it in the diagnostic.
    pub fn std_request(&self) -> Result<Option<StdRequest>, &str> {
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
    pub fn has_link_input(&self) -> bool {
        !self.libraries.is_empty()
            || self
                .linker_flags
                .iter()
                .any(|f| f.starts_with("-Wl,") || f == "-Xlinker")
    }

    /// Whether the command line names anything to work on: an input, or
    /// `--print-targets` or `-v`, which need none.
    pub fn has_input(&self) -> bool {
        !self.files.is_empty() || self.has_link_input() || self.print_targets || self.verbose
    }
}

/// Valid stage names for --dump-ir.
pub const DUMP_IR_STAGES: &[&str] = &[
    "post-linearize",
    "optimized-ssa",
    "post-mapping",
    "post-tls",
    "post-opt",
    "post-lower",
    "all",
];

/// Validate --dump-ir stage name. Returns error message if invalid.
pub fn validate_dump_ir_stage(stage: &str) -> Result<(), String> {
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

impl Args {
    /// Whether any of the `-M` family was asked for.
    pub fn wants_dependencies(&self) -> bool {
        self.deps_only || self.deps_only_user || self.deps_side || self.deps_side_user
    }

    /// Whether the dependency rule *replaces* the compile (`-M`, `-MM`) rather
    /// than accompanying it (`-MD`, `-MMD`).
    pub fn dependencies_replace_output(&self) -> bool {
        self.deps_only || self.deps_only_user
    }

    /// Whether headers found on a system path are left out.
    pub fn dependencies_omit_system(&self) -> bool {
        self.deps_only_user || self.deps_side_user
    }

    /// The comments `-C` and `-CC` keep: only `-E` writes text for them to be
    /// kept in, so a compile drops them as gcc's does.
    pub fn comments(&self) -> token::preprocess::Comments {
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

/// Escape a path for a Make dependency rule (`-M`, `-MT`, `-MQ`).
///
/// The rule is written to be `include`d, so a character make gives meaning to
/// has to lose it: an unescaped space in a header path becomes two
/// prerequisites, and an unescaped `$` is variable-expanded when the `.d` is
/// read. gcc's escaping, probed: space and tab take a backslash, `#` takes a
/// backslash, and `$` is doubled.
pub fn escape_for_make(path: &str) -> String {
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

impl Args {
    /// What `path` is to be read as: what the last `-x` before it said, or
    /// else what its suffix says.
    pub fn lang_of(&self, path: &str) -> Lang {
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
    pub fn optimization(&self) -> opt::Optimization {
        let mut opt = self.opt_arg;
        if let Some(enabled) = self.inline_arg {
            opt.set_inlining(enabled);
        }
        opt
    }

    /// The maps the `-f*-prefix-map=` options build, in command-line order.
    pub fn prefix_maps(&self) -> PrefixMaps {
        PrefixMaps::from_options(&self.prefix_maps)
    }

    /// The `--param`s of `-fstack-clash-protection`.
    pub fn stack_clash_params(&self) -> target::StackClash {
        target::StackClash {
            guard_size: self.stack_clash_guard_size,
            probe_interval: self.stack_clash_probe_interval,
        }
    }

    /// What the unwind-table options ask for, `-fexceptions` among them.
    pub fn unwind_tables(&self) -> target::UnwindTables {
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
fn tls_model_name(model: &str) -> Result<&str, String> {
    if model.is_empty() {
        return Err("error: missing argument to '-ftls-model='".to_string());
    }
    if target::TlsModel::from_name(model).is_none() {
        return Err(format!(
            "error: unknown TLS model '{model}'\nc17: note: valid arguments to '-ftls-model=' are: {}",
            target::TlsModel::NAMES
        ));
    }
    Ok(model)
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
fn cf_protection_level(arg: &str) -> Result<&str, String> {
    let level = match arg {
        "-fno-cf-protection" => "none",
        "-fcf-protection" => "full",
        _ => match arg.strip_prefix("-fcf-protection=") {
            Some(level) => level,
            None => {
                return Err(format!("{}: {}", gettext("unrecognized option"), arg));
            }
        },
    };
    if target::CfProtection::from_level(level).is_none() {
        return Err(format!(
            "{}: {}",
            gettext("unknown Control-Flow Protection Level"),
            level
        ));
    }
    Ok(level)
}

fn is_valid_opt_level(s: &str) -> bool {
    matches!(s, "s" | "z" | "fast" | "g")
        || (!s.is_empty() && s.bytes().all(|b| b.is_ascii_digit()))
}

/// gcc's one-dash spellings of the options `Args` declares long, because
/// clap would read `-include` as the short cluster `-i -n -c ...`. The
/// pre-pass hands each to clap with a second dash; everything else that
/// reports an option names it as written here.
pub const GCC_ONE_DASH_LONG: &[&str] = &[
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
pub fn preprocess_args_from(raw_args: Vec<String>) -> Result<Vec<String>, String> {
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
    // `-f[no-]omit-frame-pointer`, last one wins.
    let mut omit_frame_pointer = None;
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
            "-fomit-frame-pointer" => omit_frame_pointer = Some(true),
            "-fno-omit-frame-pointer" => omit_frame_pointer = Some(false),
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
                    return Err(format!(
                        "{}: {}",
                        gettext("language not recognized"),
                        if name.is_empty() { "-x" } else { &name }
                    ));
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
            result.push(format!("--c17-tls-model={}", tls_model_name(model)?));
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
                return Err(format!(
                    "{}: {}",
                    gettext("unrecognized visibility value"),
                    how
                ));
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
            result.push(format!("--c17-cf-protection={}", cf_protection_level(arg)?));
            i += 1;
        } else if let Some(signedness) = plain_char_flag(arg) {
            result.push(format!("--c17-plain-char={signedness}"));
            i += 1;
        } else if let Some(map) = MapOption::parse(arg) {
            // Diagnosed here, in gcc's words, rather than by clap, whose
            // message would name the internal spelling.
            if let Err(msg) = map {
                return Err(format!("{}: {}", gettext("error"), msg));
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
            match crate::param_options::check(setting) {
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
                return Err(format!(
                    "{} '{file}': {}",
                    gettext("fatal error: cannot read spec file"),
                    plib::diag::io_error_text(&e)
                ));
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
        return Err(refused.join("\nc17: "));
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
    if omit_frame_pointer == Some(false) {
        trailer.push("--c17-keep-frame-pointer".to_string());
    } else if omit_frame_pointer == Some(true) {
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
pub fn takes_separate_value(arg: &str) -> bool {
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
pub fn try_parse(argv: &[String]) -> Result<Args, clap::Error> {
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

/// The text of a parse refusal, without the `c17: ` it is printed after.
pub fn parse_error_text(e: &clap::Error, argv: &[String]) -> String {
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

/// The language a `-x` name selects: `Some(None)` for `none`, which goes back
/// to reading operands by suffix; `None` for a language c17 does not compile.
pub fn source_language(name: &str) -> Option<Option<&'static str>> {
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
pub fn debug_flag_level(arg: &str) -> Option<Option<bool>> {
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
pub fn split_g_short_cluster(rest: &str) -> Option<(Vec<String>, bool)> {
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
pub fn is_known_ignorable_g_flag(arg: &str) -> bool {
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
pub fn is_source_file(path: &str) -> bool {
    path.ends_with(".c") || path.ends_with(".i") || path == "-"
}

/// A `.i` operand is already the output of `c17 -E` (POSIX c17, OPERANDS).
///
/// Standard input is not one of these: like GCC, c17 reads `-` as ordinary
/// C source, there being no suffix to say otherwise.
pub fn is_preprocessed_file(path: &str) -> bool {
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
pub fn lang_by_suffix(path: &str) -> Lang {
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

/// What an operand is read as: by `-x` when one applied to it, else by its
/// suffix.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Lang {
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
