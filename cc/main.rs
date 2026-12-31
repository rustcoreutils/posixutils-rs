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
use posixutils_cc::diag;
use posixutils_cc::driver::{
    self, escape_for_make, parse_error_text, position_independence, preprocess_args_from,
    preprocess_config, producing_shared, system_search, takes_separate_value, try_parse,
    validate_dump_ir_stage, Args, Lang,
};
use posixutils_cc::f_options::{self, Effect};
use posixutils_cc::ir;
use posixutils_cc::linkargs::{self, LinkArg};
use posixutils_cc::opt;
use posixutils_cc::os;
use posixutils_cc::parse;
use posixutils_cc::pipeline;
use posixutils_cc::prefix_map::PrefixMap;
use posixutils_cc::respfile;
use posixutils_cc::strings;
use posixutils_cc::symbol;
use posixutils_cc::target;
use posixutils_cc::token;
use posixutils_cc::types;

use gettextrs::{gettext, gettext_args};
use std::fs::File;
use std::io::{self, BufWriter, Read, Write};
use std::path::Path;
use std::process::Command;

use strings::StringTable;
use symbol::SymbolTable;
use target::Os;
use target::{StdRequest, Target};
use token::{
    preprocess_asm_file, preprocess_collecting_with_cache, show_token, strip_bom, token_type_name,
    HeaderCache, PreprocessConfig,
};

// CLI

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
    fn stop_after(&self) -> pipeline::StopAfter {
        use pipeline::StopAfter::*;
        if self.args.dump_ast {
            return Parse;
        }
        if self.args.syntax_only {
            return Linearize;
        }
        match self.args.dump_ir.as_deref() {
            None => Assembly,
            Some("all" | "post-lower") => Lower,
            Some("optimized-ssa") => OptimizedSsa,
            Some(_) => Mapping,
        }
    }

    fn parsed(
        &mut self,
        ast: &parse::ast::TranslationUnit,
        strings: &StringTable,
        types: &types::TypeTable,
        symbols: &SymbolTable,
    ) -> io::Result<()> {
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
        }
        Ok(())
    }

    fn linearized(
        &mut self,
        module: &ir::Module,
        strings: &StringTable,
        types: &types::TypeTable,
        symbols: &SymbolTable,
    ) {
        if self.args.stats {
            print_stats(self.path, strings, types, symbols, module);
        }
    }

    fn stage(
        &mut self,
        stage: &str,
        module: &ir::Module,
        types: &types::TypeTable,
        report: Option<&opt::OptReport>,
    ) {
        let args = self.args;
        dump_ir(args, module, types, stage);
        if args.stats && matches!(stage, "post-linearize" | "optimized-ssa" | "post-lower") {
            let count: usize = module
                .functions
                .iter()
                .filter(|f| f.emit)
                .flat_map(|f| &f.blocks)
                .map(|b| b.insns.len())
                .sum();
            eprintln!("IR {stage}: {count}");
        }
        if let Some(report) = report {
            // An all-stage dump reports nonconvergence just once, at post-opt.
            if (stage == "post-opt" && should_dump_ir(args, stage))
                || (stage == "optimized-ssa" && args.stats && args.dump_ir.is_none())
                || args.dump_ir.as_deref() == Some(stage)
            {
                note_unconverged(report);
            }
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

#[allow(clippy::too_many_arguments)]
fn process_file(
    path: &str,
    args: &Args,
    target: &Target,
    out: &mut Outputs,
    scratch: &Path,
    operand_id: usize,
    strings: &mut StringTable,
    header_cache: &mut HeaderCache,
) -> Result<Compiled, StepError> {
    let (buffer, display_path) = read_operand(path)?;

    // POSIX c17, OPERANDS: a `.i` operand is the output of `c17 -E`, and the
    // processing that produced it "shall not be repeated when the file is
    // compiled". Phases 1 and 2 are part of that processing, so neither runs
    // here; phase 4 is narrowed to GCC's allowlist inside the preprocessor.
    let dot_i = args.lang_of(path) == Lang::Preprocessed;

    let config = PreprocessConfig {
        preprocessed: dot_i,
        ..preprocess_config(args, target)
    };

    let (tokens, _) = pipeline::source_tokens(
        &buffer,
        display_path,
        config.trigraphs,
        dot_i,
        args.comments(),
        strings,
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
                    show_token(token, strings)
                );
            } else {
                // Skip internal stream markers by token type rather than
                // matching rendered text (which would eat `<identity.h>`).
                if !matches!(
                    token.typ,
                    posixutils_cc::token::TokenType::StreamBegin
                        | posixutils_cc::token::TokenType::StreamEnd
                        | posixutils_cc::token::TokenType::FileChange
                ) {
                    print!("{} ", show_token(token, strings));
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
    let (preprocessed, outcome) =
        preprocess_collecting_with_cache(tokens, target, strings, path, &config, header_cache);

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
            strings,
            display_path,
            pp_layout(args, token::lexer::LexerMode::C, dot_i),
            out.preprocessed,
        )?);
    }

    // Validated where the target was decided.
    let code = f_options::CodeOptions::from_names(&args.fopts, target)
        .expect("the -f options were checked");
    let codegen_opts = driver::codegen_options(args, target, path, &prefix_maps.debug, code);
    let compiled = pipeline::compile_tokens(
        preprocessed,
        strings,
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
        AssemblerCommand::new(target.os, &asm_settings(args), &temp_asm, &obj_file).run()?;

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
    link_line: &[LinkArg],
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
    let mut archives = Vec::new();
    for item in link_line {
        match item {
            LinkArg::Operand(p) => {
                link_cmd.arg(p);
            }
            LinkArg::LibPath(d) => {
                lib_paths_so_far.push(d.clone());
                link_cmd.arg(format!("-L{}", d));
            }
            LinkArg::Library(l) => {
                if linkargs::drop_standard_library(l, &lib_paths_so_far) {
                    if let Some(bytes) = linkargs::generator_archive(l) {
                        let mut archive = plib::tmp::Builder::new()
                            .prefix("c17-")
                            .suffix(".a")
                            .tempfile()?;
                        archive.write_all(bytes)?;
                        link_cmd.arg(archive.path());
                        archives.push(archive);
                    } else if args.verbose {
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
            LinkArg::RunPath(d) => {
                // Pass via `-Xlinker` rather than `-Wl,-rpath,<d>` so commas in
                // the directory path are not split into extra linker options.
                link_cmd.args(["-Xlinker", "-rpath", "-Xlinker", d]);
            }
            LinkArg::Flag(f) => {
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

/// Parse the command line or exit with gcc-style diagnostics.
///
/// Clap's own short-option diagnostics named only the letter it stopped at:
/// configure's `-qversion` probe logged `error: unexpected argument '-q' found`.
/// Build logs are read by people looking for which program said what, so every
/// refusal carries `c17:`, and an unknown option is refused in gcc's words. (A
/// missing value never reaches clap: `preprocess_args_from` refuses it, in the
/// user's spelling.) The status is gcc's 1, not clap's 2.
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

/// Whether `kind` bypasses the linker when `link_phase` is false, meaning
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
        AssemblerCommand::new(target.os, &asm_settings(args), &asm_to_assemble, &obj_file).run()?;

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

fn asm_settings(args: &Args) -> AsmSettings<'_> {
    let given = |flag: &str| args.mflags.iter().any(|f| f == flag);
    AsmSettings {
        debug: args.debug > 0,
        debug_map: args.prefix_maps().debug,
        options: &args.asm_options,
        prefixes: &args.prefixes,
        sse2avx: given("-msse2avx") && !given("-mavx"),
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
    scanned: &[LinkArg],
    args: &Args,
    operand_objects: &[Option<String>],
) -> Vec<LinkArg> {
    let ordering_recovered = scanned
        .iter()
        .filter_map(|a| match a {
            LinkArg::Operand(p) => Some(p),
            _ => None,
        })
        .eq(&args.files);

    if !ordering_recovered {
        let mut out: Vec<LinkArg> = operand_objects
            .iter()
            .flatten()
            .cloned()
            .map(LinkArg::Operand)
            .collect();
        out.extend(args.lib_paths.iter().cloned().map(LinkArg::LibPath));
        out.extend(args.libraries.iter().cloned().map(LinkArg::Library));
        out.extend(args.run_paths.iter().cloned().map(LinkArg::RunPath));
        out.extend(args.linker_flags.iter().cloned().map(LinkArg::Flag));
        return out;
    }

    let mut objects = operand_objects.iter();
    scanned
        .iter()
        .filter_map(|item| match item {
            LinkArg::Operand(_) => objects.next()?.clone().map(LinkArg::Operand),
            flag => Some(flag.clone()),
        })
        .collect()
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

    driver::apply_thread_switches(&args);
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

    if args.verbose && args.files.is_empty() && !args.has_link_input() {
        let preview_target = if let Some(ref triple) = args.target {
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
        eprint!("{}", version_banner(&preview_target));
        return Ok(());
    }

    let resolved = driver::resolve_target(&args).unwrap_or_else(|lines| {
        for line in lines {
            eprintln!("c17: {line}");
        }
        std::process::exit(1);
    });
    for warning in &resolved.warnings {
        driver_warning(warning);
    }
    let target = resolved.target;

    // On macOS, honor SDKROOT when neither `--sysroot` nor `-isysroot` was given.
    if target.os == Os::MacOS && args.sysroot.is_none() {
        if let Ok(sdk) = std::env::var("SDKROOT") {
            if !sdk.is_empty() {
                args.sysroot = Some(sdk);
            }
        }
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

    let emit_object = !args.asm_only
        && !args.preprocess_only
        && !args.dependencies_replace_output()
        && !args.dump_tokens
        && !args.dump_ast
        && !args.syntax_only
        && args.dump_ir.is_none();

    let link_phase = emit_object && !args.compile_only;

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
    // Share interned identifiers and tokenized headers across C source operands
    // in one invocation so system and project headers are lexed once.
    let mut shared_strings = StringTable::for_c(args.strict);
    let mut header_cache = HeaderCache::new();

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
        diag::begin_file();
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
            }
            OperandKind::Source => {
                let dir = if emit_object {
                    scratch.path()
                } else {
                    Ok(Path::new(""))
                };
                let result = dir.and_then(|dir| {
                    let obj_name = if emit_object {
                        source_object_name(&op.path, &args, dir, idx)
                    } else {
                        ObjectName::Temp(String::new())
                    };
                    let mut outputs = Outputs {
                        object: &obj_name,
                        preprocessed: &mut *pp_out.writer,
                    };
                    process_file(
                        &op.path,
                        &args,
                        &target,
                        &mut outputs,
                        dir,
                        idx,
                        &mut shared_strings,
                        &mut header_cache,
                    )
                });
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
            }
        }));
        CURRENT_OPERAND.with(|c| *c.borrow_mut() = None);
        if step.is_err() {
            had_ice = true;
            failed = true;
            pp_failed = true;
            // Discard potentially half-mutated shared caches after an ICE.
            shared_strings = StringTable::for_c(args.strict);
            header_cache = HeaderCache::new();
        }
    }

    let link_line = build_link_line(&scanned, &args, &operand_objects);

    // Something for the linker: an object, or one of the options gcc counts
    // as an input file.
    let has_input =
        args.has_link_input() || link_line.iter().any(|i| matches!(i, LinkArg::Operand(_)));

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
    use clap::{CommandFactory, Parser};
    use posixutils_cc::driver::{is_source_file, lang_by_suffix, GCC_ONE_DASH_LONG};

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

    #[test]
    fn repeated_operands_keep_their_own_objects() {
        let argv = run_preprocess(&["a.c", "-lm", "a.c"]);
        let args = try_parse(&argv).unwrap();
        let scan = linkargs::scan(argv, takes_separate_value);
        assert_eq!(
            build_link_line(&scan, &args, &[Some("1.o".into()), Some("2.o".into())]),
            [
                LinkArg::Operand("1.o".into()),
                LinkArg::Library("m".into()),
                LinkArg::Operand("2.o".into())
            ]
        );
    }

    /// The link-order rescan knows the same options as the parser: a value is
    /// never an operand, and one that looks like an option is still a value.
    #[test]
    fn link_rescan_reads_values_as_the_parser_does() {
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
