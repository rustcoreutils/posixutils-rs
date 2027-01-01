//
// Copyright (c) 2025-2026 Jeff Garzik
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//
// The compilation of one translation unit: source bytes to tokens, and
// preprocessed tokens to assembly text.
//
// The driver and the in-process tests both run it, so a test that reads the
// diagnostics or the assembly of a translation unit reads what `c17` itself
// would have produced from the same pipeline, not a copy of it.
//

use crate::arch;
use crate::diag;
use crate::ir;
use crate::opt;
use crate::parse::{self, ast::TranslationUnit, Parser};
use crate::prefix_map::PrefixMap;
use crate::strings::StringTable;
use crate::symbol::SymbolTable;
use crate::target::{self, Target};
use crate::token::{self, lexer::Token, replace_trigraphs, strip_bom, Tokenizer};
use crate::types::TypeTable;
use std::borrow::Cow;
use std::io;

/// Translation phases 1 and 2 and tokenization of one source file, and the
/// stream it was registered as.
///
/// `preprocessed` is a `.i` operand, whose phases 1 and 2 already ran (POSIX
/// c17, OPERANDS) and must not be repeated.
pub fn source_tokens(
    buffer: &[u8],
    display_path: &str,
    trigraphs: bool,
    preprocessed: bool,
    comments: token::preprocess::Comments,
    strings: &mut StringTable,
) -> (Vec<Token>, u32) {
    // Phase 0, before anything looks at the bytes: a byte order mark is not
    // part of the program. Left in place it lexes as an identifier character,
    // so the first line is never a directive.
    let buffer = strip_bom(buffer);

    // Translation phase 1, before anything else looks at the bytes.
    let buffer = if trigraphs && !preprocessed {
        replace_trigraphs(buffer)
    } else {
        std::borrow::Cow::Borrowed(buffer)
    };

    diag::clear_streams();
    let stream_id = diag::init_stream(display_path);
    let mut tokenizer =
        Tokenizer::new(&buffer, stream_id, strings).keeping_comments(comments.lexed());
    // Translation phase 2 likewise already ran.
    if preprocessed {
        tokenizer = tokenizer.without_splicing();
    }
    (tokenizer.tokenize(), stream_id)
}

// Pull layout pragmas out only after includes have been spliced, when
// their token indices are final.
fn parser_for<'a>(
    tokens: &'a mut Vec<Token>,
    strings: &'a StringTable,
    symbols: &'a mut SymbolTable,
    types: &'a mut TypeTable,
) -> Parser<'a> {
    let pragmas = token::preprocess::extract_pragma_directives(tokens);
    Parser::new(tokens, strings, symbols, types, pragmas)
}

/// A bound unit for cflow, ctags and cxref. Each tool handles parse
/// errors alongside the information it collected from raw input.
pub struct ParsedSource {
    pub ast: TranslationUnit,
    pub strings: StringTable,
    pub symbols: SymbolTable,
    pub types: TypeTable,
}

pub fn parse_source(
    buffer: &[u8],
    path: &str,
    display: &str,
    cfg: &token::PreprocessConfig,
) -> parse::parser::ParseResult<ParsedSource> {
    let mut strings = StringTable::new();
    let (tokens, _) = source_tokens(
        buffer,
        display,
        cfg.trigraphs,
        cfg.preprocessed,
        cfg.comments,
        &mut strings,
    );
    let target = Target::host();
    let (mut tokens, _) = token::preprocess_collecting(tokens, &target, &mut strings, path, cfg);
    let mut symbols = SymbolTable::new();
    let mut types = TypeTable::new(&target);
    let ast =
        parser_for(&mut tokens, &strings, &mut symbols, &mut types).parse_translation_unit()?;
    Ok(ParsedSource {
        ast,
        strings,
        symbols,
        types,
    })
}

/// How the parsed translation unit becomes assembly.
pub struct CodegenOptions<'a> {
    pub optimization: opt::Optimization,
    /// `-fmath-errno` (the default) rather than `-fno-math-errno`.
    pub math_errno: bool,
    /// `-g`.
    pub debug: bool,
    /// `-ftrapping-math` (the default) rather than `-fno-trapping-math`.
    pub trapping_math: bool,
    /// `-frounding-math` (dynamic) rather than `-fno-rounding-math`.
    pub fp_rounding: crate::float::FpRounding,
    /// `-fvisibility=`.
    pub default_visibility: Option<crate::token::preprocess::SymbolVisibility>,
    /// What thread-local accesses may assume: whether the code is for a
    /// shared object (`-shared`, `-fpic`, `-fPIC`), and `-ftls-model=`.
    pub tls: crate::target::TlsPolicy,
    /// Position-independent code.
    pub pic: bool,
    /// `-fsemantic-interposition` (the default) rather than
    /// `-fno-semantic-interposition`; see
    /// [`ir::Module::exports_interposable`].
    pub semantic_interposition: bool,
    /// `-ffunction-sections`, `-fdata-sections`, `-fcommon`, `-fno-plt`.
    pub layout: crate::target::ObjectLayout,
    /// Where the unit's CFI goes; see [`crate::target::UnwindTables::cfi`].
    pub cfi: crate::target::Cfi,
    /// `-fexceptions`: unwinding a frame runs the cleanups in scope; see
    /// `ir::linearize_cleanup`.
    pub exceptions: bool,
    /// `-fverbose-asm`.
    pub verbose_asm: bool,
    /// `-fcf-protection`.
    pub cf_protection: crate::target::CfProtection,
    /// `-fstack-clash-protection`.
    pub stack_clash: Option<crate::target::StackClash>,
    /// `-fstack-protector` and its levels.
    pub stack_protector: crate::target::StackProtection,
    /// `-pg`, and the shape of its call.
    pub profiling: Option<crate::target::Profiling>,
    /// The name DWARF records for the primary source file.
    pub source_name: &'a str,
    /// `-fdebug-prefix-map`: rewrites every path the debug information and
    /// the `.file` directives record.
    pub debug_prefix_map: &'a PrefixMap,
    /// `-falign-functions`, `-fpatchable-function-entry=`,
    /// `-ftrivial-auto-var-init=` and their kin.
    pub code: crate::f_options::CodeOptions,
}

/// The last work requested by a client, independent of its notifications.
#[derive(Clone, Copy, PartialEq, Eq)]
pub enum StopAfter {
    Parse,
    Linearize,
    OptimizedSsa,
    Mapping,
    Lower,
    Assembly,
}

pub trait Observer {
    fn stop_after(&self) -> StopAfter {
        StopAfter::Assembly
    }

    fn parsed(
        &mut self,
        _ast: &TranslationUnit,
        _strings: &StringTable,
        _types: &TypeTable,
        _symbols: &SymbolTable,
    ) -> io::Result<()> {
        Ok(())
    }

    fn linearized(
        &mut self,
        _module: &ir::Module,
        _strings: &StringTable,
        _types: &TypeTable,
        _symbols: &SymbolTable,
    ) {
    }

    fn stage(
        &mut self,
        _stage: &str,
        _module: &ir::Module,
        _types: &TypeTable,
        _report: Option<&opt::OptReport>,
    ) {
    }

    /// The assembly was generated without error; `stack_usage` is the
    /// stack use of each function in it, for `-fstack-usage`.
    fn generated(&mut self, _stack_usage: &[arch::stack_usage::StackUsage]) -> io::Result<()> {
        Ok(())
    }
}

/// An observer that changes nothing.
pub struct Quiet;

impl Observer for Quiet {}

fn failed(what: &str) -> io::Error {
    io::Error::new(io::ErrorKind::InvalidData, what.to_string())
}

/// Compile preprocessed tokens to assembly text.
///
/// `Ok(None)` is an observer stopping early. Every diagnostic is reported
/// through [`diag`]; an `Err` means at least one was an error, or the parse
/// could not continue.
pub fn compile_tokens(
    mut preprocessed: Vec<Token>,
    strings: &StringTable,
    target: &Target,
    opts: &CodegenOptions,
    observer: &mut dyn Observer,
) -> io::Result<Option<String>> {
    // Create symbol table and type table BEFORE parsing
    // symbols are bound during parsing
    let mut symbols = SymbolTable::new();
    let mut types = TypeTable::new(target);

    let weak_names = token::preprocess::pragma_weak_names(&preprocessed);
    token::lexer::report_unterminated_literals(&preprocessed);
    let mut parser = parser_for(&mut preprocessed, strings, &mut symbols, &mut types);
    parser.set_library_call_policy(parse::LibraryCallPolicy {
        optimizing: opts.optimization.optimizes(),
        math_errno: opts.math_errno,
    });
    parser.set_cf_branch(opts.cf_protection.branch);
    parser.set_x86_isa(target.x86_isa);
    parser.set_strict_flex_arrays(opts.code.strict_flex_arrays);
    // A syntax error is reported where it is, like every other diagnostic:
    // its position may be in a header, and only `diag` knows which file a
    // position belongs to and which includes reached it.
    let ast = parser.parse_translation_unit().map_err(|e| {
        diag::error(e.pos, &e.message);
        failed("compilation failed")
    })?;

    // Check statement-level constraints on the parsed AST so `-fsyntax-only`
    // and AST dump modes reject invalid programs before lowering.
    parse::stmt_check::check_translation_unit(&ast, &symbols, &types, strings);

    // Check for semantic errors (e.g., undeclared identifiers) reported during parsing
    if diag::has_error() != 0 {
        return Err(failed("compilation failed"));
    }

    let stop = observer.stop_after();
    observer.parsed(&ast, strings, &types, &symbols)?;
    if stop == StopAfter::Parse {
        return Ok(None);
    }

    // Linearize to IR
    let mut module = ir::linearize::linearize(
        &ast,
        &symbols,
        &types,
        strings,
        target,
        ir::linearize::LinearizeOptions {
            debug: opts.debug,
            keep_debug_locals: opts.optimization.keep_debug_locals(opts.debug),
            trapping_math: opts.trapping_math,
            fp_rounding: opts.fp_rounding,
            exceptions: opts.exceptions,
            auto_var_init: opts.code.auto_var_init,
        },
    );
    if let Some(how) = opts.default_visibility {
        module.apply_default_visibility(how);
    }
    module.exports_interposable = opts.tls.shared_code && opts.semantic_interposition;
    module.apply_pragma_weak(&weak_names);

    // Check for errors during linearization (e.g., unsupported global initializers)
    if diag::has_error() != 0 {
        return Err(failed("compilation failed"));
    }

    observer.linearized(&module, strings, &types, &symbols);
    if stop == StopAfter::Linearize {
        return Ok(None);
    }

    // Set DWARF metadata. Every path it records goes through the debug
    // prefix map, as gcc's does: the compilation directory, the primary
    // source's name, and each `.file`.
    if opts.debug {
        module.typedefs = symbols
            .all_symbols()
            .iter()
            .filter(|s| s.scope_depth == 0 && s.is_typedef())
            .map(|s| (s.name, s.typ))
            .collect();
    }
    let map = opts.debug_prefix_map;
    module.source_name = Some(map.apply(opts.source_name).into_owned());
    module.comp_dir = std::env::current_dir()
        .ok()
        .map(|p| map.apply(&p.to_string_lossy()).into_owned());
    for file in module.source_files.paths.iter_mut() {
        if let Cow::Owned(mapped) = map.apply(file) {
            *file = mapped;
        }
    }

    observer.stage("post-linearize", &module, &types, None);
    ir::validate::verify(&module, ir::validate::Stage::Ssa, "linearization");

    // A `destructor` on Mach-O is an `atexit` registration rather than a
    // table entry; see `ir::mach_o_dtors`. Runs before mapping so the calls it
    // synthesizes are classified with every other call.
    ir::mach_o_dtors::register_destructors_with_atexit(
        &mut module,
        &types,
        target,
        target.os == target::Os::MacOS,
    );

    // Expand thread-local accesses for the dynamic TLS model. Must run before
    // `optimize_module`, because register allocation is downstream of it and
    // has to see the address computation -- see `ir::tls`. The backend below
    // is given the same `TlsPolicy`, so the pass and the backend agree on
    // the model.
    ir::tls::expand_dynamic_tls(&mut module, target, opts.tls, &types);

    observer.stage("post-tls", &module, &types, None);
    ir::validate::verify(&module, ir::validate::Stage::Ssa, "tls expansion");

    // Optimize IR. Called even at -O0, where it runs `always_inline`
    // inlining, small constant `memcpy`/`memset`/`memmove` expansion,
    // unoptimized `__builtin_dynamic_object_size` folding, asm immediate and
    // pinned-register resolution, and post-opt diagnostics. `__int128`, libm,
    // binary128, and `_Float16` stay as ordinary SSA opcodes through
    // optimization so constant folding, instcombine, SCCP, and VRP can
    // simplify them.
    let report = opt::optimize_module(&mut module, &types, opts.optimization, target);

    ir::validate::verify(&module, ir::validate::Stage::Ssa, "optimization");
    observer.stage("optimized-ssa", &module, &types, Some(&report));
    if stop == StopAfter::OptimizedSsa {
        return Ok(None);
    }

    // Unified target legalization pass: lowers `__int128`, libm fallbacks,
    // IEEE binary128, and software `_Float16` to a fixpoint, then verifies
    // that no illegal opcode/width survives into instruction selection.
    arch::mapping::run_mapping(&mut module, &types, target);
    arch::mapping::verify_mapped(&module, &types, target);
    observer.stage("post-mapping", &module, &types, None);
    // `-pg`'s call, after the inliner, so a body inlined into another is
    // counted as the function it now is.
    if let Some(profiling) = opts.profiling {
        arch::mapping::call_profiler(&mut module, &types, target, profiling);
    }
    ir::validate::verify(&module, ir::validate::Stage::Ssa, "target mapping");

    // `-mno-sse` and its kin: what survived optimization may need no
    // register the ISA lacks.
    if target.arch == crate::target::Arch::X86_64 {
        arch::x86_64::fp_regs::check(&module, &types, target);
        if diag::has_error() != 0 {
            return Err(failed("compilation failed"));
        }
    }

    observer.stage("post-opt", &module, &types, Some(&report));
    if stop == StopAfter::Mapping {
        return Ok(None);
    }

    // Lower IR (phi elimination, etc.)
    ir::lower::lower_module(&mut module);

    observer.stage("post-lower", &module, &types, None);
    if stop == StopAfter::Lower {
        return Ok(None);
    }

    // Generate assembly. `opts.tls` selects the TLS model and nothing else.
    // `-fPIC` asks for code that can live in a shared object, which is
    // exactly what Local Exec cannot satisfy, while `-fPIE` and the PIE
    // default do not, because a PIE executable still resolves its own
    // thread-locals at link time. gcc draws the line in the same place.
    let mut codegen = arch::codegen::create_codegen(
        target.clone(),
        arch::codegen::CodegenOptions {
            cfi: opts.cfi,
            pic: opts.pic,
            tls: opts.tls,
            verbose_asm: opts.verbose_asm,
            cf_protection: opts.cf_protection,
            stack_clash: opts.stack_clash,
            stack_protector: opts.stack_protector,
            profiling: opts.profiling,
            optimizing: opts.optimization.optimizes(),
            layout: opts.layout,
            shape: opts.code.shape,
        },
    );
    let asm = codegen.generate(&module, &types, strings);

    // Codegen can diagnose too. Inline asm is the case that reaches here: a
    // constraint's register class is only confronted with the operand's actual
    // location once registers are allocated, so "memory input 0 is not
    // directly addressable" cannot be raised any earlier. Without this
    // checkpoint the error would be printed and the broken object written
    // anyway.
    if diag::has_error() != 0 {
        return Err(failed("compilation failed"));
    }
    observer.generated(codegen.stack_usage())?;

    Ok(Some(asm))
}
