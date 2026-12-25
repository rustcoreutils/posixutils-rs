//
// Copyright (c) 2025-2026 Jeff Garzik
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//
// cflow - generate a C-language flowgraph
//
// POSIX cflow utility: analyzes C source files and builds a graph
// charting the external references (function call relationships).
//

use clap::Parser;
use gettextrs::gettext;
use posixutils_cc::parse::ast::{ExprKind, ExternalDecl, Stmt};
use posixutils_cc::parse::Parser as CParser;
use posixutils_cc::ppargs;
use posixutils_cc::strings::StringTable;
use posixutils_cc::symbol::SymbolTable;
use posixutils_cc::target::Target;
use posixutils_cc::token::{
    preprocess_asm_file, preprocess_collecting, PreprocessConfig, StreamTable, Tokenizer,
};
use posixutils_cc::types::{TypeKind, TypeTable};
use std::collections::{HashMap, HashSet};
use std::fs::File;
use std::io::{self, BufReader, Read};
use std::path::Path;
use std::process::ExitCode;

// CLI

#[derive(Parser)]
#[command(version, about = gettext("cflow - generate a C-language flowgraph"))]
struct Args {
    /// Reverse the caller:callee relationship
    #[arg(short = 'r', long, help = gettext("Print inverted listing showing callers of each function"))]
    reverse: bool,

    /// Depth cutoff for the flowgraph.
    ///
    /// Signed, and hyphen values are allowed, so that a negative argument can be
    /// recognized and ignored rather than rejected: POSIX says "attempts to set
    /// the cut-off depth to a non-positive integer shall be ignored".
    #[arg(short = 'd', long, allow_hyphen_values = true,
          help = gettext("Cut off flowgraph at specified depth"))]
    depth: Option<i64>,

    /// Include additional symbols (x=data symbols, _=underscore names)
    #[arg(short = 'i', allow_hyphen_values = true, action = clap::ArgAction::Append, help = gettext("Include additional symbols: x=data, _=underscore names"))]
    include: Vec<String>,

    #[arg(short = 'D', allow_hyphen_values = true, action = clap::ArgAction::Append, help = gettext("Preprocessor defines"))]
    defines: Vec<String>,

    #[arg(short = 'I', allow_hyphen_values = true, action = clap::ArgAction::Append, help = gettext("Include paths"))]
    include_paths: Vec<String>,

    #[arg(short = 'U', allow_hyphen_values = true, action = clap::ArgAction::Append, help = gettext("Undefine macros"))]
    undefines: Vec<String>,

    #[arg(required = true, help = gettext("Input files"))]
    files: Vec<String>,
}

// Function Definition Info

/// What kind of global a graph node describes.
///
/// POSIX STDOUT formats the two differently: a function's definition is written
/// as an abstract declaration ending in `()`, e.g. `f: int(), <file.c 13>`,
/// whereas a data symbol has no parameter list, e.g. `i: int, <file.c 1>`.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum NodeKind {
    Function,
    Data,
}

/// Information about a global definition
#[derive(Debug, Clone)]
struct FunctionInfo {
    /// Symbol name
    name: String,
    /// The `<definition>` field of the POSIX output format, precomputed.
    ///
    /// For C source this is an abstract declaration plus the source location,
    /// e.g. `int(), <file.c 13>` for a function or `int, <file.c 1>` for data.
    /// For a symbol recovered from an object file the spec instead calls for
    /// "the filename and location counter under which the symbol appeared",
    /// e.g. `<file.o text>`.
    definition: String,
    /// Globals referenced by this one (callees, plus data symbols under -i x)
    calls: Vec<String>,
    /// Whether this is a function or a data object
    kind: NodeKind,
}

impl FunctionInfo {
    fn from_source(
        name: String,
        type_str: &str,
        file: &str,
        line: u32,
        calls: Vec<String>,
        kind: NodeKind,
    ) -> Self {
        let definition = match kind {
            NodeKind::Function => format!("{}(), <{} {}>", type_str, file, line),
            NodeKind::Data => format!("{}, <{} {}>", type_str, file, line),
        };
        Self {
            name,
            definition,
            calls,
            kind,
        }
    }
}

/// Global call graph
struct CallGraph {
    /// Definitions: name -> info
    functions: HashMap<String, FunctionInfo>,
    /// All known names (defined or referenced)
    all_names: HashSet<String>,
    /// Include external and static data symbols (-i x)
    include_data: bool,
    /// Include underscore names
    include_underscore: bool,
}

impl CallGraph {
    fn new(include_data: bool, include_underscore: bool) -> Self {
        Self {
            functions: HashMap::new(),
            all_names: HashSet::new(),
            include_data,
            include_underscore,
        }
    }

    fn should_include(&self, name: &str) -> bool {
        self.include_underscore || !name.starts_with('_')
    }

    fn add_function(&mut self, info: FunctionInfo) {
        if self.should_include(&info.name) {
            self.all_names.insert(info.name.clone());
            for call in &info.calls {
                self.all_names.insert(call.clone());
            }
            self.functions.insert(info.name.clone(), info);
        }
    }

    /// Get root functions (not called by any other function).
    ///
    /// Data symbols are never roots: they are leaves of the flowgraph, reached
    /// through the functions that reference them.
    fn get_roots(&self) -> Vec<String> {
        let called: HashSet<_> = self
            .functions
            .values()
            .flat_map(|f| f.calls.iter())
            .cloned()
            .collect();

        let mut roots: Vec<_> = self
            .functions
            .values()
            .filter(|info| info.kind == NodeKind::Function && !called.contains(&info.name))
            .map(|info| info.name.clone())
            .collect();
        roots.sort();
        roots
    }

    /// Get callers of a function (for reverse mode).
    ///
    /// POSIX ENVIRONMENT VARIABLES: LC_COLLATE determines the ordering of the
    /// output when -r is used.
    fn get_callers(&self, name: &str) -> Vec<String> {
        let mut callers: Vec<_> = self
            .functions
            .iter()
            .filter(|(_, info)| info.calls.contains(&name.to_string()))
            .map(|(caller, _)| caller.clone())
            .collect();
        callers.sort_by(|a, b| plib::locale::strcoll(a, b));
        callers
    }
}

// AST Walking

/// Walk a statement exhaustively to find function calls.
fn extract_calls_from_stmt(
    stmt: &Stmt,
    strings: &StringTable,
    symbols: &SymbolTable,
    calls: &mut Vec<String>,
) {
    stmt.walk_exprs(&mut |expr| {
        if let ExprKind::Call { func, .. } = &expr.kind {
            if let ExprKind::Ident(symbol_id) = &func.kind {
                let callee = strings.get(symbols.get(*symbol_id).name).to_string();
                if !calls.contains(&callee) {
                    calls.push(callee);
                }
            }
        }
    });
}

/// Collect identifier references appearing anywhere in a statement.
///
/// Used for `-i x`: a data symbol is reached through an ordinary identifier
/// reference, not a call, so the call-collecting walk above never sees it.
fn extract_idents_from_stmt(
    stmt: &Stmt,
    strings: &StringTable,
    symbols: &SymbolTable,
    out: &mut Vec<String>,
) {
    stmt.walk_exprs(&mut |expr| {
        if let ExprKind::Ident(symbol_id) = &expr.kind {
            let name = strings.get(symbols.get(*symbol_id).name).to_string();
            if !out.contains(&name) {
                out.push(name);
            }
        }
    });
}

/// Resolve the line on which a definition's *name* appears.
///
/// `FunctionDef::pos` points at the start of the external declaration, which is
/// the type-specifier line. When the return type sits on its own line — the
/// style used by the spec's own EXAMPLE — that is one line above the declarator.
/// POSIX shows the declarator's line, so scan forward from the declaration start
/// for the first line on which the name occurs as an identifier.
fn declarator_line(lines: &[&str], start_line: u32, name: &str) -> u32 {
    if start_line == 0 {
        return start_line;
    }
    let first = (start_line as usize).saturating_sub(1);
    // A declarator cannot be far from its declaration start; bound the scan so a
    // stray later occurrence of the name can never be picked up.
    for (offset, line) in lines.iter().skip(first).take(8).enumerate() {
        let code = match line.find("//") {
            Some(i) => &line[..i],
            None => line,
        };
        let hit = code
            .split(|c: char| !(c.is_alphanumeric() || c == '_'))
            .any(|t| t == name);
        if hit {
            return start_line + offset as u32;
        }
    }
    start_line
}

// Generated Inputs (lex / yacc / assembler)

/// A file produced from an operand -- C source from a `.l` or `.y`, an object
/// from a `.s` or `.S` -- plus the temporary directory holding it (dropped,
/// and so cleaned up, when this goes out of scope).
struct Generated {
    _dir: plib::tmp::TempDir,
    path: String,
}

impl Generated {
    fn path(&self) -> &str {
        &self.path
    }
}

/// Run `lex` or `yacc` over an operand and return the C source it produces.
///
/// POSIX OPERANDS: "Filenames suffixed by .l shall be taken to be lex input,
/// .y as yacc input ... Such files shall be processed as appropriate."
/// APPLICATION USAGE adds that feeding cflow the *generated* C confuses it
/// because of the reordered `#line` directives, which is precisely why the
/// grammar itself is the operand.
fn generate_from_grammar(file: &str, ext: &str) -> io::Result<Generated> {
    use std::process::Command;

    let dir = plib::tmp::TempDir::new()?;
    let absolute = std::fs::canonicalize(file)?;

    let (tool, output_name) = match ext {
        "l" => ("lex", "lex.yy.c"),
        _ => ("yacc", "y.tab.c"),
    };

    let mut cmd = Command::new(tool);
    cmd.current_dir(dir.path());
    if tool == "yacc" {
        // Fixes the output prefix, so the generated file is y.tab.c.
        cmd.arg("-b").arg("y");
    }
    cmd.arg(&absolute);

    let output = cmd.output().map_err(|e| {
        io::Error::new(
            e.kind(),
            format!(
                "{}: {}: {}",
                gettext("cannot run"),
                tool,
                plib::diag::io_error_text(&e)
            ),
        )
    })?;

    if !output.status.success() {
        // Surface the generator's own diagnostics.
        let stderr = String::from_utf8_lossy(&output.stderr);
        for line in stderr.lines() {
            plib::diag::error(line);
        }
        return Err(io::Error::other(format!("{} {}", tool, gettext("failed"))));
    }

    let generated = dir.path().join(output_name);
    if !generated.exists() {
        return Err(io::Error::other(format!(
            "{} {} {}",
            tool,
            gettext("produced no output file"),
            output_name
        )));
    }

    let path = generated.to_string_lossy().into_owned();
    Ok(Generated { _dir: dir, path })
}

/// Assemble a `.s` (or an already-preprocessed `.S`) into a temporary object.
///
/// DESCRIPTION: cflow "shall analyze a collection of object files or assembler,
/// C-language, lex, or yacc source files". Assembling reuses the whole object
/// path rather than teaching this tool a second symbol reader, which is what
/// OPERANDS allows for: files suffixed `.s` "may have more limited information
/// extracted from them" than C source gives.
///
/// `display` names the operand. It differs from `source` only for a `.S`, whose
/// operand has already been preprocessed into a temporary; the assembler
/// reports against the file it was handed, so those diagnostics are rewritten
/// to name the operand instead.
fn assemble_to_object(source: &str, display: &str) -> io::Result<Generated> {
    use std::process::Command;

    let dir = plib::tmp::TempDir::new()?;
    let object = dir.path().join("a.o");

    // No `current_dir` here, unlike the grammar generators: `-o` names the
    // output, so the operand can be passed through as written and `as` reports
    // against the path the user typed.
    let output = Command::new("as")
        .arg("-o")
        .arg(&object)
        .arg(source)
        .output()
        .map_err(|e| {
            io::Error::new(
                e.kind(),
                format!(
                    "{}: as: {}",
                    gettext("cannot run"),
                    plib::diag::io_error_text(&e)
                ),
            )
        })?;

    if !output.status.success() {
        // Surface the assembler's own diagnostics.
        let stderr = String::from_utf8_lossy(&output.stderr);
        for line in stderr.lines() {
            plib::diag::error(&line.replace(source, display));
        }
        return Err(io::Error::other(format!("as {}", gettext("failed"))));
    }

    if !object.exists() {
        return Err(io::Error::other(format!(
            "as {}",
            gettext("produced no output file")
        )));
    }

    let path = object.to_string_lossy().into_owned();
    Ok(Generated { _dir: dir, path })
}

/// Preprocess a `.S` operand into a temporary `.s`.
///
/// POSIX cflow, OPERANDS, names only `.s`; `.S` is the GCC convention for
/// assembler that must go through the preprocessor first, and c17 accepts it,
/// so cflow reads the same files the compiler does. The preprocessor settings
/// match what [`process_file`] chooses for C source, `-D`/`-U`/`-I` included.
fn preprocess_assembler(
    file: &str,
    args: &Args,
    defines: &[String],
    undefines: &[String],
) -> io::Result<Generated> {
    let dir = plib::tmp::TempDir::new()?;
    let content = std::fs::read(file)?;
    let target = Target::host();

    let config = PreprocessConfig {
        defines,
        undefines,
        include_paths: &args.include_paths,
        search: Default::default(),
        no_std_inc: false,
        // Not a compiler: nothing here optimizes, so nothing claims to.
        optimization: Default::default(),
        position: Default::default(),
        isa: Default::default(),
        cf_protection: Default::default(),
        exceptions: false,
        // What a compile would write, which the assembly may test.
        cfi: Default::default(),
        macro_prefix_map: Default::default(),
        collect_dependencies: false,
        pre_includes: &[],
        imacros: &[],
        undef: false,
        comments: Default::default(),
        ..Default::default()
    };
    // A #error or a missing include makes the remaining bytes not worth
    // assembling: `as` would bury the real diagnostic under syntax errors.
    let preprocessed = preprocess_asm_file(&content, &target, file, &config)
        .map_err(|e| io::Error::other(e.to_string()))?;

    let out = dir.path().join("a.s");
    std::fs::write(&out, &preprocessed.text)?;

    let path = out.to_string_lossy().into_owned();
    Ok(Generated { _dir: dir, path })
}

// Object File Processing

/// Map a section name to the "location counter" POSIX asks for.
///
/// STDOUT: "Definitions extracted from object files indicate the filename and
/// location counter under which the symbol appeared (for example, `text`)."
/// The historical counters are `text`, `data`, and `bss`, which is what the
/// leading dot/underscore is stripped down to here.
fn location_counter(section: &str) -> String {
    let s = section
        .trim_start_matches('.')
        .trim_start_matches("__")
        .trim_start_matches('_');
    match s.split('.').next().unwrap_or(s) {
        "" => "text".to_string(),
        other => other.to_string(),
    }
}

/// Analyze an object file (or shared library) and add its symbols to the graph.
///
/// Object files carry no source positions, so definitions are reported as the
/// filename plus location counter. Call edges are recovered from relocations:
/// a relocation at offset X of a text section is attributed to the function
/// symbol with the greatest address <= X in that section.
fn process_object_file(path: &str, graph: &mut CallGraph, buffer: &[u8]) -> io::Result<()> {
    use object::{BinaryFormat, Object, ObjectSection, ObjectSymbol, RelocationTarget, SymbolKind};

    let obj = object::File::parse(buffer)
        .map_err(|e| io::Error::new(io::ErrorKind::InvalidData, e.to_string()))?;

    // Mach-O prefixes every C symbol with an underscore, so the object-level
    // spelling of `main` is `_main`. Two things follow:
    //
    //   * that prefix is an ABI artifact, not part of the C name, so it must be
    //     stripped before the name is matched, displayed, or run past the -i _
    //     filter (which is about C names that begin with an underscore -- without
    //     this, every function on macOS would be filtered out by default); and
    //   * a Mach-O symbol *without* the prefix is therefore an assembler-local
    //     label (`ltmp0`, `L_.str`), not a program symbol.
    //
    // ELF has no such prefix; its assembler-local labels are spelled `.L…`.
    let macho = obj.format() == BinaryFormat::MachO;
    let program_name = |raw: &str| -> Option<String> {
        if macho {
            raw.strip_prefix('_').map(String::from)
        } else if raw.starts_with(".L") {
            None
        } else {
            Some(raw.to_string())
        }
    };

    // Defined symbols, grouped by section, sorted by address so a relocation
    // offset can be attributed to its enclosing function.
    let mut per_section: HashMap<usize, Vec<(u64, String)>> = HashMap::new();
    let mut defined: Vec<(String, NodeKind, String)> = Vec::new();

    for sym in obj.symbols() {
        let Ok(raw) = sym.name() else { continue };
        if raw.is_empty() || !sym.is_definition() {
            continue;
        }
        let Some(name) = program_name(raw) else {
            continue;
        };
        let name = name.as_str();
        let Some(sec_idx) = sym.section_index() else {
            continue;
        };
        let sec_name = obj
            .section_by_index(sec_idx)
            .ok()
            .and_then(|s| s.name().ok().map(String::from))
            .unwrap_or_default();
        let counter = location_counter(&sec_name);

        let kind = match sym.kind() {
            SymbolKind::Text => NodeKind::Function,
            SymbolKind::Data => NodeKind::Data,
            _ => continue,
        };

        if kind == NodeKind::Function {
            per_section
                .entry(sec_idx.0)
                .or_default()
                .push((sym.address(), name.to_string()));
        }
        defined.push((name.to_string(), kind, counter));
    }

    for syms in per_section.values_mut() {
        syms.sort_by_key(|(addr, _)| *addr);
    }

    // Relocations -> call edges.
    let mut calls: HashMap<String, Vec<String>> = HashMap::new();
    for section in obj.sections() {
        let Some(syms) = per_section.get(&section.index().0) else {
            continue;
        };
        let base = section.address();
        for (offset, reloc) in section.relocations() {
            let RelocationTarget::Symbol(sym_idx) = reloc.target() else {
                continue;
            };
            let Ok(target) = obj.symbol_by_index(sym_idx) else {
                continue;
            };
            let Ok(target_raw) = target.name() else {
                continue;
            };
            let Some(target_name) = program_name(target_raw) else {
                continue;
            };
            if target_name.is_empty() {
                continue;
            }
            // Enclosing function: greatest address <= the relocation site.
            let site = base + offset;
            let Some((_, caller)) = syms.iter().rev().find(|(addr, _)| *addr <= site) else {
                continue;
            };
            if *caller == target_name {
                continue;
            }
            let entry = calls.entry(caller.clone()).or_default();
            if !entry.contains(&target_name) {
                entry.push(target_name);
            }
        }
    }

    for (name, kind, counter) in defined {
        if kind == NodeKind::Data && !graph.include_data {
            continue;
        }
        let edges = calls.remove(&name).unwrap_or_default();
        let edges: Vec<String> = edges
            .into_iter()
            .filter(|c| graph.should_include(c))
            .collect();
        graph.add_function(FunctionInfo {
            definition: format!("<{} {}>", path, counter),
            name,
            calls: edges,
            kind,
        });
    }

    Ok(())
}

/// Read an object file and fold its symbols into the graph, reporting failures.
///
/// `path` is what to open; `display` is the operand it came from. They differ
/// when the object was assembled from a `.s`/`.S` operand into a temporary, and
/// it is `display` that reaches the output, so a definition reads
/// `<foo.s text>` rather than naming a temporary the user never saw.
fn analyze_object(path: &str, display: &str, graph: &mut CallGraph) {
    match std::fs::read(path) {
        Ok(buffer) => {
            if let Err(e) = process_object_file(display, graph, &buffer) {
                plib::diag::error(&format!("{}: {}", display, plib::diag::io_error_text(&e)));
            }
        }
        Err(e) => plib::diag::error(&format!("{}: {}", display, plib::diag::io_error_text(&e))),
    }
}

// File Processing

fn process_file(
    path: &str,
    display: &str,
    streams: &mut StreamTable,
    graph: &mut CallGraph,
    defines: &[String],
    undefines: &[String],
    include_paths: &[String],
) -> io::Result<()> {
    // Read file content
    let file = File::open(path)?;
    let mut reader = BufReader::new(file);
    let mut buffer = Vec::new();
    reader.read_to_end(&mut buffer)?;

    // Register the stream under the operand the user named, not `path`. For a
    // `.l`/`.y` operand those differ: `path` is a generated temporary that is
    // deleted when the run ends, so naming it in a diagnostic tells the reader
    // nothing. Every diagnostic routed through `diag` — not just the parse
    // error handled below — resolves its filename through this registration.
    let stream_id = streams.add(display.to_string());

    // Create string table for identifier interning
    let mut strings = StringTable::new();

    // A .i operand is already the output of `c17 -E`; POSIX (via c17's OPERANDS
    // section) says "the processing already performed by c17 -E when the file
    // was produced shall not be repeated".
    //
    // Skipping the preprocessor outright, which is what this did, does not
    // achieve that -- it breaks it. Real `-E` output is built out of
    // `# N "file"` linemarkers, and the parser has no `#` of its own, so the
    // first one was a syntax error and `cflow` rejected every preprocessed
    // file it was given. The preprocessor's own `.i` mode is what skips the
    // right things: it keeps consuming linemarkers and pragmas while running
    // no macro expansion, no conditionals and no includes.
    let already_preprocessed = Path::new(path)
        .extension()
        .and_then(|s| s.to_str())
        .map(|e| e == "i")
        .unwrap_or(false);

    // Tokenize. Translation phase 2 has already run on a .i, like phase 1.
    let buffer = posixutils_cc::token::strip_bom(&buffer);
    let tokens = {
        let mut tokenizer = Tokenizer::new(buffer, stream_id, &mut strings);
        if already_preprocessed {
            tokenizer = tokenizer.without_splicing();
        }
        tokenizer.tokenize()
    };

    let target = Target::host();
    let (preprocessed, _) = preprocess_collecting(
        tokens,
        &target,
        &mut strings,
        path,
        &PreprocessConfig {
            search: Default::default(),
            defines,
            undefines,
            include_paths,
            no_std_inc: false,
            no_builtin_inc: false,
            trigraphs: false,
            preprocessed: already_preprocessed,
            // Not a compiler: nothing here optimizes, so nothing claims to.
            optimization: Default::default(),
            position: Default::default(),
            isa: Default::default(),
            // Whatever else the driver grows, this tool wants none of it.
            ..Default::default()
        },
    );

    // Create symbol table and type table
    let mut symbols = SymbolTable::new();
    let mut types = TypeTable::new(&target);

    // Parse
    // Strip the pragma markers the preprocessor leaves in the stream. This
    // tool computes no layout, but the markers are not C tokens and the
    // parser must not meet them.
    let mut preprocessed = preprocessed;
    let pack_directives =
        posixutils_cc::token::preprocess::extract_pragma_directives(&mut preprocessed);
    let mut parser = CParser::new(
        &preprocessed,
        &strings,
        &mut symbols,
        &mut types,
        pack_directives,
    );
    let ast = match parser.parse_translation_unit() {
        Ok(ast) => ast,
        Err(e) => {
            // Report against the operand the user named. For a .l/.y operand
            // `path` is the generated temporary file, which is deleted when the
            // run ends and so is useless to the reader.
            plib::diag::error(&format!("{}: {}: {}", display, gettext("parse error"), e));
            return Ok(());
        }
    };

    // Source text, used to resolve declarator lines (see `declarator_line`).
    let text = String::from_utf8_lossy(buffer);
    let lines: Vec<&str> = text.lines().collect();

    // Where an object is defined, as the linemarkers say rather than as the
    // operand's own text says. For a `.i` these differ: the definitions came
    // from the `.c` the marker names, and reporting them against the
    // preprocessed file names a place the reader cannot go look.
    //
    // The declarator refinement only applies when the two agree, because it
    // scans `lines`, which is the operand's physical text; against a remapped
    // line that would be the wrong line of the wrong file.
    let locate = |pos: posixutils_cc::diag::Position, name: &str| -> (String, u32) {
        let (file, line, _) = posixutils_cc::diag::effective_position(pos);
        if file == display {
            (file, declarator_line(&lines, line, name))
        } else {
            (file, line)
        }
    };

    // Pass 1: file-scope data objects. Needed both as graph nodes (under -i x)
    // and as the set that tells pass 2 which identifier references are data.
    let mut data_symbols: HashMap<String, FunctionInfo> = HashMap::new();
    for item in &ast.items {
        if let ExternalDecl::Declaration(decl) = item {
            for d in &decl.declarators {
                let sym = symbols.get(d.symbol);
                if sym.is_typedef() {
                    continue;
                }
                let typ = types.get(d.typ);
                // Functions declared (not defined) are not data.
                if typ.kind == TypeKind::Function {
                    continue;
                }
                let name = strings.get(sym.name).to_string();
                let (file, line) = locate(d.pos, &name);
                data_symbols.insert(
                    name.clone(),
                    FunctionInfo::from_source(
                        name,
                        &types.format_type(d.typ, Some(&strings)),
                        &file,
                        line,
                        Vec::new(),
                        NodeKind::Data,
                    ),
                );
            }
        }
    }

    // Pass 2: function definitions and what they reference.
    for item in &ast.items {
        if let ExternalDecl::FunctionDef(func) = item {
            let name = strings.get(func.name).to_string();
            let return_type = types.format_type(func.return_type, Some(&strings));
            let (file, line) = locate(func.pos, &name);

            let mut calls = Vec::new();
            extract_calls_from_stmt(&func.body, &strings, &symbols, &mut calls);

            // Data references come after calls, matching the ordering of the
            // spec's worked EXAMPLE (callee `h` before data `i`).
            if graph.include_data {
                let mut idents = Vec::new();
                extract_idents_from_stmt(&func.body, &strings, &symbols, &mut idents);
                for ident in idents {
                    if data_symbols.contains_key(&ident) && !calls.contains(&ident) {
                        calls.push(ident);
                    }
                }
            }

            // Filter calls based on include options (e.g., underscore names)
            calls.retain(|c| graph.should_include(c));

            graph.add_function(FunctionInfo::from_source(
                name,
                &return_type,
                &file,
                line,
                calls,
                NodeKind::Function,
            ));
        }
    }

    // Register the data symbols themselves so their definitions can be printed.
    if graph.include_data {
        for info in data_symbols.into_values() {
            graph.add_function(info);
        }
    }

    Ok(())
}

// Output

/// Print flowgraph starting from a root function
fn print_flowgraph(
    graph: &CallGraph,
    name: &str,
    depth: usize,
    max_depth: Option<usize>,
    visited: &mut HashSet<String>,
    ref_num: &mut u32,
    printed_refs: &mut HashMap<String, u32>,
) {
    // Check depth limit
    if let Some(max) = max_depth {
        if depth > max {
            return;
        }
    }

    let indent = "    ".repeat(depth);
    *ref_num += 1;
    let my_ref = *ref_num;

    if let Some(info) = graph.functions.get(name) {
        // Already printed: POSIX STDOUT says "subsequent references to that name
        // contain only the reference number of the line where the definition can
        // be found", in the same "%d %s:%s" shape as every other line.
        if let Some(prev_ref) = printed_refs.get(name) {
            println!("{}{} {}: {}", my_ref, indent, name, prev_ref);
            return;
        }

        printed_refs.insert(name.to_string(), my_ref);

        // Print the definition
        println!("{}{} {}: {}", my_ref, indent, name, info.definition);

        // Avoid infinite recursion
        if visited.contains(name) {
            return;
        }
        visited.insert(name.to_string());

        // Print callees
        for callee in &info.calls {
            print_flowgraph(
                graph,
                callee,
                depth + 1,
                max_depth,
                visited,
                ref_num,
                printed_refs,
            );
        }

        visited.remove(name);
    } else {
        // Undefined function
        println!("{}{} {}: <>", my_ref, indent, name);
    }
}

/// Print reverse flowgraph (callers of each function).
///
/// POSIX -r: "The listing shall also be sorted in lexicographical order by"
/// name, and LC_COLLATE determines that ordering.
fn print_reverse_flowgraph(graph: &CallGraph) {
    let mut all_names: Vec<_> = graph.all_names.iter().cloned().collect();
    all_names.sort_by(|a, b| plib::locale::strcoll(a, b));

    let mut ref_num: u32 = 0;

    for name in all_names {
        ref_num += 1;

        match graph.functions.get(&name) {
            Some(info) => println!("{} {}: {}", ref_num, name, info.definition),
            None => println!("{} {}: <>", ref_num, name),
        }

        // Print callers
        for caller in graph.get_callers(&name) {
            ref_num += 1;
            if let Some(info) = graph.functions.get(&caller) {
                println!("{}     {}: {}", ref_num, caller, info.definition);
            }
        }
    }
}

// Main

fn main() -> ExitCode {
    plib::diag::init_locale("cflow");

    let args = plib::optarg::parse::<Args>();

    // -D/-U are order-significant for this utility (unlike c17, where -U
    // always wins). clap collects each flag into its own list, losing the
    // interleaving, so rescan the raw argument vector and replay it.
    let (defines, undefines) = ppargs::resolve(&ppargs::scan(std::env::args()));

    // Parse include options. POSIX defines exactly two values for -i.
    for incl in &args.include {
        if incl != "x" && incl != "_" {
            plib::diag::error(&format!(
                "{}: {}",
                incl,
                gettext("invalid -i argument (expected 'x' or '_')")
            ));
            return ExitCode::from(1);
        }
    }
    let include_data = args.include.iter().any(|s| s == "x");
    let include_underscore = args.include.iter().any(|s| s == "_");

    // "Attempts to set the cut-off depth to a non-positive integer shall be
    // ignored" -- i.e. behave as if -d had not been given at all.
    let max_depth: Option<usize> = args.depth.filter(|d| *d > 0).map(|d| d as usize);

    // Build call graph
    let mut graph = CallGraph::new(include_data, include_underscore);
    let mut streams = StreamTable::new();

    for file in &args.files {
        let ext = Path::new(file)
            .extension()
            .and_then(|s| s.to_str())
            .unwrap_or("");

        match ext {
            "c" | "h" | "i" => {
                if let Err(e) = process_file(
                    file,
                    file,
                    &mut streams,
                    &mut graph,
                    &defines,
                    &undefines,
                    &args.include_paths,
                ) {
                    plib::diag::error(&format!("{}: {}", file, plib::diag::io_error_text(&e)));
                }
            }
            // POSIX OPERANDS: ".l shall be taken to be lex input, .y as yacc
            // input ... such files shall be processed as appropriate". Generate
            // the C source first rather than parsing the grammar as if it were C.
            "l" | "y" => match generate_from_grammar(file, ext) {
                Ok(generated) => {
                    // Report against the operand the user named, not the
                    // temporary file the generator produced.
                    if let Err(e) = process_file(
                        generated.path(),
                        file,
                        &mut streams,
                        &mut graph,
                        &defines,
                        &undefines,
                        &args.include_paths,
                    ) {
                        plib::diag::error(&format!("{}: {}", file, plib::diag::io_error_text(&e)));
                    }
                }
                Err(e) => {
                    plib::diag::error(&format!("{}: {}", file, plib::diag::io_error_text(&e)))
                }
            },
            // POSIX DESCRIPTION requires assembler source to be analyzed, and
            // OPERANDS grants it latitude: a `.s` "may have more limited
            // information extracted". Assembling and reading the object is
            // exactly that -- an intra-section call to a file-local symbol
            // leaves no relocation, so it contributes no edge.
            "s" => match assemble_to_object(file, file) {
                Ok(object) => analyze_object(object.path(), file, &mut graph),
                Err(e) => {
                    plib::diag::error(&format!("{}: {}", file, plib::diag::io_error_text(&e)))
                }
            },
            // `.S` is preprocessed assembler: the GCC convention, not a POSIX
            // suffix, and accepted because c17 accepts it.
            "S" => {
                let assembled = preprocess_assembler(file, &args, &defines, &undefines)
                    // The assembler must run while `pp` is still alive: its
                    // temporary directory is what holds the preprocessed
                    // source, and dropping it takes the file with it.
                    .and_then(|pp| assemble_to_object(pp.path(), file));
                match assembled {
                    Ok(object) => analyze_object(object.path(), file, &mut graph),
                    Err(e) => {
                        plib::diag::error(&format!("{}: {}", file, plib::diag::io_error_text(&e)))
                    }
                }
            }
            // Object files, archives and shared libraries. DESCRIPTION requires
            // cflow to analyze "a collection of object files or assembler,
            // C-language, lex, or yacc source files".
            _ => analyze_object(file, file, &mut graph),
        }
    }

    // Output flowgraph
    if args.reverse {
        print_reverse_flowgraph(&graph);
    } else {
        let roots = graph.get_roots();
        let mut ref_num: u32 = 0;
        let mut printed_refs = HashMap::new();

        for root in roots {
            let mut visited = HashSet::new();
            print_flowgraph(
                &graph,
                &root,
                0,
                max_depth,
                &mut visited,
                &mut ref_num,
                &mut printed_refs,
            );
        }
    }

    posixutils_cc::tools::exit_code()
}
