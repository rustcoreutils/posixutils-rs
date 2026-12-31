//
// Copyright (c) 2025-2026 Jeff Garzik
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//
// C Preprocessor
// Implements C99 preprocessing directives and macro expansion
//
// Main API: preprocess(tokens, target, idents) -> preprocessed_tokens
//

use std::collections::{HashMap, HashSet};
use std::fs;
use std::path::{Path, PathBuf};
use std::time::SystemTime;

use super::cursor::{Provenance, TokenCursor};
use super::lexer::{
    decode_string_spelling, escape_c_string, literal_payload, payload_bytes, payload_text,
    show_token, write_token, FileChange, IdentTable, LexerMode, Position, Punctuator, SpecialToken,
    Spelling, Token, TokenType, TokenValue, Tokenizer,
};
use super::literal;
use crate::arch;
use crate::builtin_headers;
use crate::diag;
use crate::os;
use crate::prefix_map::PrefixMap;
use crate::strings::StringId;
use crate::target::ByteOrder;
use crate::target::{IntType, Target, STDC_VERSION};
use gettextrs::gettext;

#[path = "preprocess_directive.rs"]
mod directive;

#[path = "preprocess_macro.rs"]
mod macros;

// `macro_redefinition_conflict` and the tests reach this by name.
use macros::replacement_lists_identical;

const DEFAULT_MACRO_CAPACITY: usize = 32;
const DEFAULT_COND_STACK_CAPACITY: usize = 8;
const DEFAULT_INCLUDE_PATH_CAPACITY: usize = 8;
const DEFAULT_INCLUDE_TRACK_CAPACITY: usize = 32;

/// Where on the search chain a header was found.
///
/// The chain is gcc's: the `-iquote` directories (for the `"..."` form
/// only), the `-I` directories, then the directory of headers the compiler
/// owns (here, the bundled ones), then the system directories, and last
/// the host gcc's own include directory, for its private headers that c17
/// does not bundle (`<unwind.h>`).
/// `#include_next` resumes just after the position the current file came
/// from, so a bundled header that forwards reaches the system's, and a `-I`
/// header that forwards reaches the bundled one first. The variant order is
/// the search order, which is what `Ord` compares.
#[derive(Clone, Copy, Debug, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub enum SearchPos {
    /// The `-iquote` directory at this index.
    IQuote(usize),
    /// The `-I` directory at this index.
    Quote(usize),
    /// The bundled headers.
    Bundled,
    /// The system directory at this index: `-isystem`, the target's own,
    /// then `-idirafter`.
    System(usize),
    /// The host gcc's include directory. gcc searches it ahead of the
    /// target's directories; here it comes after them, where it costs a
    /// query of the host driver only when nothing else has the header, and
    /// what it holds that the bundled headers do not is found in neither.
    HostCompiler,
    /// Past the end of the chain: where `#include_next` resumes in a file
    /// found at the very end.
    End,
}

impl SearchPos {
    /// Where `#include_next` resumes in a file found at `from`: just past
    /// it, or the start of the chain for a file not found on it at all.
    pub(super) fn after(from: Option<SearchPos>) -> SearchPos {
        match from {
            None => SearchPos::IQuote(0),
            Some(SearchPos::IQuote(i)) => SearchPos::IQuote(i + 1),
            Some(SearchPos::Quote(i)) => SearchPos::Quote(i + 1),
            Some(SearchPos::Bundled) => SearchPos::System(0),
            Some(SearchPos::System(i)) => SearchPos::System(i + 1),
            Some(SearchPos::HostCompiler | SearchPos::End) => SearchPos::End,
        }
    }

    /// Whether a header found here is a system header, as gcc has it: one
    /// from a system directory or the compiler's own.
    pub(super) fn is_system(self) -> bool {
        matches!(
            self,
            SearchPos::Bundled | SearchPos::System(_) | SearchPos::HostCompiler
        )
    }
}

/// Source of an included file
#[derive(Clone)]
pub enum IncludeSource {
    /// File on disk
    File(PathBuf),
    /// Builtin (embedded) header content (content only, name is for display)
    Builtin(&'static str), // content
}

// Macro Definition

/// A macro parameter
#[derive(Debug, Clone)]
pub struct MacroParam {
    pub name: String,
    pub index: usize,
}

/// Describe how a redefinition differs from the existing definition, or `None`
/// when C17 6.10.3p2 permits it (same kind, same parameter spelling, identical
/// replacement list).
///
/// "Identical" covers white-space separation as well as spelling, but all
/// white-space separations count as identical — which is exactly what
/// `MacroToken::whitespace` records.
///
/// Whitespace *before the first* replacement token is not a separation within
/// the list, so it is ignored. That matters in practice: a predefined macro's
/// body is built from a bare value with no leading space, while the same
/// definition written as `#define __GLIBC__ 2` in a header has one — and
/// glibc's `features.h` redefines several macros we predefine, which would
/// otherwise warn on every single compilation.
fn macro_redefinition_conflict(old: &Macro, new: &Macro) -> Option<&'static str> {
    if old.builtin.is_some() {
        return Some("it is a built-in macro");
    }
    // The constraint governs redefinition "by another #define preprocessing
    // directive", which a predefine is not -- but gcc warns when a predefine
    // or a `-D` is redefined to something else (`#define __linux__ 7`), and
    // C17 6.10.8p2 forbids it outright for the standard's own names. A
    // redefinition to the same thing is quiet. So is any redefinition in a
    // system header, since warnings there are not shown.
    if old.predefined {
        let same = old.is_function == new.is_function
            && old.params.len() == new.params.len()
            && replacement_lists_identical(&old.body, &new.body);
        return (!same).then_some("it is predefined with a different definition");
    }
    if old.is_function != new.is_function {
        return Some("one definition is function-like and the other is not");
    }
    if old.is_function {
        if old.params.len() != new.params.len() {
            return Some("the definitions take different numbers of parameters");
        }
        if old
            .params
            .iter()
            .zip(&new.params)
            .any(|(a, b)| a.name != b.name)
        {
            return Some("the parameters are spelled differently");
        }
        if old.is_variadic != new.is_variadic || old.variadic_name != new.variadic_name {
            return Some("the definitions disagree about the variadic parameter");
        }
    }
    if !replacement_lists_identical(&old.body, &new.body) {
        return Some("the replacement lists differ");
    }
    None
}

/// A name C17 6.10.8 predefines, which p2 says may be neither `#define`d nor
/// `#undef`ined: `__FILE__`, `__LINE__`, `__DATE__`, `__TIME__`, and every
/// `__STDC...` macro (the mandatory, conditional and environment ones).
/// The warning group of redefining or undefining the built-in macro `name`:
/// gcc's `-Wbuiltin-macro-redefined` covers the ones whose expansion names
/// the file or the time of the build, and no others.
pub(super) fn builtin_macro_group(name: &str) -> Option<&'static str> {
    matches!(
        name,
        "__FILE__" | "__BASE_FILE__" | "__DATE__" | "__TIME__" | "__TIMESTAMP__"
    )
    .then_some("builtin-macro-redefined")
}

pub(super) fn is_standard_predefined(name: &str) -> bool {
    matches!(name, "__FILE__" | "__LINE__" | "__DATE__" | "__TIME__")
        || name.starts_with("__STDC_")
        || name == "__STDC__"
}

/// A macro definition (object-like or function-like)
#[derive(Debug, Clone)]
pub struct Macro {
    /// Macro name
    pub name: String,
    /// Replacement tokens (stored as token copies)
    pub body: Vec<MacroToken>,
    /// Is this a function-like macro?
    pub is_function: bool,
    /// Parameters for function-like macros
    pub params: Vec<MacroParam>,
    /// Is this a variadic macro (`...`)?
    pub is_variadic: bool,
    /// For the GNU named-variadic form `#define F(a, rest...)`, the name bound
    /// to the trailing arguments. `None` means the C99 spelling, where they
    /// are reached through `__VA_ARGS__`.
    pub variadic_name: Option<String>,
    /// Built-in expand function (for __LINE__, __FILE__, etc.)
    pub builtin: Option<BuiltinMacro>,
    /// True when the implementation supplied this macro (a predefine, a
    /// keyword alias, or a `-D` on the command line) rather than a `#define`
    /// directive in a translation unit.
    pub predefined: bool,
    /// Where a `#define` directive named it, for the note on a conflicting
    /// redefinition; unknown (line 0) for a predefined one.
    pub defined_at: Position,
}

/// A token stored in a macro body
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct MacroToken {
    pub typ: TokenType,
    pub value: MacroTokenValue,
    pub whitespace: bool,
    /// How the token was written; see [`Token::spelling`]. Carried through a
    /// macro body so that `#define B u8"hi"` and `#define P %:%:` still spell
    /// themselves once expanded.
    pub spelling: Spelling,
}

/// Value of a macro token
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum MacroTokenValue {
    None,
    Number(String),
    Ident(String),
    String(String),
    Char(String),
    Special(u32),
    /// Parameter reference (by index)
    Param(usize),
    /// Stringified parameter (#param)
    Stringify(usize),
    /// Token paste marker (##)
    Paste,
    /// `__VA_ARGS__`, or the GNU name standing in for it. The variadic
    /// arguments begin at `params.len()`; nothing is carried here.
    /// `__VA_ARGS__` (or GNU named variadic); `keep_leading_ws` is true when
    /// lowered from GNU `, ## __VA_ARGS__`, where spacing after `,` follows the
    /// call site rather than the macro body's space after `##`.
    VaArgs {
        keep_leading_ws: bool,
    },
    /// The start of a `__VA_OPT__(...)` group.
    ///
    /// Flat markers rather than a nested list, because the substitution loop's
    /// paste lookbehind indexes `body[i-1]` and `body[i+1]` directly -- a
    /// nested group would put a list where a token has to be, and
    /// `x ## __VA_OPT__(y)` would stop pasting.
    VaOptStart {
        /// The index just past the matching [`MacroTokenValue::VaOptEnd`].
        end: usize,
        /// Whether a `#` was written against the group, making the result the
        /// spelling of what it produces rather than the tokens themselves.
        stringify: bool,
    },
    /// The end of a `__VA_OPT__(...)` group.
    VaOptEnd,
}

/// Built-in macro types
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum BuiltinMacro {
    Line,
    File,
    Date,
    Time,
    Counter,
    IncludeLevel,
    BaseFile,
    HasAttribute,
    HasBuiltin,
    HasFeature,
    HasExtension,
    HasInclude,
    HasIncludeNext,
}

thread_local! {
    /// A string table for tokenizing predefined macro values.
    ///
    /// `Macro::predefined` needs a table only because the tokenizer takes one;
    /// every identifier it interns is de-interned again before the function
    /// returns, so no id escapes. Building a fresh table per call was not free:
    /// `StringTable::new` pre-interns every keyword at a fixed slot, and the
    /// compiler defines about fifty of these macros before it reads a line of
    /// source. That was half the instructions executed for an empty
    /// translation unit.
    ///
    /// Shared rather than keyword-free so the fixed keyword slots -- which the
    /// directive dispatch matches against as integers -- still hold.
    static SCRATCH_IDENTS: std::cell::RefCell<IdentTable> =
        std::cell::RefCell::new(IdentTable::new());
}

/// Run `f` with the shared scratch string table.
fn scratch_idents<T>(f: impl FnOnce(&mut IdentTable) -> T) -> T {
    SCRATCH_IDENTS.with(|cell| f(&mut cell.borrow_mut()))
}

impl Macro {
    /// Create a predefined macro (value is treated as a number/literal)
    pub fn predefined(name: &str, value: Option<&str>) -> Self {
        let body = match value {
            Some(v) => scratch_idents(|idents| {
                // Tokenize the value string properly so (-1021) becomes (, -, 1021, )
                let mut tokenizer = Tokenizer::new(v.as_bytes(), 0, idents);
                let tokens = tokenizer.tokenize();

                tokens
                    .iter()
                    .filter(|t| !matches!(t.typ, TokenType::StreamBegin | TokenType::StreamEnd))
                    .enumerate()
                    .map(|(i, token)| {
                        let value = match &token.value {
                            TokenValue::Number(n) => MacroTokenValue::Number(n.clone()),
                            TokenValue::Ident(id) => {
                                let ident_name = idents.get_opt(*id).unwrap_or("").to_string();
                                MacroTokenValue::Ident(ident_name)
                            }
                            TokenValue::String(s) => MacroTokenValue::String(s.clone()),
                            TokenValue::Char(c) => MacroTokenValue::Char(c.clone()),
                            TokenValue::Special(code) => MacroTokenValue::Special(*code),
                            TokenValue::WideString(s)
                            | TokenValue::Utf16String(s)
                            | TokenValue::Utf32String(s) => MacroTokenValue::String(s.clone()),
                            TokenValue::WideChar(c)
                            | TokenValue::Utf16Char(c)
                            | TokenValue::Utf32Char(c) => MacroTokenValue::Char(c.clone()),
                            // A header name cannot occur in a macro body --
                            // one is lexed only inside #include -- but the
                            // type carries it back either way.
                            TokenValue::HeaderName(h) => MacroTokenValue::String(h.clone()),
                            // A change of file is never inside a definition.
                            TokenValue::None | TokenValue::FileChange(_) => MacroTokenValue::None,
                        };
                        MacroToken {
                            typ: token.typ,
                            value,
                            whitespace: i > 0 && token.pos.whitespace(),
                            spelling: token.spelling,
                        }
                    })
                    .collect()
            }),
            None => vec![],
        };
        Self {
            name: name.to_string(),
            body,
            is_function: false,
            params: vec![],
            is_variadic: false,
            variadic_name: None,
            builtin: None,
            predefined: true,
            defined_at: Position::default(),
        }
    }

    /// Create a predefined type macro (value is tokenized as identifiers)
    /// This is used for macros like __PTRDIFF_TYPE__ that expand to type names
    pub fn predefined_type(name: &str, value: &str) -> Self {
        // Tokenize the value into separate identifier tokens
        let words: Vec<&str> = value.split_whitespace().collect();
        let body: Vec<MacroToken> = words
            .into_iter()
            .enumerate()
            .map(|(i, word)| MacroToken {
                typ: TokenType::Ident,
                value: MacroTokenValue::Ident(word.to_string()),
                whitespace: i > 0, // Add whitespace before all but the first token
                spelling: Spelling::Canonical,
            })
            .collect();
        Self {
            name: name.to_string(),
            body,
            is_function: false,
            params: vec![],
            is_variadic: false,
            variadic_name: None,
            builtin: None,
            predefined: true,
            defined_at: Position::default(),
        }
    }

    /// A predefined function-like macro `name(c)` that pastes `suffix` onto
    /// its argument -- `c ## L` -- or is `c` itself for an empty suffix: gcc's
    /// `__INT64_C(c)` family.
    pub fn predefined_constant_fn(name: &str, suffix: &str) -> Self {
        let token = |typ, value, whitespace| MacroToken {
            typ,
            value,
            whitespace,
            spelling: Spelling::Canonical,
        };
        let mut body = vec![token(TokenType::Ident, MacroTokenValue::Param(0), false)];
        if !suffix.is_empty() {
            body.push(token(TokenType::Special, MacroTokenValue::Paste, true));
            body.push(token(
                TokenType::Ident,
                MacroTokenValue::Ident(suffix.to_string()),
                true,
            ));
        }
        Self {
            name: name.to_string(),
            body,
            is_function: true,
            params: vec![MacroParam {
                name: "c".to_string(),
                index: 0,
            }],
            is_variadic: false,
            variadic_name: None,
            builtin: None,
            predefined: true,
            defined_at: Position::default(),
        }
    }

    /// Create a builtin macro
    pub fn builtin(name: &str, builtin: BuiltinMacro, is_function: bool) -> Self {
        Self {
            name: name.to_string(),
            body: vec![],
            is_function,
            params: if is_function {
                vec![MacroParam {
                    name: "x".to_string(),
                    index: 0,
                }]
            } else {
                vec![]
            },
            is_variadic: false,
            variadic_name: None,
            builtin: Some(builtin),
            predefined: true,
            defined_at: Position::default(),
        }
    }
}

/// Multiple-include optimization state (`mi_state` / `mi_cmacro` in GCC)
/// for the file currently being preprocessed.
///
/// Tracks whether the entire file is a single `#ifndef X` / `#if !defined(X)`
/// ... `#endif` group with no `#else`/`#elif` at guard depth and no
/// non-comment tokens outside the group.
#[derive(Debug, Clone, PartialEq, Eq)]
pub(super) enum IncludeGuardState {
    /// Before the first non-comment token of the file.
    Outside,
    /// Opened by `#ifndef GUARD` or `#if !defined[(]GUARD[)]` at depth 0 as
    /// the file's first directive; currently inside that depth-1 group.
    Inside(String),
    /// Closed cleanly by the matching `#endif` at depth 1 (with no `#else` or
    /// `#elif` at depth 1); valid iff no non-comment tokens follow before EOF.
    Closed(String),
    /// Disqualified from the include-guard fast path.
    Invalid,
}

// Conditional Compilation State

/// State of a conditional (#if/#ifdef block)
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum CondState {
    /// Currently in a true branch, processing tokens
    Active,
    /// Currently in a false branch, skipping tokens
    Skipping,
    /// Already found a true branch, skip remaining branches
    Done,
}

/// Stable identity of an included file for `#pragma once` and include-guard
/// skipping: `(dev, ino)` on Unix so hard links and symlinks resolve to the
/// same file without losing non-UTF-8 paths, falling back to canonicalized
/// `PathBuf` on non-Unix targets or if `metadata` fails.
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub(super) enum FileIdentity {
    #[cfg(unix)]
    DevIno(u64, u64),
    Path(PathBuf),
}

impl FileIdentity {
    pub(super) fn from_metadata(path: &Path, meta: &fs::Metadata) -> Self {
        #[cfg(unix)]
        {
            use std::os::unix::fs::MetadataExt;
            let _ = path;
            Self::DevIno(meta.dev(), meta.ino())
        }
        #[cfg(not(unix))]
        {
            let _ = meta;
            Self::Path(path.canonicalize().unwrap_or_else(|_| path.to_path_buf()))
        }
    }

    pub(super) fn of(path: &Path) -> Self {
        if let Ok(meta) = fs::metadata(path) {
            return Self::from_metadata(path, &meta);
        }
        Self::Path(path.canonicalize().unwrap_or_else(|_| path.to_path_buf()))
    }
}

/// Cache key for pre-tokenized on-disk header files.
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub(super) struct TokenCacheKey {
    pub(super) file_id: FileIdentity,
    pub(super) lexer_mode: LexerMode,
    pub(super) keep_comments: bool,
    pub(super) trigraphs: bool,
}

/// Cache key for pre-tokenized bundled builtin headers.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub(super) struct BuiltinTokenKey {
    pub(super) ptr: usize,
    pub(super) len: usize,
    pub(super) lexer_mode: LexerMode,
    pub(super) keep_comments: bool,
}

/// Cache key for intra-TU include path resolution.
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub(super) struct ResolveKey {
    pub(super) rel_dir: Option<String>,
    pub(super) filename: PathBuf,
    pub(super) is_system: bool,
    pub(super) start: SearchPos,
}

/// Reusable header stat and pre-tokenized header cache.
///
/// Within a single translation unit this eliminates repeated `stat()` probes
/// and avoids re-reading and re-tokenizing unguarded headers (such as X-macro
/// `.def` files). When shared alongside a single [`crate::strings::StringTable`]
/// across multiple source files in one `c17` invocation, headers included by
/// earlier translation units are replayed directly from cached tokens without
/// touching the filesystem or re-running the lexer.
#[derive(Debug, Default)]
pub struct HeaderCache {
    /// Filesystem probe cache: `Some(id)` for readable non-directory files,
    /// `None` for absent paths or directories.
    stat_cache: HashMap<PathBuf, Option<FileIdentity>>,
    /// `StringTable::table_id()` that `file_tokens` and `builtin_tokens` were
    /// tokenized against; if a different table is passed, token caches reset.
    tokens_table_id: u64,
    /// Pre-tokenized on-disk header files (clean lex with no diagnostics).
    file_tokens: HashMap<TokenCacheKey, Vec<Token>>,
    /// Pre-tokenized bundled builtin headers.
    builtin_tokens: HashMap<BuiltinTokenKey, Vec<Token>>,
}

impl HeaderCache {
    /// Create an empty header cache.
    pub fn new() -> Self {
        Self::default()
    }

    /// Probe `path` once and cache whether it is a readable non-directory file.
    pub(super) fn stat_file(&mut self, path: &Path) -> Option<FileIdentity> {
        if let Some(cached) = self.stat_cache.get(path) {
            return cached.clone();
        }
        let found = fs::metadata(path)
            .ok()
            .filter(|m| !m.is_dir())
            .map(|meta| FileIdentity::from_metadata(path, &meta));
        self.stat_cache.insert(path.to_path_buf(), found.clone());
        found
    }

    fn sync_table(&mut self, idents: &IdentTable) {
        let tid = idents.table_id();
        if self.tokens_table_id != tid {
            self.file_tokens.clear();
            self.builtin_tokens.clear();
            self.tokens_table_id = tid;
        }
    }

    pub(super) fn get_file_tokens(
        &mut self,
        key: &TokenCacheKey,
        idents: &IdentTable,
        stream_id: u32,
    ) -> Option<Vec<Token>> {
        self.sync_table(idents);
        let cached = self.file_tokens.get(key)?;
        Some(restamp_stream(cached, stream_id))
    }

    pub(super) fn insert_file_tokens(
        &mut self,
        key: TokenCacheKey,
        idents: &IdentTable,
        tokens: &[Token],
    ) {
        self.sync_table(idents);
        self.file_tokens.insert(key, tokens.to_vec());
    }

    pub(super) fn get_builtin_tokens(
        &mut self,
        key: &BuiltinTokenKey,
        idents: &IdentTable,
        stream_id: u32,
    ) -> Option<Vec<Token>> {
        self.sync_table(idents);
        let cached = self.builtin_tokens.get(key)?;
        Some(restamp_stream(cached, stream_id))
    }

    pub(super) fn insert_builtin_tokens(
        &mut self,
        key: BuiltinTokenKey,
        idents: &IdentTable,
        tokens: &[Token],
    ) {
        self.sync_table(idents);
        self.builtin_tokens.insert(key, tokens.to_vec());
    }
}

/// Clone cached tokens and attribute every token's position to `stream_id`.
fn restamp_stream(tokens: &[Token], stream_id: u32) -> Vec<Token> {
    let mut out = tokens.to_vec();
    for tok in &mut out {
        tok.pos.stream = stream_id;
    }
    out
}

/// Result of resolving an include path on the search chain.
pub(super) type ResolvedInclude = (IncludeSource, Option<SearchPos>, Option<FileIdentity>);

/// Either an ephemeral intra-TU cache or a caller-owned cross-TU cache.
pub(super) enum CacheSlot<'a> {
    Owned(HeaderCache),
    Borrowed(&'a mut HeaderCache),
}

impl CacheSlot<'_> {
    fn get_mut(&mut self) -> &mut HeaderCache {
        match self {
            CacheSlot::Owned(c) => c,
            CacheSlot::Borrowed(c) => c,
        }
    }
}

/// A conditional compilation block
#[derive(Debug, Clone)]
struct Conditional {
    state: CondState,
    /// True if any enclosing conditional group on the stack is skipping
    /// (O(1) lookup for `#else`/`#endif`).
    enclosing_skipping: bool,
    /// Has this conditional had a true branch?
    ///
    /// Not quite what it says: `push_conditional` also sets it when the whole
    /// group is inside a skipped parent, so that no branch of a dead group can
    /// activate. It therefore cannot answer "was there an `#else`", which is
    /// why that is a separate flag.
    had_true: bool,
    /// Whether this group's `#else` has been seen.
    ///
    /// Without it a second `#else` is a legal state transition rather than an
    /// error, and a silently destructive one: it turns the group `Done`, so the
    /// first `#else` body is truncated and the second is dropped.
    seen_else: bool,
    /// Position of the #if/#ifdef/#ifndef directive
    pos: Position,
}

/// Where an inclusion stands in its includer, as the `-E` line markers
/// around the included text say.
#[derive(Debug, Clone, Copy)]
struct IncludeSite {
    /// The line of the `#include`, which the output is brought up to before
    /// the file is entered.
    from: Position,
    /// The line after it, where the includer resumes.
    back: Position,
}

/// What `-E` keeps of the source's comments.
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub enum Comments {
    /// Each is one space (C17 5.1.1.2p1, phase 3): the default.
    #[default]
    Dropped,
    /// `-C`: those of the text, where they stand. A directive's go with it.
    InText,
    /// `-CC`: those of a macro definition too, in each of its expansions.
    InTextAndMacros,
}

impl Comments {
    /// Whether the lexer makes a token of each comment.
    pub fn lexed(self) -> bool {
        self != Comments::Dropped
    }
}

// Preprocessor

pub struct Preprocessor<'a> {
    /// Target configuration
    target: &'a Target,

    /// Macro definitions
    macros: HashMap<String, std::rc::Rc<Macro>>,
    /// Definitions saved by `#pragma push_macro`, newest last.
    ///
    /// A stack per name, because the pragmas nest: each `push_macro` saves
    /// whatever is defined at that moment and each `pop_macro` restores the
    /// most recent save. `None` records that the name was *not* defined, which
    /// `pop_macro` must restore just as faithfully as a definition -- glibc's
    /// headers push a name, define their own, and pop expecting the original
    /// absence back.
    pushed_macros: HashMap<String, Vec<Option<std::rc::Rc<Macro>>>>,

    /// How many `#pragma GCC visibility push`es are not yet popped. The
    /// parser keeps the stack itself; this is only what lets an unmatched
    /// `pop` be reported where it stands.
    visibility_depth: usize,

    /// Conditional compilation stack
    cond_stack: Vec<Conditional>,

    /// Include paths for angle-bracket includes
    system_include_paths: Vec<String>,

    /// `-iquote`: searched for the `"..."` form only, ahead of `-I`.
    iquote_include_paths: Vec<String>,

    /// Include paths for quote includes (searched first)
    quote_include_paths: Vec<String>,

    /// Current file name (for __FILE__)
    current_file: String,

    /// Base file name (for __BASE_FILE__ - the main input file)
    base_file: String,

    /// `-fmacro-prefix-map`: rewrites what `__FILE__` and `__BASE_FILE__`
    /// expand to.
    macro_prefix_map: PrefixMap,

    /// Current file directory (for relative includes)
    current_dir: String,

    /// Counter for __COUNTER__
    counter: u32,

    /// How many `#include`s deep the pass currently is. This is what bounds a
    /// cycle; there is no set of open files.
    include_depth: u32,

    /// Maximum include depth
    max_include_depth: u32,

    /// Every header opened, in the order first opened, and whether it came
    /// from a system directory. Collected only when asked for (the `-M` family).
    ///
    /// Recorded where the file is *resolved* rather than where it is read, so a
    /// header that the `#pragma once` or include-guard fast path skips is still
    /// listed -- gcc lists it, and a makefile that omitted it would not rebuild
    /// when it changed.
    dependencies: Vec<(PathBuf, bool)>,
    /// Whether to collect the above.
    collect_dependencies: bool,
    /// `-dD`: carry each `#define` and `#undef` that takes effect into the
    /// output, as its own text; see [`PreprocessConfig::keep_definitions`].
    keep_definitions: bool,
    /// `-E`: the pragmas travel to the compile that reads them, which gives
    /// their warnings; see [`PreprocessConfig::preprocess_only`].
    preprocess_only: bool,

    /// Files named by a `#pragma once`, keyed by file identity (dev/ino on
    /// Unix) so hard links resolve to one file.
    once_files: HashSet<FileIdentity>,

    /// Files whose whole contents are one `#ifndef`/`#endif` group, and the
    /// macro that guards them.
    ///
    /// Only a file that has been read *through to the end* gets an entry, and
    /// only if its group closed with nothing outside it. That is what makes
    /// the entry mean "including this again would produce nothing", which is
    /// the only thing that justifies skipping it.
    ///
    /// Pure lookup, never iterated, so a `HashMap` cannot leak its order.
    guarded_files: HashMap<FileIdentity, String>,
    /// File identity of the currently included file (for `#pragma once`).
    pub(super) current_file_id: Option<FileIdentity>,
    /// Include-guard state for the file currently being preprocessed.
    pub(super) guard_state: IncludeGuardState,

    /// Compilation date string for __DATE__ (format: "Mmm dd yyyy")
    compile_date: String,

    /// Compilation time string for __TIME__ (format: "hh:mm:ss")
    compile_time: String,

    /// Whether to use builtin headers (disabled by -nobuiltininc or -nostdinc)
    use_builtin_headers: bool,
    /// Apply translation phase 1 trigraph replacement to included files.
    trigraphs: bool,

    /// Where on the search chain the current file was found (for
    /// `#include_next`); None if it was not found on the chain at all.
    current_search_pos: Option<SearchPos>,

    /// Lexer mode for tokenizing included files (C or Assembly)
    lexer_mode: LexerMode,

    /// The input is already the output of `c17 -E`, so translation phases 1
    /// through 4 must not run again (POSIX c17, OPERANDS). See the allowlist in
    /// `handle_directive`.
    preprocessed: bool,

    /// The one diagnostic stream every `##` result is attributed to.
    ///
    /// Keeping a single shared stream avoids growing the stream registry per
    /// paste in macro-heavy translation units.
    paste_stream: std::cell::Cell<Option<u32>>,
    /// How many more expansions may be spliced in before the pass gives up.
    /// Seeded once, at construction: the nested calls for an argument's own
    /// replacement and for an included file share it, since a runaway in
    /// either is the same failure, and re-seeding per call would let an
    /// exhausted budget come back.
    ///
    /// Termination rests entirely on the hide set, and a hole in it is an
    /// infinite loop rather than a wrong answer -- a hang has no diagnostic and
    /// no exit status to read. This turns one into an error. It is a backstop,
    /// not a policy: the bound is far above what any real translation unit
    /// reaches, so hitting it means a bug here, not an unusual program.
    expansion_budget: u64,
    /// Set while a `#if`/`#elif` controlling expression is being expanded.
    ///
    /// C17 6.10.1p1 exempts the operand of `defined` from macro expansion, and
    /// the operand can only be recognised in the same walk that does the
    /// expanding: rewriting `defined X` in a pass *beforehand* misses a
    /// `defined` that an expansion produces, and expanding first destroys the
    /// operand: `#define D defined(FOO)` / `#if D` would evaluate `0 (1)`.
    in_if_condition: bool,
    /// The comments `-C` and `-CC` keep, which each included file is lexed
    /// for too.
    pub(super) comments: Comments,
    /// Shared or intra-TU header stat and tokenized-stream cache.
    pub(super) header_cache: CacheSlot<'a>,
    /// Intra-TU cache of resolved `#include` lookups along this preprocessor's
    /// search chain.
    pub(super) resolve_cache: HashMap<ResolveKey, Option<ResolvedInclude>>,
}

/// The payload prefix a marker uses when it carries a directive c17 does not
/// act on and only needs to reproduce: a pragma, or under `-dD` a `#define`
/// or `#undef` that has already taken effect.
const PRAGMA_TEXT_PREFIX: &str = "text:";

/// The gcc release c17 claims to be, as `[major, minor, patchlevel]`.
///
/// One value for every place the claim is made: `__GNUC__`,
/// `__GNUC_MINOR__`, `__GNUC_PATCHLEVEL__` and `__VERSION__` here, and the
/// driver's `-dumpversion`, `-dumpfullversion` and `-v` banner. A configure
/// script that compares the two must find them agreeing. Why it is 12.4.0
/// is set out where the macros are defined.
pub const GNUC_VERSION: [&str; 3] = ["12", "4", "0"];

/// The stream name of a bundled header, which diagnostics show.
pub(crate) fn bundled_header_stream(name: &str) -> String {
    format!("<builtin:{name}>")
}

/// Make a kept `//` comment a `/* */` one, as gcc does for a comment it
/// carries into a macro expansion -- one of a definition under `-CC`, or of
/// an argument under `-C` -- where the text after it goes on on the same
/// line. Each `/` next to a `*` in the comment's text becomes `|`, as in
/// gcc, so that the text can neither end the comment early nor open one.
pub(super) fn block_comment(token: &mut Token) {
    let (TokenType::Comment, TokenValue::String(text)) = (token.typ, &token.value) else {
        return;
    };
    let Some(body) = text.strip_prefix("//") else {
        return;
    };
    let mut converted: Vec<char> = format!("/*{body}*/").chars().collect();
    let end = converted.len() - 2;
    for i in 2..end {
        if converted[i] == '/' && (converted[i - 1] == '*' || converted[i + 1] == '*') {
            converted[i] = '|';
        }
    }
    token.value = TokenValue::String(converted.into_iter().collect());
}

/// The file a `-E` line marker names for a stream.
///
/// A bundled header is compiled into c17 and has no path, so its marker
/// names `<built-in>`, gcc's pseudo-file for text the compiler supplies.
/// Tools read the markers as a list of files and know gcc's pseudo-names:
/// perl's `makedepend` drops `<built-in>` and made `<builtin:stdarg.h>` a
/// make prerequisite, which make then rejected as a target pattern.
pub fn marker_file_name(stream_name: &str) -> &str {
    if stream_name.starts_with("<builtin:") {
        "<built-in>"
    } else {
        stream_name
    }
}

/// The directive a marker token stands for, when it is one c17 only carries.
///
/// `#pragma pack` and `#pragma scalar_storage_order` are the pragmas that
/// change what the compiler does, so they travel decoded, as a
/// [`LayoutPragma`]. Everything else travels as its own
/// text: c17 does not act on `#pragma GCC diagnostic` or an OpenMP directive,
/// but POSIX makes a `.i` a valid operand and c17 compiles one, so dropping
/// them made preprocessing and compiling in two steps mean something different
/// from doing it in one. Under `-dD` the `#define` and `#undef` lines travel
/// the same way, to be written where they stood.
pub fn pragma_text(token: &Token) -> Option<String> {
    match &token.value {
        TokenValue::String(s) => s.strip_prefix(PRAGMA_TEXT_PREFIX).map(str::to_string),
        _ => None,
    }
}

/// The names `#pragma weak NAME` makes weak symbols, from the pragma markers
/// in `tokens`, in the order they stand.
///
/// A System V pragma that gcc implements too: `NAME` becomes a weak symbol
/// whether its declaration or definition comes before the pragma or after
/// it, so where the pragma stands does not matter. The `#pragma weak NAME =
/// TARGET` form, which defines an alias, is not acted on.
pub fn pragma_weak_names(tokens: &[Token]) -> Vec<String> {
    tokens
        .iter()
        .filter(|t| t.typ == TokenType::Pragma)
        .filter_map(pragma_text)
        .filter_map(|text| {
            let mut words = text.strip_prefix("#pragma")?.split_whitespace();
            if words.next()? != "weak" {
                return None;
            }
            let name = words.next()?;
            let is_ident = name.starts_with(|c: char| c == '_' || c.is_ascii_alphabetic())
                && name.chars().all(|c| c == '_' || c.is_ascii_alphanumeric());
            (words.next().is_none() && is_ident).then(|| name.to_string())
        })
        .collect()
}

/// A pragma the parser acts on: how it lays out the structures and unions
/// defined after it, or the visibility of the symbols declared after it.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum LayoutPragma {
    /// `#pragma pack`: the alignment cap on every member.
    Pack(PackAction),
    /// `#pragma scalar_storage_order`: the byte order of the scalars of a
    /// struct or union that does not name one in an attribute.
    StorageOrder(StorageOrderPragma),
    /// `#pragma GCC visibility`: the visibility of every declaration with
    /// external linkage that names none of its own.
    Visibility(VisibilityPragma),
    /// Enable dynamic rounding or return to the command-line policy.
    FenvAccess(bool),
}

impl LayoutPragma {
    /// Encoded into the marker token's payload, since `TokenValue` carries
    /// strings rather than arbitrary data.
    fn encode(self) -> String {
        match self {
            LayoutPragma::FenvAccess(_) => format!("{PRAGMA_TEXT_PREFIX}{}", self.to_pragma_text()),
            LayoutPragma::Pack(action) => action.encode(),
            LayoutPragma::StorageOrder(order) => format!("sso:{}", order.spelling()),
            LayoutPragma::Visibility(VisibilityPragma::Push(how)) => {
                format!("vis:push:{}", how.spelling())
            }
            LayoutPragma::Visibility(VisibilityPragma::Pop) => "vis:pop".to_string(),
        }
    }

    /// Spell the pragma back as the directive that produced it, for `-E`.
    pub fn to_pragma_text(self) -> String {
        match self {
            LayoutPragma::FenvAccess(on) => {
                format!("#pragma STDC FENV_ACCESS {}", if on { "ON" } else { "OFF" })
            }
            LayoutPragma::Pack(action) => action.to_pragma_text(),
            LayoutPragma::StorageOrder(order) => {
                format!("#pragma scalar_storage_order {}", order.spelling())
            }
            LayoutPragma::Visibility(VisibilityPragma::Push(how)) => {
                format!("#pragma GCC visibility push({})", how.spelling())
            }
            LayoutPragma::Visibility(VisibilityPragma::Pop) => {
                "#pragma GCC visibility pop".to_string()
            }
        }
    }

    /// Recover the pragma from a `TokenType::Pragma` marker's payload.
    pub fn from_token(token: &Token) -> Option<LayoutPragma> {
        match &token.value {
            TokenValue::String(s) => LayoutPragma::decode(s),
            _ => None,
        }
    }

    fn decode(s: &str) -> Option<LayoutPragma> {
        // Both #pragma and _Pragma carry STDC directives verbatim.
        if let Some(text) = s.strip_prefix(PRAGMA_TEXT_PREFIX) {
            let mut words = text.split_whitespace();
            return match (words.next()?, words.next()?, words.next()?, words.next()?) {
                ("#pragma", "STDC", "FENV_ACCESS", mode @ ("ON" | "OFF" | "DEFAULT")) => {
                    Some(LayoutPragma::FenvAccess(mode == "ON"))
                }
                _ => None,
            };
        }
        if let Some(word) = s.strip_prefix("sso:") {
            return StorageOrderPragma::from_word(word).map(LayoutPragma::StorageOrder);
        }
        if s == "vis:pop" {
            return Some(LayoutPragma::Visibility(VisibilityPragma::Pop));
        }
        if let Some(word) = s.strip_prefix("vis:push:") {
            return SymbolVisibility::from_word(word)
                .map(|how| LayoutPragma::Visibility(VisibilityPragma::Push(how)));
        }
        PackAction::decode(s).map(LayoutPragma::Pack)
    }
}

/// An ELF symbol visibility, as `#pragma GCC visibility push(...)` names it.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum SymbolVisibility {
    Default,
    Internal,
    Hidden,
    Protected,
}

impl SymbolVisibility {
    /// Parse a visibility keyword (`default`, `internal`, `hidden`, `protected`).
    pub fn from_word(word: &str) -> Option<SymbolVisibility> {
        match word {
            "default" => Some(SymbolVisibility::Default),
            "internal" => Some(SymbolVisibility::Internal),
            "hidden" => Some(SymbolVisibility::Hidden),
            "protected" => Some(SymbolVisibility::Protected),
            _ => None,
        }
    }

    /// The name, as the `visibility` attribute spells it too.
    pub fn spelling(self) -> &'static str {
        match self {
            SymbolVisibility::Default => "default",
            SymbolVisibility::Internal => "internal",
            SymbolVisibility::Hidden => "hidden",
            SymbolVisibility::Protected => "protected",
        }
    }

    /// Whether this visibility keeps symbol binding inside the current DSO
    /// (`hidden` or `internal`).
    pub fn binds_locally(self) -> bool {
        matches!(self, SymbolVisibility::Hidden | SymbolVisibility::Internal)
    }

    /// The ELF directive name for non-default visibility (`hidden`, `protected`,
    /// `internal`), or `None` for `default`.
    pub fn elf_directive(self) -> Option<&'static str> {
        match self {
            SymbolVisibility::Default => None,
            SymbolVisibility::Internal => Some("internal"),
            SymbolVisibility::Hidden => Some("hidden"),
            SymbolVisibility::Protected => Some("protected"),
        }
    }
}

/// What a `#pragma GCC visibility` directive does to the visibility stack.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum VisibilityPragma {
    /// `push(how)`: save the visibility in force and make `how` it.
    Push(SymbolVisibility),
    /// `pop`: restore the visibility the matching `push` saved.
    Pop,
}

/// Read the body of `#pragma GCC visibility`, the tokens after
/// `visibility`, warning in gcc's words about each malformed form.
///
/// gcc acts before it checks what follows: `push(hidden` still pushes, and
/// `pop extra` still pops, each with a warning. A `pop` with nothing pushed
/// is the caller's to report, since only it knows the depth.
fn parse_visibility_body(toks: &[PragmaTok], pos: Position) -> Option<VisibilityPragma> {
    let warn = |msg: &str| diag::group_warning(PRAGMAS_WARNING, pos, &gettext(msg));
    let mut it = toks.iter();
    let action = match it.next() {
        Some(PragmaTok::Word(w)) if w == "pop" => VisibilityPragma::Pop,
        Some(PragmaTok::Word(w)) if w == "push" => {
            const NO_PAREN: &str = "missing '(' after '#pragma GCC visibility push' - ignored";
            if it.next() != Some(&PragmaTok::Punct('(')) {
                warn(NO_PAREN);
                return None;
            }
            let Some(PragmaTok::Word(name)) = it.next() else {
                warn("malformed '#pragma GCC visibility push'");
                return None;
            };
            let Some(how) = SymbolVisibility::from_word(name) else {
                warn("'#pragma GCC visibility push()' must specify 'default', 'internal', 'hidden' or 'protected'");
                return None;
            };
            if it.next() != Some(&PragmaTok::Punct(')')) {
                warn(NO_PAREN);
                return Some(VisibilityPragma::Push(how));
            }
            VisibilityPragma::Push(how)
        }
        _ => {
            warn("'#pragma GCC visibility' must be followed by 'push' or 'pop'");
            return None;
        }
    };
    if it.next().is_some() {
        warn("junk at end of '#pragma GCC visibility'");
    }
    Some(action)
}

/// What `#pragma scalar_storage_order` makes the default storage order of the
/// structs and unions defined after it.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum StorageOrderPragma {
    /// `big-endian` or `little-endian`.
    Order(ByteOrder),
    /// `default`: the target's own order.
    Default,
}

impl StorageOrderPragma {
    fn from_word(word: &str) -> Option<StorageOrderPragma> {
        match word {
            "big-endian" => Some(StorageOrderPragma::Order(ByteOrder::BigEndian)),
            "little-endian" => Some(StorageOrderPragma::Order(ByteOrder::LittleEndian)),
            "default" => Some(StorageOrderPragma::Default),
            _ => None,
        }
    }

    fn spelling(self) -> &'static str {
        match self {
            StorageOrderPragma::Order(ByteOrder::BigEndian) => "big-endian",
            StorageOrderPragma::Order(ByteOrder::LittleEndian) => "little-endian",
            StorageOrderPragma::Default => "default",
        }
    }

    /// Read the body of `#pragma scalar_storage_order`, the text after the
    /// pragma's name, warning as gcc does about a missing or unknown order.
    fn parse_body(body: &str, pos: Position) -> Option<StorageOrderPragma> {
        let word: String = body.chars().filter(|c| !c.is_whitespace()).collect();
        if word.is_empty() {
            diag::group_warning(
                PRAGMAS_WARNING,
                pos,
                &gettext("missing 'big-endian', 'little-endian', or 'default' after '#pragma scalar_storage_order'"),
            );
            return None;
        }
        let order = StorageOrderPragma::from_word(&word);
        if order.is_none() {
            diag::group_warning(
                PRAGMAS_WARNING,
                pos,
                &gettext("expected 'big-endian', 'little-endian', or 'default' after '#pragma scalar_storage_order'"),
            );
        }
        order
    }
}

/// What a `#pragma pack` directive does to the packing state.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum PackAction {
    /// `#pragma pack(n)` / `#pragma pack()` -- set or clear the cap.
    Set(Option<u32>),
    /// `#pragma pack(push, n)` / `#pragma pack(push)` -- save, then set.
    Push(Option<u32>),
    /// `#pragma pack(pop)` -- restore the saved cap.
    Pop,
}

impl PackAction {
    /// Encoded into the marker token's payload, since `TokenValue` carries
    /// strings rather than arbitrary data.
    fn encode(self) -> String {
        match self {
            PackAction::Set(None) => "pack:set".to_string(),
            PackAction::Set(Some(n)) => format!("pack:set:{n}"),
            PackAction::Push(None) => "pack:push".to_string(),
            PackAction::Push(Some(n)) => format!("pack:push:{n}"),
            PackAction::Pop => "pack:pop".to_string(),
        }
    }

    /// Spell the action back as the directive that produced it.
    ///
    /// `-E` output is a `.i` operand (POSIX c17, OPERANDS), so what it writes
    /// for a pragma has to be C that the compiler -- ours or anyone's -- will
    /// read back. `encode` is an internal payload and was reaching the output.
    pub fn to_pragma_text(self) -> String {
        match self {
            PackAction::Set(None) => "#pragma pack()".to_string(),
            PackAction::Set(Some(n)) => format!("#pragma pack({n})"),
            PackAction::Push(None) => "#pragma pack(push)".to_string(),
            PackAction::Push(Some(n)) => format!("#pragma pack(push, {n})"),
            PackAction::Pop => "#pragma pack(pop)".to_string(),
        }
    }

    fn decode(s: &str) -> Option<PackAction> {
        let mut parts = s.split(':');
        if parts.next()? != "pack" {
            return None;
        }
        let verb = parts.next()?;
        let n = match parts.next() {
            Some(v) => Some(v.parse::<u32>().ok()?),
            None => None,
        };
        match verb {
            "set" => Some(PackAction::Set(n)),
            "push" => Some(PackAction::Push(n)),
            "pop" => Some(PackAction::Pop),
            _ => None,
        }
    }
}

/// Strip pragma markers from a preprocessed token stream, reporting where
/// each one stood.
///
/// Returns `(index, action)` pairs where `index` counts tokens in the
/// *returned* stream, so the parser can apply each directive as its own
/// cursor reaches it. Doing this after preprocessing finishes is what makes
/// the ordering trustworthy: by then every include has been spliced in and
/// the vector is the translation unit in the order the parser walks it.
pub fn extract_pragma_directives(tokens: &mut Vec<Token>) -> Vec<(usize, LayoutPragma)> {
    let mut directives = Vec::new();
    let mut kept = 0usize;
    tokens.retain(|t| {
        if t.typ != TokenType::Pragma {
            kept += 1;
            return true;
        }
        if let TokenValue::String(s) = &t.value {
            if let Some(pragma) = LayoutPragma::decode(s) {
                directives.push((kept, pragma));
            }
        }
        false
    });
    directives
}

/// The only shapes the bodies of `#pragma pack` and `#pragma GCC visibility`
/// are made of.
///
/// `#pragma pack(...)` arrives as preprocessor tokens and `_Pragma("pack(...)")`
/// as a string, so both are reduced to this before being read. One reduction
/// each, and one rule -- rather than two parsers that agree until they don't.
#[derive(Debug, Clone, PartialEq, Eq)]
enum PragmaTok {
    Word(String),
    Num(String),
    Punct(char),
}

/// gcc's warning group for a malformed pragma it knows.
pub const PRAGMAS_WARNING: &str = "pragmas";

/// Parse the body of a `pack` pragma, `(` through `)`.
///
/// Accepts the four forms gcc and MSVC share: `pack(n)` sets the cap,
/// `pack()` clears it, `pack(push, n)` / `pack(push)` save it, and
/// `pack(pop)` restores. An unrecognised body is a pragma we do not
/// implement, and is ignored rather than guessed at.
fn parse_pack_body(toks: &[PragmaTok], pos: Position) -> Option<PackAction> {
    let mut it = toks.iter();
    if it.next() != Some(&PragmaTok::Punct('(')) {
        diag::group_warning(
            PRAGMAS_WARNING,
            pos,
            &gettext("expected '(' after '#pragma pack'"),
        );
        return None;
    }

    // C has no meaning for a non-power-of-two alignment, and gcc rejects it;
    // a bad value is dropped rather than applied.
    let number = |t: Option<&PragmaTok>| -> Option<u32> {
        let PragmaTok::Num(text) = t? else {
            diag::group_warning(
                PRAGMAS_WARNING,
                pos,
                &gettext("expected an alignment in '#pragma pack'"),
            );
            return None;
        };
        match text.parse::<u32>() {
            Ok(n) if n > 0 && n.is_power_of_two() && n <= 16 => Some(n),
            _ => {
                diag::group_warning(
                    PRAGMAS_WARNING,
                    pos,
                    &gettext("alignment in '#pragma pack' must be 1, 2, 4, 8 or 16"),
                );
                None
            }
        }
    };

    match it.next() {
        // `pack()` -- clear.
        Some(PragmaTok::Punct(')')) => Some(PackAction::Set(None)),
        Some(PragmaTok::Word(w)) if w == "push" => match it.next() {
            Some(PragmaTok::Punct(',')) => Some(PackAction::Push(number(it.next()))),
            _ => Some(PackAction::Push(None)),
        },
        Some(PragmaTok::Word(w)) if w == "pop" => Some(PackAction::Pop),
        Some(PragmaTok::Word(_)) => {
            diag::group_warning(
                PRAGMAS_WARNING,
                pos,
                &gettext("unrecognized '#pragma pack' argument"),
            );
            None
        }
        t @ Some(PragmaTok::Num(_)) => Some(PackAction::Set(number(t))),
        _ => {
            diag::group_warning(
                PRAGMAS_WARNING,
                pos,
                &gettext("expected an alignment in '#pragma pack'"),
            );
            None
        }
    }
}

/// Read the text of a pragma c17 acts on: `pack` and `GCC visibility`, as
/// `PragmaTok`s, or `scalar_storage_order`.
///
/// Returns `None` for anything else, which is every pragma c17 does not act
/// on, and for a body of one of these that names nothing it can apply.
fn parse_pragma_text(body: &str, pos: Position) -> Option<LayoutPragma> {
    let mut chars = body.trim_start().chars().peekable();
    let mut word = String::new();
    while chars
        .peek()
        .is_some_and(|c| c.is_alphanumeric() || *c == '_')
    {
        word.push(chars.next().unwrap());
    }
    if word == "scalar_storage_order" {
        let rest: String = chars.collect();
        return StorageOrderPragma::parse_body(&rest, pos).map(LayoutPragma::StorageOrder);
    }
    if word != "pack" && word != "GCC" {
        return None;
    }

    let mut toks = Vec::new();
    while let Some(&c) = chars.peek() {
        if c.is_whitespace() {
            chars.next();
        } else if c.is_ascii_digit() {
            let mut n = String::new();
            while chars.peek().is_some_and(|d| d.is_ascii_digit()) {
                n.push(chars.next().unwrap());
            }
            toks.push(PragmaTok::Num(n));
        } else if c.is_alphabetic() || c == '_' {
            let mut w = String::new();
            while chars
                .peek()
                .is_some_and(|d| d.is_alphanumeric() || *d == '_')
            {
                w.push(chars.next().unwrap());
            }
            toks.push(PragmaTok::Word(w));
        } else {
            chars.next();
            toks.push(PragmaTok::Punct(c));
        }
    }
    if word == "pack" {
        return parse_pack_body(&toks, pos).map(LayoutPragma::Pack);
    }
    match toks.split_first() {
        Some((PragmaTok::Word(w), rest)) if w == "visibility" => {
            parse_visibility_body(rest, pos).map(LayoutPragma::Visibility)
        }
        _ => None,
    }
}

/// Resolve the translation timestamp for `__DATE__` and `__TIME__` (DRIVER-10):
/// honours `SOURCE_DATE_EPOCH` in UTC (matching GCC's reproducible-builds
/// specification) and otherwise formats the current local time via
/// `localtime_r` (respecting `TZ`).
pub fn resolve_compile_time() -> (String, String) {
    if let Ok(raw) = std::env::var("SOURCE_DATE_EPOCH") {
        if let Ok(epoch) = raw.trim().parse::<i64>() {
            return format_tm(epoch, true);
        }
    }
    let secs = SystemTime::now()
        .duration_since(SystemTime::UNIX_EPOCH)
        .map(|d| d.as_secs() as i64)
        .unwrap_or(0);
    format_tm(secs, false)
}

fn format_tm(secs: i64, utc: bool) -> (String, String) {
    const MONTHS: [&str; 12] = [
        "Jan", "Feb", "Mar", "Apr", "May", "Jun", "Jul", "Aug", "Sep", "Oct", "Nov", "Dec",
    ];
    let t = secs as libc::time_t;
    let mut tm: libc::tm = unsafe { std::mem::zeroed() };
    let ok = unsafe {
        if utc {
            !libc::gmtime_r(&t, &mut tm).is_null()
        } else {
            !libc::localtime_r(&t, &mut tm).is_null()
        }
    };
    if ok && (0..12).contains(&tm.tm_mon) {
        let date_str = format!(
            "{} {:2} {}",
            MONTHS[tm.tm_mon as usize],
            tm.tm_mday,
            tm.tm_year + 1900
        );
        let time_str = format!("{:02}:{:02}:{:02}", tm.tm_hour, tm.tm_min, tm.tm_sec);
        return (date_str, time_str);
    }
    ("Jan  1 1970".to_string(), "00:00:00".to_string())
}

impl<'a> Preprocessor<'a> {
    /// Format the current time as C99 __DATE__ and __TIME__ strings
    /// Returns (date_string, time_string) where:
    /// - date_string is "Mmm dd yyyy" (e.g., "Dec  4 2025")
    /// - time_string is "hh:mm:ss" (e.g., "14:30:00")
    fn format_compile_time() -> (String, String) {
        resolve_compile_time()
    }

    /// Create a new preprocessor
    /// `search` supplies the sysroot and the `-isystem` / `-idirafter`
    /// directories, which have to be known here rather than applied later:
    /// `init_predefined_macros` probes the include path to decide
    /// `__STDC_NO_THREADS__`, so the list must already be the real one.
    pub fn new(target: &'a Target, filename: &str, search: &SystemSearch<'_>) -> Self {
        Self::new_inner(
            target,
            filename,
            search,
            CacheSlot::Owned(HeaderCache::new()),
        )
    }

    /// Create a preprocessor backed by a caller-owned [`HeaderCache`] so header
    /// probes and tokenized streams are reused across translation units.
    pub fn new_with_cache(
        target: &'a Target,
        filename: &str,
        search: &SystemSearch<'_>,
        cache: &'a mut HeaderCache,
    ) -> Self {
        Self::new_inner(target, filename, search, CacheSlot::Borrowed(cache))
    }

    fn new_inner(
        target: &'a Target,
        filename: &str,
        search: &SystemSearch<'_>,
        header_cache: CacheSlot<'a>,
    ) -> Self {
        let current_dir = Path::new(filename)
            .parent()
            .map(|p| p.to_string_lossy().to_string())
            .unwrap_or_else(|| ".".to_string());

        let (compile_date, compile_time) = Self::format_compile_time();

        let mut pp = Self {
            target,
            macros: HashMap::with_capacity(DEFAULT_MACRO_CAPACITY),
            pushed_macros: HashMap::new(),
            visibility_depth: 0,
            cond_stack: Vec::with_capacity(DEFAULT_COND_STACK_CAPACITY),
            system_include_paths: Vec::with_capacity(DEFAULT_INCLUDE_PATH_CAPACITY),
            iquote_include_paths: search.iquote.to_vec(),
            quote_include_paths: Vec::with_capacity(DEFAULT_INCLUDE_PATH_CAPACITY),
            current_file: filename.to_string(),
            base_file: filename.to_string(),
            macro_prefix_map: PrefixMap::default(),
            current_dir,
            counter: 0,
            include_depth: 0,
            max_include_depth: 200,
            dependencies: Vec::new(),
            collect_dependencies: false,
            keep_definitions: false,
            preprocess_only: false,
            once_files: HashSet::with_capacity(DEFAULT_INCLUDE_TRACK_CAPACITY),
            guarded_files: HashMap::with_capacity(DEFAULT_INCLUDE_TRACK_CAPACITY),
            current_file_id: None,
            guard_state: IncludeGuardState::Invalid,
            compile_date,
            compile_time,
            use_builtin_headers: true,
            trigraphs: false,
            current_search_pos: None,
            lexer_mode: LexerMode::C,
            preprocessed: false,
            expansion_budget: EXPANSION_BUDGET,
            paste_stream: std::cell::Cell::new(None),
            in_if_condition: false,
            comments: Comments::Dropped,
            header_cache,
            resolve_cache: HashMap::new(),
        };

        // Include paths first: __STDC_NO_THREADS__ is decided by probing them.
        //
        // One list, in gcc's order: `-isystem` ahead of the target's own
        // directories, `-idirafter` behind them. Keeping it as a single vector
        // is what lets `#include_next`'s index walk stay coherent.
        for path in search.isystem {
            pp.system_include_paths.push(path.clone());
        }
        if !search.no_std_inc {
            for path in os::get_include_paths(target, search.sysroot) {
                pp.system_include_paths.push(path);
            }
        }
        for path in search.idirafter {
            pp.system_include_paths.push(path.clone());
        }

        pp.init_predefined_macros();

        pp
    }

    fn init_predefined_macros(&mut self) {
        // Standard C macros. c17 compiles one language -- C17 plus the GNU
        // extensions it has always provided -- so the version is fixed.
        // `-std=` cannot change it; see `classify_std`.
        self.define_macro(Macro::predefined("__STDC__", Some("1")));
        self.define_macro(Macro::predefined("__STDC_VERSION__", Some(STDC_VERSION)));
        let hosted = if crate::builtins::freestanding() {
            "0"
        } else {
            "1"
        };
        self.define_macro(Macro::predefined("__STDC_HOSTED__", Some(hosted)));

        // C17 6.10.8.3 conditional feature macros.
        //
        // __STDC_IEC_559__ claims all of Annex F, including the host
        // math library and floating environment. Native formats alone
        // do not establish that contract on any of our targets.
        self.define_macro(Macro::predefined("__STDC_ISO_10646__", Some("201706L")));

        // __STDC_UTF_16__ / __STDC_UTF_32__ describe char16_t / char32_t.
        self.define_macro(Macro::predefined("__STDC_UTF_16__", Some("1")));
        self.define_macro(Macro::predefined("__STDC_UTF_32__", Some("1")));

        // __STDC_IEC_559_COMPLEX__ is deliberately NOT defined. It asserts
        // conformance to Annex G, and G.5.1p4 is missing: an infinite operand
        // must give an infinite result even against a NaN, but
        // `CMPLX(INFINITY,0) * CMPLX(NAN,NAN)` yields NaN here.
        //
        // gcc fails that same rule and defines the macro regardless, so this
        // is a deliberate divergence: the macro is a claim about the
        // arithmetic, which does not support it. Pinned by
        // `c17_complex_infinity_rules_match_gcc`, which fails the day G.5.1
        // is implemented -- the signal to revisit this rather than inherit it.

        // C17 4p6: an implementation that does not provide <threads.h> shall
        // define __STDC_NO_THREADS__, so portable code can feature-test rather
        // than fail at the include. We bundle no threads.h and rely on the
        // host's, so this is purely a question about the host.
        if !self.host_has_threads_header() {
            self.define_macro(Macro::predefined("__STDC_NO_THREADS__", Some("1")));
        }

        // GCC compatibility macros (required by system headers).
        //
        // The claimed version is a statement about which code paths this
        // compiler can take, and it is measured rather than aspirational:
        // every version-gated path in glibc (2.39, 2.41), the Debian gate's
        // packages and CPython that a claim up to 12.4 turns on works under
        // c17. What each step turns on:
        //
        //   4.3   `bits/floatn.h`: __HAVE_FLOAT128, the `__float128` keyword
        //         and `_Complex float` with mode(TC)
        //   4.4   `<math.h>` puts isnan/isinf/isfinite/isnormal/fpclassify on
        //         the builtins
        //   4.9   __HAVE_GENERIC_SELECTION: __MATH_TG uses `_Generic`
        //   6.0   `signbit` goes to __builtin_signbit*
        //   7.0   `_Float32` .. `_Float64x` are the compiler's own types
        //   8.0   the `nonstring` attribute; glibc's own <tgmath.h> would use
        //         `__builtin_tgmath`, but the bundled <tgmath.h> is found first
        //   9.0   `copy` attribute, one-argument `_Static_assert` (gnulib);
        //         on aarch64, <math.h> declares its AdvSIMD functions with
        //         `__Float32x4_t`, `__Float64x2_t` and `aarch64_vector_pcs`
        //   10.0  the `access` attribute on ~140 glibc declarations; on
        //         aarch64, <math.h> declares its SVE functions with
        //         `__SVFloat32_t`, `__SVFloat64_t` and `__SVBool_t`
        //   11.0  `malloc(dealloc, n)` on glibc's and gnulib's allocators,
        //         `access(none)`, pthread.h's __sigsetjmp_cancel redirect,
        //         <stdbit.h> drops its pacifying casts
        //   12.0  `_FORTIFY_SOURCE=3`, which __builtin_dynamic_object_size
        //         serves
        //   12.1  gnulib's careadlinkat.c takes a pragma, where 10.1 to 12.0
        //         emit two `#warning`s when optimizing -- a `-Werror` build
        //         fails -- hence a minor of at least 1
        //
        // 13 adds nothing reachable in C17 mode but glibc's C2x <tgmath.h>
        // path, which the bundled <tgmath.h> (gcc 13's semantics) shadows.
        let [major, minor, patchlevel] = GNUC_VERSION;
        self.define_macro(Macro::predefined("__GNUC__", Some(major)));
        self.define_macro(Macro::predefined("__GNUC_MINOR__", Some(minor)));
        self.define_macro(Macro::predefined("__GNUC_PATCHLEVEL__", Some(patchlevel)));
        let version = format!(
            "\"c17 {} (gcc compatible {})\"",
            env!("CARGO_PKG_VERSION"),
            GNUC_VERSION.join(".")
        );
        self.define_macro(Macro::predefined("__VERSION__", Some(&version)));
        // Which rule a plain `inline` follows, as gcc says it: GNU89's under
        // `-fgnu89-inline`, C99's otherwise.
        let inline_rule = if crate::builtins::gnu89_inline() {
            "__GNUC_GNU_INLINE__"
        } else {
            "__GNUC_STDC_INLINE__"
        };
        self.define_macro(Macro::predefined(inline_rule, Some("1")));

        // Note: C99/C11 bool, true, false are NOT pre-defined here.
        // They should only be available after #include <stdbool.h>.
        // This matches GCC/Clang behavior. _Bool is the builtin type.

        // C11 atomic memory order constants (GCC-compatible for <stdatomic.h>)
        self.define_macro(Macro::predefined("__ATOMIC_RELAXED", Some("0")));
        self.define_macro(Macro::predefined("__ATOMIC_CONSUME", Some("1")));
        self.define_macro(Macro::predefined("__ATOMIC_ACQUIRE", Some("2")));
        self.define_macro(Macro::predefined("__ATOMIC_RELEASE", Some("3")));
        self.define_macro(Macro::predefined("__ATOMIC_ACQ_REL", Some("4")));
        self.define_macro(Macro::predefined("__ATOMIC_SEQ_CST", Some("5")));

        // Architecture macros
        for (name, value) in arch::get_arch_macros(self.target) {
            if let Some(v) = value {
                self.define_macro(Macro::predefined(name, Some(v)));
            } else {
                self.define_macro(Macro::predefined(name, None));
            }
        }

        // Integer type macros (for <stdint.h> and <stddef.h>). These expand
        // to type names, so they need to be tokenized properly.
        for (name, value) in arch::get_type_macros(self.target) {
            self.define_macro(Macro::predefined_type(&name, value));
        }

        // gcc's integer constant macros, `__INT64_C(c)` and the rest
        for (name, suffix) in arch::get_constant_fn_macros(self.target) {
            self.define_macro(Macro::predefined_constant_fn(&name, suffix));
        }

        // Integer limits, widths, sizes, constant suffixes and formats, and
        // the atomic lock-free predefines
        for (name, value) in arch::get_integer_macros(self.target)
            .into_iter()
            .chain(arch::get_atomic_macros(self.target))
        {
            self.define_macro(Macro::predefined(&name, Some(&value)));
        }

        // Additional sizeof macros
        for (name, value) in arch::get_additional_sizeof_macros(self.target) {
            self.define_macro(Macro::predefined(name, Some(value)));
        }

        // Miscellaneous macros
        for (name, value) in arch::get_misc_macros(self.target) {
            self.define_macro(Macro::predefined(name, Some(value)));
        }

        // Floating-point limit macros
        for (name, value) in arch::get_float_limit_macros(self.target) {
            self.define_macro(Macro::predefined(&name, Some(&value)));
        }

        // OS macros, including the unreserved `unix` / `linux` spellings.
        // Predefining names outside the implementation's reserved namespace is
        // a GNU extension, and this compiler is always in that mode.
        for (name, value) in os::get_os_macros(self.target) {
            self.define_macro(Macro::predefined(name, value.as_deref()));
        }

        // Builtin macros
        self.define_macro(Macro::builtin("__LINE__", BuiltinMacro::Line, false));
        self.define_macro(Macro::builtin("__FILE__", BuiltinMacro::File, false));
        self.define_macro(Macro::builtin("__DATE__", BuiltinMacro::Date, false));
        self.define_macro(Macro::builtin("__TIME__", BuiltinMacro::Time, false));
        self.define_macro(Macro::builtin("__COUNTER__", BuiltinMacro::Counter, false));
        self.define_macro(Macro::builtin(
            "__INCLUDE_LEVEL__",
            BuiltinMacro::IncludeLevel,
            false,
        ));
        self.define_macro(Macro::builtin(
            "__BASE_FILE__",
            BuiltinMacro::BaseFile,
            false,
        ));

        // Function-like builtins
        self.define_macro(Macro::builtin(
            "__has_attribute",
            BuiltinMacro::HasAttribute,
            true,
        ));
        self.define_macro(Macro::builtin(
            "__has_builtin",
            BuiltinMacro::HasBuiltin,
            true,
        ));
        self.define_macro(Macro::builtin(
            "__has_feature",
            BuiltinMacro::HasFeature,
            true,
        ));
        self.define_macro(Macro::builtin(
            "__has_extension",
            BuiltinMacro::HasExtension,
            true,
        ));
        self.define_macro(Macro::builtin(
            "__has_include",
            BuiltinMacro::HasInclude,
            true,
        ));
        self.define_macro(Macro::builtin(
            "__has_include_next",
            BuiltinMacro::HasIncludeNext,
            true,
        ));
    }

    /// Whether the host provides `<threads.h>` on any system include path.
    ///
    /// Probed rather than assumed: glibc gained it in 2.28, musl has it, and
    /// macOS still does not, so the answer varies by host even for one target.
    fn host_has_threads_header(&mut self) -> bool {
        let cache = self.header_cache.get_mut();
        self.system_include_paths
            .iter()
            .any(|dir| cache.stat_file(&Path::new(dir).join("threads.h")).is_some())
    }

    pub fn define_macro(&mut self, mac: Macro) {
        self.macros.insert(mac.name.clone(), std::rc::Rc::new(mac));
    }

    /// Process a `-include` file, as if the source began with `#include`.
    ///
    /// Named on the command line rather than written in the source, so there is
    /// no `#` to attribute it to; a `<command-line>` position stands in, the
    /// same one `-D` uses.
    pub fn include_from_cmdline(
        &mut self,
        path: &str,
        output: &mut Vec<Token>,
        idents: &mut IdentTable,
    ) {
        let stream_id = diag::init_stream("<command-line>");
        let hash = Token::new(TokenType::Special, Position::new(stream_id, 1, 1));
        // gcc's `<command-line>` has the one line, 0, and the file returns
        // to it.
        let line_zero = Position::new(stream_id, 0, 1);
        let site = IncludeSite {
            from: line_zero,
            back: line_zero,
        };

        // Searched like `#include "..."`, but from the working directory
        // rather than the source's, as gcc's `-include` is -- and named from
        // it, `./inc.h` -- then `-I`, then the system paths.
        let source_dir = std::mem::replace(&mut self.current_dir, ".".to_string());
        let found = self.find_include_file(Path::new(path), false, false);
        self.current_dir = source_dir;
        match found {
            Some((IncludeSource::File(found), pos, cached_id)) => {
                // A `-include` is a dependency exactly as a `#include` is.
                self.record_dependency(&found, pos);
                self.include_file(&found, cached_id, output, idents, &hash, site, pos)
            }
            Some((IncludeSource::Builtin(content), _, _)) => {
                self.include_builtin(path, content, output, idents, &hash, site)
            }
            None => diag::error_args(hash.pos, "'{0}': file not found", &[path]),
        }
    }

    /// Preprocess a translation unit's tokens, the `-imacros` files and then
    /// the `-include` files first.
    ///
    /// They run after `-D`/`-U`, because a header may well test what they
    /// defined, and before the source, because that is what "as if it were
    /// the first line" means. An `-imacros` file is read for its macros
    /// alone, before every `-include`, as gcc orders them: its text is
    /// thrown away.
    pub fn preprocess_unit(
        &mut self,
        tokens: Vec<Token>,
        imacros: &[String],
        pre_includes: &[String],
        idents: &mut IdentTable,
    ) -> Vec<Token> {
        // An `-imacros` file's text is thrown away, but `-E` still marks
        // entering and leaving it, as gcc's does.
        let mut included = Vec::new();
        for path in imacros {
            let mut text = Vec::new();
            self.include_from_cmdline(path, &mut text, idents);
            included.extend(text.into_iter().filter(|t| t.typ == TokenType::FileChange));
        }
        for path in pre_includes {
            self.include_from_cmdline(path, &mut included, idents);
        }
        // Where `-E` names the source again, after the command line -- but
        // not a `.i`, whose own markers name what it holds, as gcc's
        // `-fpreprocessed` has it.
        if let Some(first) = tokens.first().filter(|_| !self.preprocessed) {
            let pos = Position::new(first.pos.stream, 1, 1);
            self.mark_file_change(&mut included, FileChange::Rename, pos);
        }

        let mut output = self.preprocess(tokens, idents);
        self.report_unterminated_conditionals();

        if !included.is_empty() {
            // After the source's own `StreamBegin`, not before it. The marker
            // says where the translation unit starts, and everything
            // downstream reads the stream structure -- a `StreamBegin`
            // arriving partway through the token vector is not something any
            // consumer expects.
            let at = usize::from(matches!(
                output.first().map(|t| t.typ),
                Some(TokenType::StreamBegin)
            ));
            output.splice(at..at, included);
        }
        output
    }

    /// Take the `-I` directories, and settle the whole search chain as gcc
    /// does; see [`search_chain`].
    fn set_include_paths(&mut self, include_paths: &[String]) {
        let chain = search_chain(
            &self.iquote_include_paths,
            include_paths,
            &self.system_include_paths,
        );
        self.iquote_include_paths = chain.iquote;
        self.quote_include_paths = chain.bracket;
        self.system_include_paths = chain.system;
        self.resolve_cache.clear();
    }

    /// Apply one command-line `-D` specification.
    ///
    /// The spec is rewritten as the equivalent `#define` directive and run
    /// through the ordinary directive path, so `-D'F(x)=x+1'` gets the same
    /// parameter parsing, `#`/`##` handling and variadic support as a `#define`
    /// in source. Building an object-like macro directly made `"F(x)"` the
    /// macro *name* — a silent no-op, since no such identifier can ever be
    /// written in a translation unit.
    pub fn define_from_cmdline(&mut self, spec: &str, idents: &mut IdentTable) {
        // `-DNAME` with no `=` defines NAME as 1.
        let text = match spec.find('=') {
            Some(eq) => format!("{} {}\n", &spec[..eq], &spec[eq + 1..]),
            None => format!("{} 1\n", spec),
        };
        let (mut cursor, pos) = Self::cmdline_directive(&text, idents);
        self.handle_define(&mut cursor, idents, pos);
    }

    /// Apply one command-line `-U` operand, as the `#undef` it stands for.
    ///
    /// Through the ordinary directive path, as `-D` is, so its name is
    /// checked by the same rule: `-U 1x` is "macro names must be
    /// identifiers", and `-U a-b` undefines `a` with a warning about `-b`,
    /// as in gcc.
    fn undef_from_cmdline(&mut self, name: &str, idents: &mut IdentTable) {
        let (mut cursor, pos) = Self::cmdline_directive(&format!("{name}\n"), idents);
        self.handle_undef(&mut cursor, idents, pos);
    }

    /// The operand tokens of a directive given on the command line, and the
    /// position a malformed one is reported at.
    fn cmdline_directive(text: &str, idents: &mut IdentTable) -> (TokenCursor, Position) {
        let stream_id = diag::init_stream("<command-line>");
        let tokens = {
            let mut tokenizer = Tokenizer::new(text.as_bytes(), stream_id, idents);
            tokenizer.tokenize()
        };
        // handle_define expects to start at the macro name, and stream markers
        // would be taken for one.
        //
        // The line flags are cleared too. A `-D` is one directive however the
        // shell wrapped it, but its first token is the first token of its own
        // buffer and so is flagged as beginning a line -- which the operand's
        // same-line check then reads as `#define` with nothing after it.
        // `-DGITVERSION="..."`, which CPython's build passes, was rejected.
        let cursor = TokenCursor::new(
            tokens
                .into_iter()
                .filter(|t| !matches!(t.typ, TokenType::StreamBegin | TokenType::StreamEnd))
                .map(|mut t| {
                    t.pos.set_newline(false);
                    t
                })
                .collect(),
        );
        // A command-line directive has no `#` to blame, so a malformed one is
        // reported at the start of the synthesized directive.
        let pos = cursor
            .peek()
            .map(|t| t.pos)
            .unwrap_or_else(|| Position::new(stream_id, 1, 1));
        (cursor, pos)
    }

    pub fn undef_macro(&mut self, name: &str) {
        self.macros.remove(name);
    }

    /// `-undef`: drop every predefined macro but those the C standard names
    /// (C17 6.10.8), as gcc does -- nothing of the target, the system or the
    /// compiler is left: no `__GNUC__`, `__x86_64__`, `linux` or `unix`. The
    /// dynamic ones (`__LINE__`, `__FILE__`, `__has_include`) are operators
    /// more than macros, and gcc keeps them too.
    pub(crate) fn keep_only_standard_macros(&mut self) {
        const STANDARD: &[&str] = &[
            "__STDC__",
            "__STDC_HOSTED__",
            "__STDC_ISO_10646__",
            "__STDC_NO_THREADS__",
            "__STDC_UTF_16__",
            "__STDC_UTF_32__",
            "__STDC_VERSION__",
        ];
        self.macros
            .retain(|name, mac| mac.builtin.is_some() || STANDARD.contains(&name.as_str()));
    }

    /// Apply the command line's `-D` and then its `-U` options.
    ///
    /// POSIX c17: "The -D option has lower precedence than the -U option.
    /// That is, if name is used in both a -U and a -D option, name shall be
    /// undefined regardless of the order of the options." A `-D` of a name
    /// some `-U` names is therefore not applied at all, so a second `-D` of
    /// that name redefines nothing and is not reported: zstd builds its
    /// programs with `-DZSTD_LEGACY_SUPPORT=5 -UZSTD_LEGACY_SUPPORT
    /// -DZSTD_LEGACY_SUPPORT=0` under `-Werror`.
    ///
    /// Returns the directives applied, as `-dD` writes them, in order.
    fn apply_cmdline_macros(
        &mut self,
        defines: &[String],
        undefines: &[String],
        idents: &mut IdentTable,
    ) -> Vec<String> {
        let mut applied = Vec::new();
        for def in defines {
            let name_end = def.find(['=', '(']).unwrap_or(def.len());
            let name = &def[..name_end];
            if !undefines.iter().any(|u| u == name) {
                self.define_from_cmdline(def, idents);
                if let Some(mac) = self.macros.get(name).cloned() {
                    applied.push(self.render_definition(&mac, idents));
                }
            }
        }
        for undef in undefines {
            self.undef_from_cmdline(undef, idents);
            applied.push(format!("#undef {undef}"));
        }
        applied
    }

    /// Check if a macro is defined
    pub fn is_defined(&self, name: &str) -> bool {
        self.macros.contains_key(name)
    }

    /// The `<paste>` stream id, created once.
    fn paste_stream(&self) -> u32 {
        match self.paste_stream.get() {
            Some(id) => id,
            None => {
                let id = diag::init_stream("<paste>");
                self.paste_stream.set(Some(id));
                id
            }
        }
    }

    /// Check if we're currently skipping tokens
    fn is_skipping(&self) -> bool {
        self.cond_stack
            .last()
            .map(|c| c.state != CondState::Active)
            .unwrap_or(false)
    }

    /// Process tokens through the preprocessor (sub-stream / top-level entry).
    ///
    /// Preserves `self.guard_state` across recursive sub-stream calls (macro
    /// argument pre-expansion, `#if` controlling expressions, etc.) so they
    /// never interfere with the enclosing file's include-guard tracking.
    pub fn preprocess(&mut self, tokens: Vec<Token>, idents: &mut IdentTable) -> Vec<Token> {
        self.preprocess_with_active(tokens, &[], idents)
    }

    /// Like [`preprocess`](Self::preprocess), but inherits `active` disabled
    /// macro names from an enclosing expansion (used during function-like
    /// macro argument pre-expansion).
    pub(super) fn preprocess_with_active(
        &mut self,
        tokens: Vec<Token>,
        active: &[StringId],
        idents: &mut IdentTable,
    ) -> Vec<Token> {
        self.preprocess_with_active_trailing(tokens, active, idents)
            .0
    }

    pub(super) fn preprocess_with_active_trailing(
        &mut self,
        tokens: Vec<Token>,
        active: &[StringId],
        idents: &mut IdentTable,
    ) -> (Vec<Token>, bool) {
        let saved = std::mem::replace(&mut self.guard_state, IncludeGuardState::Invalid);
        let out = self.preprocess_inner_with_trailing(tokens, active, idents);
        self.guard_state = saved;
        out
    }

    /// Process an included file's tokens while tracking whether the entire
    /// file is a single guarded `#ifndef`/`#if !defined` ... `#endif` group.
    pub(super) fn preprocess_included_file(
        &mut self,
        tokens: Vec<Token>,
        idents: &mut IdentTable,
    ) -> (Vec<Token>, Option<String>) {
        let saved = std::mem::replace(&mut self.guard_state, IncludeGuardState::Outside);
        let out = self.preprocess_inner(tokens, &[], idents);
        let final_state = std::mem::replace(&mut self.guard_state, saved);
        let guard = match final_state {
            IncludeGuardState::Closed(g) if self.cond_stack.is_empty() => Some(g),
            _ => None,
        };
        (out, guard)
    }

    fn preprocess_inner(
        &mut self,
        tokens: Vec<Token>,
        active: &[StringId],
        idents: &mut IdentTable,
    ) -> Vec<Token> {
        self.preprocess_inner_with_trailing(tokens, active, idents)
            .0
    }

    fn preprocess_inner_with_trailing(
        &mut self,
        tokens: Vec<Token>,
        active: &[StringId],
        idents: &mut IdentTable,
    ) -> (Vec<Token>, bool) {
        let mut output = Vec::new();
        // Tracks `defined X` / `defined ( X )` so the operand escapes macro
        // expansion; inert outside a controlling expression.
        let mut defined_scan = DefinedScan::Idle;
        let mut cursor = TokenCursor::new_with_active(tokens, active);
        // A directive just handled, whose line's comments `-C` drops with it.
        let mut on_directive_line = false;

        while let Some(token) = cursor.next_or_comment() {
            if token.typ == TokenType::Comment {
                // `-C`: a comment of the text, where it stands.
                on_directive_line &= !token.pos.newline();
                if !on_directive_line && !self.is_skipping() && !self.in_if_condition {
                    output.push(token);
                }
                continue;
            }
            on_directive_line = false;

            if !matches!(token.typ, TokenType::StreamBegin | TokenType::StreamEnd)
                && !(token.typ == TokenType::Special && self.is_file_directive(&token, &cursor))
                && self.cond_stack.is_empty()
            {
                self.guard_state = IncludeGuardState::Invalid;
            }

            match token.typ {
                TokenType::StreamBegin | TokenType::StreamEnd => {
                    // Pass through stream markers
                    output.push(token);
                }

                TokenType::Special => {
                    // `#` at start of line, from the file: a directive.
                    if self.is_file_directive(&token, &cursor) {
                        self.handle_directive(&mut cursor, &token, &mut output, idents);
                        on_directive_line = true;
                        continue;
                    }
                    if !self.is_skipping() {
                        if self.in_if_condition {
                            defined_scan = defined_scan.punctuator(&token);
                        }
                        output.push(token);
                    }
                }

                TokenType::Ident => {
                    if self.is_skipping() {
                        continue;
                    }
                    // The operand of `defined` is not expanded (C17 6.10.1p1).
                    if self.in_if_condition {
                        let (next, protect) = defined_scan.identifier(&token, idents);
                        defined_scan = next;
                        if protect {
                            output.push(token);
                            continue;
                        }
                    }
                    // In an already-preprocessed file every macro has already
                    // been expanded, so nothing here is a macro name: not a
                    // `#define` recorded above (GCC records them for debug
                    // info but never substitutes), not a `-D` from the command
                    // line, and not a predefined `__LINE__` or `__STDC__`.
                    // `_Pragma` is a phase-4 operator and is likewise spent --
                    // `c17 -E` has already lowered it to a `#pragma` line.
                    if self.preprocessed {
                        output.push(token);
                        continue;
                    }
                    // Check for macro expansion
                    if let TokenValue::Ident(id) = &token.value {
                        if let Some(name) = idents.get_opt(*id) {
                            // Everything that can reject this token is decided
                            // against the interned name, before it is copied.
                            // Almost every identifier in a translation unit is
                            // not a macro, and copying each one to find that
                            // out was an allocation per identifier -- the cost
                            // was paid by programs that define no macros at
                            // all. The copy is needed only past this point,
                            // because expanding wants `idents` mutably.
                            if cursor.provenance() == Provenance::Main {
                                Self::warn_stray_va_args(&token, idents);
                            }
                            let is_pragma = name == "_Pragma";
                            let is_macro = self.macros.contains_key(name);
                            let hidden = token.no_expand;

                            // Handle the _Pragma operator (C99):
                            // `_Pragma("string")` is `#pragma string`.
                            if is_pragma {
                                self.handle_pragma_operator(
                                    &mut cursor,
                                    &mut output,
                                    token.pos,
                                    idents,
                                );
                                continue;
                            }

                            // Per C99 6.10.3.4, a macro name that its own
                            // expansion put here is not expanded again.
                            if !is_macro || hidden {
                                output.push(token);
                                continue;
                            }
                            let macro_id = *id;
                            let name = name.to_string();

                            if let Some(expanded) =
                                self.try_expand_macro(&name, &token, &mut cursor, idents)
                            {
                                // Put the expansion back in front of the file
                                // rather than into the output, and do not
                                // advance: C17 6.10.3.4 EXAMPLE 3 needs an
                                // expansion that ends mid-call to finish it
                                // from the rest of the file. See
                                // `TokenCursor::push_expansion_for` for the
                                // spacing and active-macro scoping that ride
                                // along with it.
                                if !self.charge_expansion(token.pos) {
                                    output.push(token);
                                    continue;
                                }
                                cursor.push_expansion_for(
                                    expanded.tokens,
                                    token.pos.whitespace(),
                                    token.pos.newline(),
                                    expanded.trailing_ws,
                                    Some(macro_id),
                                );
                                continue;
                            }
                        }
                    }
                    output.push(token);
                }

                _ => {
                    if !self.is_skipping() {
                        if self.in_if_condition {
                            defined_scan = DefinedScan::Idle;
                        }
                        output.push(token);
                    }
                }
            }
        }

        (output, cursor.has_pending_whitespace())
    }

    /// Macro-replace what `cursor` holds next until it no longer starts with
    /// a macro invocation, for an operator that reads its operand token by
    /// token rather than through the main loop: gcc's `_Pragma` operand gets
    /// the replacement the main loop would give it. A name that turns out
    /// not to be an invocation goes back where it came from.
    pub(super) fn expand_ahead(&mut self, cursor: &mut TokenCursor, idents: &mut IdentTable) {
        loop {
            let Some(token) = cursor.peek() else {
                return;
            };
            let TokenValue::Ident(id) = &token.value else {
                return;
            };
            let macro_id = *id;
            let Some(name) = idents.get_opt(macro_id) else {
                return;
            };
            if !self.macros.contains_key(name) || token.no_expand {
                return;
            }
            let name = name.to_string();
            let token = cursor.next().expect("peeked");
            let from_file = cursor.provenance() == Provenance::Main;
            if token.no_expand {
                let (whitespace, newline) = (token.pos.whitespace(), token.pos.newline());
                if from_file {
                    cursor.unread(vec![token]);
                } else {
                    cursor.push_expansion(vec![token], whitespace, newline);
                }
                return;
            }
            match self.try_expand_macro(&name, &token, cursor, idents) {
                Some(expanded) if self.charge_expansion(token.pos) => {
                    cursor.push_expansion_for(
                        expanded.tokens,
                        token.pos.whitespace(),
                        token.pos.newline(),
                        expanded.trailing_ws,
                        Some(macro_id),
                    );
                }
                _ => {
                    let (whitespace, newline) = (token.pos.whitespace(), token.pos.newline());
                    if from_file {
                        cursor.unread(vec![token]);
                    } else {
                        cursor.push_expansion(vec![token], whitespace, newline);
                    }
                    return;
                }
            }
        }
    }

    /// Account for one expansion, and say whether it may proceed.
    ///
    /// Reports once, then keeps returning false so the rest of the file is
    /// emitted without expansion rather than producing one error per token.
    fn charge_expansion(&mut self, pos: Position) -> bool {
        if self.expansion_budget == 0 {
            return false;
        }
        self.expansion_budget -= 1;
        if self.expansion_budget == 0 {
            diag::error(
                pos,
                &gettext("macro expansion is not terminating; giving up"),
            );
            return false;
        }
        true
    }

    /// Warn about `#if` groups the file never closed.
    ///
    /// This belongs to the whole pass, not to one call of it: `preprocess` is
    /// still re-entered for an argument's own macro replacement and for an
    /// included file, and only the outermost caller knows the run is over.
    ///
    /// An included file's leftover groups are not reported, because
    /// `include_file` swaps the conditional stack out around it and drops
    /// whatever is left. gcc does diagnose that; changing it is a separate
    /// question from this one.
    fn report_unterminated_conditionals(&mut self) {
        for cond in std::mem::take(&mut self.cond_stack) {
            diag::error(cond.pos, &gettext("unterminated #if"));
        }
    }

    /// The string-literal payload a file-name macro expands to: `name`
    /// through `-fmacro-prefix-map`, spelled with its `"` and `\` escaped.
    /// Both `__FILE__` and `__BASE_FILE__` come here, so the two cannot be
    /// mapped differently.
    fn file_macro_payload(&self, name: &str) -> String {
        escape_c_string(&literal_payload(&self.macro_prefix_map.apply(name)))
    }

    /// Establish that the physical line after `directive_end` is line `line`
    /// of `name` (or of the file currently in effect at `directive_end`): what
    /// `#line` (C17 6.10.4) and a `# N "file"` linemarker both mean.
    ///
    /// Positions remain immutable physical coordinates throughout preprocessing;
    /// this appends a per-stream line-map entry consulted whenever a presumed
    /// location is needed (diagnostics, `__LINE__`, `__FILE__`, `-E`, DWARF).
    ///
    /// Returns `(target_stream, next_physical_pos)`.
    fn set_line_marker(
        &mut self,
        directive_end: Position,
        line: u32,
        name: Option<String>,
        is_system: bool,
    ) -> (u32, Position) {
        let origin = directive_end.stream;
        let target = match name {
            Some(name) => diag::find_or_add_stream(&name),
            None => diag::resolve_position(directive_end).0,
        };
        if target != origin {
            diag::set_stream_system(target, is_system);
        }
        let next_phys_line = directive_end.line.saturating_add(1);
        diag::add_line_map(
            origin,
            next_phys_line,
            target,
            line,
            is_system,
            &self.current_file,
        );
        (target, Position::new(origin, next_phys_line, 1))
    }

    /// For `-E`, which writes a line marker for it, put a change of file at
    /// `pos` in the output.
    fn mark_file_change(&self, output: &mut Vec<Token>, change: FileChange, pos: Position) {
        if self.preprocess_only {
            output.push(Token::with_value(
                TokenType::FileChange,
                pos,
                TokenValue::FileChange(change),
            ));
        }
    }

    /// A `#define`'s replacement list: the rest of the line, with its
    /// comments under `-CC`. A `//` comment becomes a `/* */` one, as gcc
    /// writes it, so that what follows an expansion on its line stays there.
    fn collect_macro_body(&self, iter: &mut TokenCursor) -> Vec<Token> {
        if self.comments != Comments::InTextAndMacros {
            return self.collect_to_eol(iter);
        }
        let mut tokens = Vec::new();
        while iter.peek_or_comment().is_some_and(|t| !t.pos.newline()) {
            let Some(mut token) = iter.next_or_comment() else {
                break;
            };
            block_comment(&mut token);
            tokens.push(token);
        }
        tokens
    }

    /// Collect tokens until end of line
    fn collect_to_eol(&self, iter: &mut TokenCursor) -> Vec<Token> {
        let mut tokens = Vec::new();
        while let Some(token) = iter.peek() {
            if token.pos.newline() {
                break;
            }
            tokens.push(iter.next().unwrap());
        }
        tokens
    }

    fn push_conditional(&mut self, condition: bool, pos: Position) {
        // If we're already skipping, new conditional starts in skip mode
        let parent_skipping = self.is_skipping();

        let state = if parent_skipping {
            CondState::Skipping
        } else if condition {
            CondState::Active
        } else {
            CondState::Skipping
        };

        self.cond_stack.push(Conditional {
            state,
            enclosing_skipping: parent_skipping,
            // When parent is skipping, mark had_true so #else/#elif won't activate
            had_true: parent_skipping || condition,
            seen_else: false,
            pos,
        });
    }

    /// Evaluate a controlling expression (C17 6.10.1).
    ///
    /// `directive_pos` is where to blame an expression that is missing
    /// altogether. A rejected expression is false, so the group is skipped and
    /// the error is what the user acts on; recovering to "whatever the parser
    /// happened to compute" would compile the wrong half of a file in silence.
    fn evaluate_expression(
        &self,
        tokens: &[Token],
        idents: &IdentTable,
        directive_pos: Position,
    ) -> bool {
        if tokens.is_empty() {
            diag::error(directive_pos, &gettext("#if with no expression"));
            return false;
        }
        let mut evaluator = ExprEvaluator::new(self, idents);
        let value = evaluator.evaluate(tokens);
        evaluator.check_fully_consumed();
        !evaluator.had_error && value.is_true()
    }

    fn token_to_string(&self, token: &Token, idents: &IdentTable) -> String {
        match &token.value {
            TokenValue::Ident(id) => idents.get_opt(*id).unwrap_or("").to_string(),
            TokenValue::Number(n) => n.clone(),
            TokenValue::String(s) => payload_text(s),
            TokenValue::Special(code) => crate::token::lexer::show_special(*code),
            _ => String::new(),
        }
    }

    /// Reduce `#pragma pack(...)`'s tokens to `PragmaTok`s and read them.
    fn parse_pack_pragma(
        &mut self,
        iter: &mut TokenCursor,
        idents: &IdentTable,
        pos: Position,
    ) -> Option<PackAction> {
        let mut toks = Vec::new();
        while let Some(tok) = iter.peek() {
            if tok.pos.newline() && !toks.is_empty() {
                break;
            }
            let reduced = match &tok.value {
                TokenValue::Ident(id) => PragmaTok::Word(idents.get_opt(*id)?.to_string()),
                TokenValue::Number(n) => PragmaTok::Num(n.clone()),
                TokenValue::Special(c) => PragmaTok::Punct(char::from_u32(*c)?),
                _ => break,
            };
            let closing = reduced == PragmaTok::Punct(')');
            toks.push(reduced);
            iter.next();
            if closing {
                break;
            }
        }
        parse_pack_body(&toks, pos)
    }
}

// Expression Evaluator for #if

/// A value in a `#if` expression.
///
/// C17 6.10.1p4 requires `#if` arithmetic to be done in `intmax_t` and
/// `uintmax_t`, which is 64-bit on every target here. Both domains are carried
/// in an `i128` so a `u64` value is representable exactly and *signed*
/// comparison of the carrier is already the correct unsigned comparison once
/// both sides have been promoted. Results are wrapped back to 64 bits after
/// every operation, so overflow behaves as it does in the target's arithmetic.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
struct PpValue {
    /// The value: a sign-extended i64 when signed, a zero-extended u64 when not.
    v: i128,
    unsigned: bool,
}

impl PpValue {
    fn signed(v: i128) -> Self {
        PpValue {
            v: v as i64 as i128,
            unsigned: false,
        }
    }

    fn unsigned(v: i128) -> Self {
        PpValue {
            v: v as u64 as i128,
            unsigned: true,
        }
    }

    fn from_parts(v: i128, unsigned: bool) -> Self {
        if unsigned {
            Self::unsigned(v)
        } else {
            Self::signed(v)
        }
    }

    fn is_true(self) -> bool {
        self.v != 0
    }

    /// The carrier, for operations that do not apply the usual conversions.
    fn raw(self) -> i128 {
        self.v
    }

    /// The signed result `v` of an operation computed exactly, and whether it
    /// overflowed `intmax_t`. An unsigned result wraps by definition.
    fn checked(v: i128, unsigned: bool) -> (Self, bool) {
        let value = Self::from_parts(v, unsigned);
        (value, !unsigned && value.v != v)
    }

    /// `self << count`, or `>>` when `left` is false, as gcc evaluates it: a
    /// negative count shifts the other way, and a count of 64 or more shifts
    /// every bit out. Only a signed left shift can overflow -- when the
    /// result, shifted back, is not the value it started from.
    fn shift(self, count: PpValue, left: bool) -> (Self, bool) {
        let (left, n) = if !count.unsigned && count.v < 0 {
            (!left, count.v.unsigned_abs())
        } else {
            (left, count.v as u128)
        };
        let n = u32::try_from(n).unwrap_or(u32::MAX);
        if self.unsigned {
            let u = self.v as u64;
            let v = if n >= 64 {
                0
            } else if left {
                u << n
            } else {
                u >> n
            };
            return (Self::unsigned(i128::from(v)), false);
        }
        let a = self.v as i64;
        if !left {
            let v = if n >= 64 { a >> 63 } else { a >> n };
            return (Self::signed(i128::from(v)), false);
        }
        if n >= 64 {
            return (Self::signed(0), a != 0);
        }
        let v = a << n;
        (Self::signed(i128::from(v)), v >> n != a)
    }

    /// Apply the usual arithmetic conversions: if either operand is unsigned,
    /// both are taken in the unsigned domain and so is the result.
    fn promote(a: PpValue, b: PpValue) -> (i128, i128, bool) {
        if a.unsigned || b.unsigned {
            (a.v as u64 as i128, b.v as u64 as i128, true)
        } else {
            (a.v, b.v, false)
        }
    }
}

struct ExprEvaluator<'a, 'b> {
    pp: &'a Preprocessor<'b>,
    idents: &'a IdentTable,
    tokens: Vec<Token>,
    pos: usize,
    /// Set while parsing a short-circuited operand, whose diagnostics must not
    /// fire — the whole point of `&&`/`||` not evaluating that side.
    suppressed: bool,
    /// Set once anything in the expression was rejected. The controlling
    /// expression then counts as false rather than as whatever the recovery
    /// path happened to compute.
    had_error: bool,
    /// Current nesting depth inside `expr_ternary`, bounded by
    /// `MAX_IF_EXPR_DEPTH` so pathological parenthesized `#if` lines diagnose
    /// cleanly instead of overflowing the stack.
    depth: u32,
}

/// Maximum nesting depth of `#if` / `#elif` expressions.
/// Each level of `(...)` spans the 13 precedence levels, so 256 levels stay
/// well within even a default 2 MiB debug stack while exceeding C17's 63-level
/// minimum translation limit (5.2.4.1) by 4x.
const MAX_IF_EXPR_DEPTH: u32 = 256;

impl<'a, 'b> ExprEvaluator<'a, 'b> {
    fn new(pp: &'a Preprocessor<'b>, idents: &'a IdentTable) -> Self {
        Self {
            pp,
            idents,
            tokens: Vec::new(),
            pos: 0,
            suppressed: false,
            had_error: false,
            depth: 0,
        }
    }

    fn evaluate(&mut self, tokens: &[Token]) -> PpValue {
        self.tokens = tokens.to_vec();
        self.pos = 0;
        self.depth = 0;
        self.expr_ternary()
    }

    /// Reject the expression, unless this operand is being skipped by a
    /// short-circuit — `#if 0 && (1` must stay quiet for the same reason
    /// `#if 0 && 1/0` does.
    fn err(&mut self, pos: Position, msg: &str) {
        if self.suppressed {
            return;
        }
        self.had_error = true;
        diag::error(pos, msg);
    }

    /// Same, for a diagnostic that names the offending token.
    fn err_token(&mut self, pos: Position, template: &str, arg: &str) {
        if self.suppressed {
            return;
        }
        self.had_error = true;
        diag::error_args(pos, template, &[arg]);
    }

    /// gcc's default pedwarn for an evaluated operation whose signed result
    /// does not fit `intmax_t` -- undefined in C, and wrapped here.
    fn overflow(&self, overflowed: bool, pos: Position) {
        if overflowed && !self.suppressed {
            diag::pedwarn_default(pos, &gettext("integer overflow in preprocessor expression"));
        }
    }

    /// C17 6.10.1p4: the line is *one* controlling expression. Anything left
    /// over is a typo the user wants to hear about.
    fn check_fully_consumed(&mut self) {
        if self.had_error || self.pos >= self.tokens.len() {
            return;
        }
        let tok = self.tokens[self.pos].clone();
        let spelling = self.spell(&tok);
        // Two different mistakes, as gcc distinguishes them: an operand with
        // no operator joining it on (`#if 1 2`), versus a token that has no
        // meaning in a controlling expression at all (`#if X = 2`).
        if matches!(tok.typ, TokenType::Special) {
            self.err_token(
                tok.pos,
                "token \"{0}\" is not valid in preprocessor expressions",
                &spelling,
            );
        } else {
            self.err_token(
                tok.pos,
                "missing binary operator before token \"{0}\"",
                &spelling,
            );
        }
    }

    /// How a token should be named in a diagnostic.
    fn spell(&self, tok: &Token) -> String {
        self.pp.token_to_string(tok, self.idents)
    }

    /// The position to blame when the expression ran out of tokens.
    fn here(&self) -> Position {
        match self.current() {
            Some(tok) => tok.pos,
            None => self.tokens.last().map(|t| t.pos).unwrap_or_default(),
        }
    }

    fn current(&self) -> Option<&Token> {
        self.tokens.get(self.pos)
    }

    fn advance(&mut self) {
        self.pos += 1;
    }

    fn is_special(&self, expected: u32) -> bool {
        if let Some(tok) = self.current() {
            if let TokenValue::Special(code) = &tok.value {
                return *code == expected;
            }
        }
        false
    }

    // Operator precedence (lowest to highest):
    // ?: || && | ^ & ==/!= relational shift additive multiplicative unary

    /// Ternary operator has lowest precedence: cond ? true_val : false_val
    ///
    /// C17 6.5.15p4: only the chosen arm is evaluated, so the other is parsed
    /// with its diagnostics suppressed, as `&&` and `||` do theirs -- `#if 1 ?
    /// 2 : 1/0` is valid. The result still has the type the usual arithmetic
    /// conversions give both arms (p5): `1 ? -1 : 0u` is a large unsigned.
    fn expr_ternary(&mut self) -> PpValue {
        if self.depth >= MAX_IF_EXPR_DEPTH {
            // Diagnose depth overflow even inside a short-circuited operand:
            // consuming the rest of the line without an error would silently
            // swallow trailing `|| 1` / `&& 0` terms.
            if !self.had_error {
                let pos = self.here();
                self.had_error = true;
                diag::error(pos, &gettext("preprocessor expression nested too deeply"));
            }
            self.pos = self.tokens.len();
            return PpValue::signed(0);
        }
        self.depth += 1;
        let cond = self.expr_or();
        if !self.is_special(b'?' as u32) {
            self.depth -= 1;
            return cond;
        }
        self.advance();
        let true_val = self.expr_ternary_arm(cond.is_true());
        if self.is_special(b':' as u32) {
            self.advance();
        } else {
            let pos = self.here();
            self.err(pos, &gettext("expected ':' in conditional expression"));
        }
        let false_val = self.expr_ternary_arm(!cond.is_true());
        self.depth -= 1;
        let (t, f, unsigned) = PpValue::promote(true_val, false_val);
        PpValue::from_parts(if cond.is_true() { t } else { f }, unsigned)
    }

    /// One arm of `?:`, evaluated only when `taken`.
    fn expr_ternary_arm(&mut self, taken: bool) -> PpValue {
        let saved = self.suppressed;
        self.suppressed |= !taken;
        let value = self.expr_ternary();
        self.suppressed = saved;
        value
    }

    fn expr_or(&mut self) -> PpValue {
        let mut left = self.expr_and();
        while self.is_special(SpecialToken::LogicalOr as u32) {
            self.advance();
            // C17 6.5.14p4: the right operand is not evaluated if the left
            // compares unequal to 0. Parsing must still consume it.
            if left.is_true() {
                self.skip_expr_and();
                left = PpValue::signed(1);
            } else {
                let right = self.expr_and();
                left = PpValue::signed(i128::from(right.is_true()));
            }
        }
        left
    }

    fn expr_and(&mut self) -> PpValue {
        let mut left = self.expr_bitor();
        while self.is_special(SpecialToken::LogicalAnd as u32) {
            self.advance();
            // C17 6.5.13p4: the right operand is not evaluated if the left
            // compares equal to 0.
            if left.is_true() {
                let right = self.expr_bitor();
                left = PpValue::signed(i128::from(right.is_true()));
            } else {
                self.skip_expr_bitor();
                left = PpValue::signed(0);
            }
        }
        left
    }

    /// Parse and discard an `&&` operand, for the short-circuited case.
    fn skip_expr_and(&mut self) {
        let saved = self.suppressed;
        self.suppressed = true;
        let _ = self.expr_and();
        self.suppressed = saved;
    }

    /// Parse and discard a `||` operand, for the short-circuited case.
    fn skip_expr_bitor(&mut self) {
        let saved = self.suppressed;
        self.suppressed = true;
        let _ = self.expr_bitor();
        self.suppressed = saved;
    }

    fn expr_bitor(&mut self) -> PpValue {
        let mut left = self.expr_bitxor();
        while self.is_special(b'|' as u32) {
            self.advance();
            let right = self.expr_bitxor();
            let (a, b, u) = PpValue::promote(left, right);
            left = PpValue::from_parts(a | b, u);
        }
        left
    }

    fn expr_bitxor(&mut self) -> PpValue {
        let mut left = self.expr_bitand();
        while self.is_special(b'^' as u32) {
            self.advance();
            let right = self.expr_bitand();
            let (a, b, u) = PpValue::promote(left, right);
            left = PpValue::from_parts(a ^ b, u);
        }
        left
    }

    fn expr_bitand(&mut self) -> PpValue {
        let mut left = self.expr_equality();
        while self.is_special(b'&' as u32) {
            self.advance();
            let right = self.expr_equality();
            let (a, b, u) = PpValue::promote(left, right);
            left = PpValue::from_parts(a & b, u);
        }
        left
    }

    fn expr_equality(&mut self) -> PpValue {
        let mut left = self.expr_relational();
        loop {
            if self.is_special(SpecialToken::Equal as u32) {
                self.advance();
                let right = self.expr_relational();
                let (a, b, _) = PpValue::promote(left, right);
                left = PpValue::signed(i128::from(a == b));
            } else if self.is_special(SpecialToken::NotEqual as u32) {
                self.advance();
                let right = self.expr_relational();
                let (a, b, _) = PpValue::promote(left, right);
                left = PpValue::signed(i128::from(a != b));
            } else {
                break;
            }
        }
        left
    }

    fn expr_relational(&mut self) -> PpValue {
        // `promote` puts both operands in the same domain first, so a plain
        // i128 comparison is already the unsigned one when either side is
        // unsigned — that is the point of carrying values in the wider type.
        const LT: u32 = b'<' as u32;
        const GT: u32 = b'>' as u32;
        let lte = SpecialToken::Lte as u32;
        let gte = SpecialToken::Gte as u32;

        let mut left = self.expr_shift();
        loop {
            let op = [LT, GT, lte, gte].into_iter().find(|&t| self.is_special(t));
            let Some(op) = op else { break };
            self.advance();
            let right = self.expr_shift();
            let (a, b, _) = PpValue::promote(left, right);
            let result = match op {
                LT => a < b,
                GT => a > b,
                t if t == lte => a <= b,
                _ => a >= b,
            };
            left = PpValue::signed(i128::from(result));
        }
        left
    }

    fn expr_shift(&mut self) -> PpValue {
        let mut left = self.expr_additive();
        loop {
            let is_left = self.is_special(SpecialToken::LeftShift as u32);
            if !is_left && !self.is_special(SpecialToken::RightShift as u32) {
                break;
            }
            let op_pos = self.here();
            self.advance();
            let right = self.expr_additive();
            // A shift does not apply the usual arithmetic conversions: the
            // result takes the left operand's type (C17 6.5.7p3). A count
            // outside [0, 64) is undefined; c17 gives gcc's value, and gcc's
            // warning where bits of a signed value are lost.
            let (v, overflowed) = left.shift(right, is_left);
            self.overflow(overflowed, op_pos);
            left = v;
        }
        left
    }

    fn expr_additive(&mut self) -> PpValue {
        let mut left = self.expr_multiplicative();
        loop {
            let is_add = self.is_special(b'+' as u32);
            if !is_add && !self.is_special(b'-' as u32) {
                break;
            }
            let op_pos = self.here();
            self.advance();
            let right = self.expr_multiplicative();
            let (a, b, u) = PpValue::promote(left, right);
            // Exact in the 128-bit carrier, so `checked` sees any overflow.
            let v = if is_add { a + b } else { a - b };
            let (v, overflowed) = PpValue::checked(v, u);
            self.overflow(overflowed, op_pos);
            left = v;
        }
        left
    }

    fn expr_multiplicative(&mut self) -> PpValue {
        let mut left = self.expr_unary();
        loop {
            let op = if self.is_special(b'*' as u32) {
                b'*'
            } else if self.is_special(b'/' as u32) {
                b'/'
            } else if self.is_special(b'%' as u32) {
                b'%'
            } else {
                break;
            };
            // Capture the operator's own position: by the time the divisor is
            // known, `current()` has moved past the end of the expression.
            let op_pos = self.current().map(|t| t.pos).unwrap_or_default();
            self.advance();
            let right = self.expr_unary();
            let (a, b, u) = PpValue::promote(left, right);
            // A signed product is exact in the 128-bit carrier, so `checked`
            // sees any overflow; an unsigned one can exceed it, but wrapping
            // keeps the low 64 bits, which are all an unsigned result has.
            // `%` cannot overflow: gcc gives `INTMAX_MIN % -1` as 0, quietly.
            let v = match op {
                b'*' => a.wrapping_mul(b),
                _ if b == 0 => {
                    // Only diagnose when this operand is actually reached; a
                    // short-circuited `#if defined(X) && 1/X` must stay quiet.
                    if !self.suppressed {
                        diag::error(
                            op_pos,
                            &gettext("division by zero in preprocessor expression"),
                        );
                    }
                    0
                }
                b'/' => a / b,
                _ => a % b,
            };
            let (v, overflowed) = PpValue::checked(v, u);
            self.overflow(overflowed, op_pos);
            left = v;
        }
        left
    }

    fn expr_unary(&mut self) -> PpValue {
        // Parse unary prefix operators iteratively so long chains of `!`, `~`,
        // `-`, `+` consume no recursion frames.
        let mut ops: Vec<(u8, Position)> = Vec::new();
        loop {
            let op = if self.is_special(b'!' as u32) {
                b'!'
            } else if self.is_special(b'~' as u32) {
                b'~'
            } else if self.is_special(b'-' as u32) {
                b'-'
            } else if self.is_special(b'+' as u32) {
                b'+'
            } else {
                break;
            };
            let op_pos = self.here();
            self.advance();
            ops.push((op, op_pos));
        }
        let mut val = self.expr_primary();
        for (op, op_pos) in ops.into_iter().rev() {
            val = match op {
                b'!' => PpValue::signed(i128::from(!val.is_true())),
                b'~' => PpValue::from_parts(!val.raw(), val.unsigned),
                b'-' => {
                    let (v, overflowed) = PpValue::checked(-val.raw(), val.unsigned);
                    self.overflow(overflowed, op_pos);
                    v
                }
                _ => val,
            };
        }
        val
    }

    fn expr_primary(&mut self) -> PpValue {
        // `defined`, `__has_attribute`, `__has_builtin`, `__has_feature`,
        // `__has_extension`, `__has_include`, and `__has_include_next` are
        // evaluated to `0`/`1` before `ExprEvaluator` runs.

        // Handle parenthesized expression
        if self.is_special(b'(' as u32) {
            self.advance();
            let val = self.expr_ternary();
            if self.is_special(b')' as u32) {
                self.advance();
            } else {
                let pos = self.here();
                self.err(pos, &gettext("missing ')' in expression"));
            }
            return val;
        }

        // Handle number
        if let Some(tok) = self.current() {
            if let TokenValue::Number(n) = &tok.value {
                let num_str = n.clone();
                let pos = tok.pos;
                self.advance();
                return self.parse_number(&num_str, pos);
            }
        }

        // Handle character literal (any encoding prefix: L'x', u'x', U'x')
        if let Some(tok) = self.current() {
            let target = self.pp.target;
            let wide = match &tok.value {
                TokenValue::WideChar(_) => Some(target.wchar_type()),
                TokenValue::Utf16Char(_) => Some(target.char16_type()),
                TokenValue::Utf32Char(_) => Some(target.char32_type()),
                _ => None,
            };
            let char_str = match &tok.value {
                TokenValue::Char(c)
                | TokenValue::WideChar(c)
                | TokenValue::Utf16Char(c)
                | TokenValue::Utf32Char(c) => Some(c.clone()),
                _ => None,
            };
            if let Some(char_str) = char_str {
                let pos = tok.pos;
                self.advance();
                return self.char_constant(&char_str, wide, pos);
            }
        }

        // Handle identifier - after macro expansion, any remaining identifier
        // is undefined and should evaluate to 0 (per C standard)
        if let Some(tok) = self.current() {
            if matches!(&tok.value, TokenValue::Ident(_)) {
                self.advance();
                return PpValue::signed(0);
            }
        }

        // Nothing here can start an operand. Diagnosed rather than evaluated
        // to zero, which would quietly choose a branch.
        match self.current().cloned() {
            None => {
                let pos = self.here();
                self.err(pos, &gettext("expression expected"));
            }
            Some(tok) => {
                let spelling = self.spell(&tok);
                // Do not advance: the caller's operator loop stops on this
                // token, and consuming it here would hide the rest of the line.
                self.err_token(
                    tok.pos,
                    "token \"{0}\" is not valid in preprocessor expressions",
                    &spelling,
                );
            }
        }
        PpValue::signed(0)
    }

    /// The value of a character constant in a controlling expression.
    ///
    /// The token payload is the source spelling between the quotes, so the
    /// escapes are still in it: `'\n'` arrives as the two characters `\` and
    /// `n`. Packing that verbatim is how `#if '\n'` came to be 23662 and
    /// `#if '\0'` came to be *true*. Decoding goes through the same
    /// [`literal`] module the parser uses, so `#if 'c' == V` and the compiled
    /// `'c' == V` cannot disagree.
    ///
    /// `wide` is the type of a prefixed constant, `None` for a plain one.
    fn char_constant(&mut self, payload: &str, wide: Option<IntType>, pos: Position) -> PpValue {
        let elements = literal::parse_string_literal(payload);
        if !self.suppressed {
            let bits = wide.map_or(literal::CHAR_UNIT_BITS, |t| self.pp.target.int_width(t));
            literal::check_elements(&elements, bits, pos);
        }
        if elements.is_empty() {
            self.err(pos, "empty character constant");
            return PpValue::signed(0);
        }

        // A prefixed constant holds characters, not bytes: `L'\n'` is the one
        // wide character 10, never the two bytes of a UTF-8 encoding.
        if let Some(t) = wide {
            let units = literal::literal_wide_chars(&elements);
            let unit = units.first().copied().unwrap_or(0);
            // It has its type's signedness in `#if` too (6.10.1p4): an
            // unsigned `wchar_t`, `char16_t` or `char32_t` acts as
            // `uintmax_t`, so `L'\0' - 1 > 0` is how glibc's <bits/wchar.h>
            // detects an unsigned `wchar_t`.
            let bits = self.pp.target.int_width(t);
            let v = literal::prefixed_char_value(unit, bits, t.is_signed());
            return PpValue::from_parts(v.into(), !t.is_signed());
        }

        // C17 6.4.4.4p10: an ordinary character constant has type `int`. One
        // character takes plain `char`'s signedness, so `'\xff'` is negative
        // where `char` is signed and positive where it is not -- which is the
        // whole reason `Target::plain_char` exists.
        let bytes: Vec<u8> = payload_bytes(&literal::literal_bytes(&elements)).collect();
        if bytes.len() == 1 {
            let b = bytes[0];
            return PpValue::signed(self.pp.target.plain_char.byte_value(b) as i128);
        }

        // More than one: gcc packs big-endian and lets the value wrap in
        // `int`, so `'abcde'` keeps only its last four bytes.
        let mut val: u32 = 0;
        for b in bytes {
            val = (val << 8) | b as u32;
        }
        PpValue::signed(val as i32 as i128)
    }

    /// Parse an integer preprocessing token into a `PpValue`.
    ///
    /// The value is unsigned if it carries a `u`/`U` suffix, or if it does not
    /// fit in `intmax_t` but does fit in `uintmax_t` (C17 6.4.4.1p5). Parsing
    /// into `u64` first is what makes `#if 0xFFFFFFFFFFFFFFFF` work.
    fn parse_number(&mut self, s: &str, pos: Position) -> PpValue {
        // C17 6.10.1p4: the operands are integer constants. A pp-number that
        // is not one is diagnosed, not silently evaluated to zero.
        if s.contains('.')
            || ((s.contains('e') || s.contains('E'))
                && !s.starts_with("0x")
                && !s.starts_with("0X"))
            || ((s.contains('p') || s.contains('P'))
                && (s.starts_with("0x") || s.starts_with("0X")))
        {
            self.err_token(
                pos,
                "floating constant \"{0}\" in preprocessor expression",
                s,
            );
            return PpValue::signed(0);
        }

        // Split at the first character the radix cannot spell, rather than
        // trimming a suffix off the end: `1zz` has no valid suffix to trim.
        let (prefix, radix) =
            if let Some(hex) = s.strip_prefix("0x").or_else(|| s.strip_prefix("0X")) {
                (hex, 16)
            } else if let Some(bin) = s.strip_prefix("0b").or_else(|| s.strip_prefix("0B")) {
                (bin, 2)
            } else if s.len() > 1
                && s.starts_with('0')
                && s[1..].starts_with(|c: char| c.is_ascii_digit())
            {
                (&s[1..], 8)
            } else {
                (s, 10)
            };
        let digit_len = prefix
            .find(|c: char| !c.is_digit(radix))
            .unwrap_or(prefix.len());
        let (body, suffix) = prefix.split_at(digit_len);

        if body.is_empty() {
            self.err_token(pos, "invalid integer constant \"{0}\"", s);
            return PpValue::signed(0);
        }
        if !suffix_is_valid(suffix) {
            self.err_token(pos, "invalid suffix \"{0}\" on integer constant", suffix);
            return PpValue::signed(0);
        }
        let suffix_unsigned = suffix.contains('u') || suffix.contains('U');

        // The body is all digits of the radix, so the only way to fail is
        // to be wider than `uintmax_t`, which keeps the low bits. gcc says so
        // in an unevaluated operand too: it is the constant that is wrong.
        let (v, truncated) =
            crate::token::literal::integer_digits_value(body, radix).unwrap_or((0, false));
        if truncated {
            crate::token::literal::report_too_large_integer(pos);
        }
        // Too large for intmax_t means the constant's type is uintmax_t, even
        // without a suffix.
        let unsigned = suffix_unsigned || v > i64::MAX as u64;
        PpValue::from_parts(v as i128, unsigned)
    }
}

/// The macro-expansion backstop. Orders of magnitude above what a real
/// translation unit reaches -- CPython's largest needs a few hundred thousand
/// -- so exhausting it means a hole in the hide set, not an unusual program.
const EXPANSION_BUDGET: u64 = 1 << 26;

/// Where a `#if` scan is within a `defined` operator.
///
/// The operand must not be macro-expanded (C17 6.10.1p1), and recognising it
/// requires walking the condition in the same pass that expands the rest: a
/// pass beforehand cannot see a `defined` that an expansion produces, and a
/// pass afterwards finds the operand already expanded away. This is the four
/// states that walk needs -- the same shape as sparse's `expression_value`.
#[derive(Clone, Copy, PartialEq, Eq)]
enum DefinedScan {
    /// Not in a `defined` operator.
    Idle,
    /// Just past `defined`; the next token is either `(` or the operand.
    SawOperator,
    /// Just past `defined (`; the next identifier is the operand.
    SawParen,
    /// Past `defined ( X`; expecting the `)`.
    NeedClose,
}

impl DefinedScan {
    /// Step over an identifier. The `bool` says whether this identifier is a
    /// `defined` operand and must therefore be emitted unexpanded.
    fn identifier(self, token: &Token, idents: &IdentTable) -> (Self, bool) {
        let is_operator = match &token.value {
            TokenValue::Ident(id) => idents.get_opt(*id) == Some("defined"),
            _ => false,
        };
        match self {
            // `defined defined` -- the operand is the identifier, whatever it
            // is spelled, so it is protected rather than treated as a second
            // operator.
            Self::SawOperator | Self::SawParen => {
                let next = if self == Self::SawParen {
                    Self::NeedClose
                } else {
                    Self::Idle
                };
                (next, true)
            }
            _ if is_operator => (Self::SawOperator, false),
            _ => (Self::Idle, false),
        }
    }

    /// Step over a punctuator.
    fn punctuator(self, token: &Token) -> Self {
        let TokenValue::Special(code) = &token.value else {
            return Self::Idle;
        };
        match self {
            Self::SawOperator if *code == b'(' as u32 => Self::SawParen,
            Self::NeedClose if *code == b')' as u32 => Self::Idle,
            _ => Self::Idle,
        }
    }
}

/// A synthetic decimal pp-number token, for the `0`/`1` a `defined` operator
/// stands for and the `0` an unresolved identifier becomes.
fn pp_number(text: &str, pos: Position) -> Token {
    Token {
        typ: TokenType::Number,
        value: TokenValue::Number(text.to_string()),
        pos,
        spelling: Spelling::Canonical,
        no_expand: false,
    }
}

/// The integer-suffix grammar of C17 6.4.4.1: `u`/`U` at most once, and `l`,
/// `L`, `ll` or `LL` at most once, in either order.
fn suffix_is_valid(suffix: &str) -> bool {
    let mut rest = suffix;
    let mut seen_unsigned = false;
    let mut seen_long = false;
    while !rest.is_empty() {
        if !seen_unsigned && (rest.starts_with('u') || rest.starts_with('U')) {
            seen_unsigned = true;
            rest = &rest[1..];
        } else if !seen_long && (rest.starts_with("ll") || rest.starts_with("LL")) {
            seen_long = true;
            rest = &rest[2..];
        } else if !seen_long && (rest.starts_with('l') || rest.starts_with('L')) {
            seen_long = true;
            rest = &rest[1..];
        } else {
            return false;
        }
    }
    true
}

// Public API

/// Where the system headers are, and what the command line added to that.
///
/// Separate from [`PreprocessConfig`] because the preprocessor needs it at
/// construction, before any other option is applied.
#[derive(Debug, Clone, Default)]
pub struct SystemSearch<'a> {
    /// `-iquote`: directories searched for the `"..."` form only, after the
    /// including file's own and ahead of `-I`. Here rather than beside `-I`
    /// in [`PreprocessConfig`] so that `.S` files, which have their own
    /// configuration, search them too.
    pub iquote: &'a [String],
    /// `--sysroot`: the target's directories are read from under this prefix.
    pub sysroot: Option<&'a str>,
    /// `-isystem`: system directories searched ahead of the target's own.
    pub isystem: &'a [String],
    /// `-idirafter`: system directories searched behind the target's own.
    pub idirafter: &'a [String],
    /// `-nostdinc`: leave the *target's own* directories out of the search.
    ///
    /// Only those. `-isystem` and `-idirafter` name directories the caller
    /// asked for explicitly and are still searched, which is what gcc does --
    /// `gcc -nostdinc -isystem d` finds `<h.h>` in `d`. Treating `-nostdinc`
    /// as "no system paths at all" dropped those too.
    pub no_std_inc: bool,
}

/// The include search chain the command line names, with gcc's duplicates
/// removed.
#[derive(Debug, Clone, PartialEq, Eq, Default)]
pub struct SearchChain {
    /// `-iquote`, for the `"..."` form only.
    pub iquote: Vec<String>,
    /// `-I`.
    pub bracket: Vec<String>,
    /// `-isystem`, the target's own directories, then `-idirafter`.
    pub system: Vec<String>,
}

/// gcc's search chain from its three parts (`merge_include_chains` in its
/// `incpath.c`): a directory named twice is searched where it was first
/// named, and a `-I` or `-iquote` directory that is also a system directory
/// is dropped, so it keeps its place, and its status, as a system one. The
/// last `-iquote` directory goes too when it is the first `-I` one, the
/// chain going straight on into it.
///
/// `#include_next` resumes just past where a header was found, so a
/// duplicate left in the chain brings a header back to itself: glibc names
/// `-I../include` twice, and its `stackinfo.h` reached itself instead of
/// the header it wraps. Directories are the same when they are the same
/// directory, however spelled -- gcc compares inodes, this compares
/// canonical paths -- and one that cannot be resolved is compared by name.
pub fn search_chain(iquote: &[String], bracket: &[String], system: &[String]) -> SearchChain {
    let system = remove_duplicate_dirs(system, &[], None);
    let system_ids: Vec<PathBuf> = system.iter().map(|d| dir_identity(d)).collect();
    let bracket = remove_duplicate_dirs(bracket, &system_ids, system_ids.first());
    let after_iquote = bracket.first().map(|d| dir_identity(d));
    let iquote = remove_duplicate_dirs(
        iquote,
        &system_ids,
        after_iquote.as_ref().or(system_ids.first()),
    );
    SearchChain {
        iquote,
        bracket,
        system,
    }
}

/// What makes two search directories the same one.
fn dir_identity(dir: &str) -> PathBuf {
    std::fs::canonicalize(dir).unwrap_or_else(|_| PathBuf::from(dir))
}

/// `chain` without the directories in `system`, those named earlier in
/// `chain`, and its last one when that is `next`, the directory the chain
/// continues into.
fn remove_duplicate_dirs(
    chain: &[String],
    system: &[PathBuf],
    next: Option<&PathBuf>,
) -> Vec<String> {
    let mut kept: Vec<(String, PathBuf)> = Vec::with_capacity(chain.len());
    for (i, dir) in chain.iter().enumerate() {
        let id = dir_identity(dir);
        let last_joins_next = i + 1 == chain.len() && next == Some(&id);
        if system.contains(&id) || kept.iter().any(|(_, k)| *k == id) || last_joins_next {
            continue;
        }
        kept.push((dir.clone(), id));
    }
    kept.into_iter().map(|(dir, _)| dir).collect()
}

/// Configuration for preprocessing command-line options
#[derive(Clone, Default)]
pub struct PreprocessConfig<'a> {
    /// What the source is written in: C, or gcc's assembler-with-cpp (a
    /// `.S`), which lexes a few characters differently, predefines
    /// `__ASSEMBLER__` and none of the C standard's `__STDC__` macros.
    pub language: LexerMode,
    /// Command-line -D defines
    pub defines: &'a [String],
    /// Command-line -U undefines
    pub undefines: &'a [String],
    /// Command-line -I include paths
    pub include_paths: &'a [String],
    /// Where the system headers are; see [`SystemSearch`].
    pub search: SystemSearch<'a>,
    /// If true, disable system include paths (-nostdinc)
    pub no_std_inc: bool,
    /// If true, disable builtin headers (-nobuiltininc)
    pub no_builtin_inc: bool,
    /// If true, apply translation phase 1 trigraph replacement (--trigraphs).
    pub trigraphs: bool,
    /// If true, the input is a `.i` operand -- already the output of `c17 -E`
    /// -- and the processing that produced it must not be repeated.
    pub preprocessed: bool,
    /// `-C`, `-CC`: the comments kept; see [`Comments`]. The source's own
    /// tokens must have been lexed for them too.
    pub comments: Comments,
    /// Files to process as if each were a `#include "..."` on the line before
    /// the source, in the order given (`-include`).
    pub pre_includes: &'a [String],
    /// Files read for their macros alone, ahead of `pre_includes`
    /// (`-imacros`).
    pub imacros: &'a [String],
    /// `-undef`: predefine only what the C standard names; see
    /// [`Preprocessor::keep_only_standard_macros`].
    pub undef: bool,
    /// Collect every macro definition for `-dM` instead of only the tokens.
    pub dump_macros: bool,
    /// `-dD`: carry each `#define` and `#undef` in the output where it
    /// stood, and collect the definitions in force before the source.
    pub keep_definitions: bool,
    /// Collect the headers this translation unit depends on (the `-M` family).
    pub collect_dependencies: bool,
    /// `-E`: the output is the preprocessed text, whose pragmas are not
    /// acted on here and so draw no warning -- gcc gives those when it
    /// compiles them.
    pub preprocess_only: bool,
    /// The position independence code generation uses; see
    /// [`define_pic_macros`].
    pub position: crate::target::PositionIndependence,
    /// The x86-64 extensions the code may assume; see [`define_isa_macros`].
    pub isa: crate::target::X86Isa,
    /// `-fcf-protection`, which `__CET__` describes.
    pub cf_protection: crate::target::CfProtection,
    /// `-fexceptions`, which `__EXCEPTIONS` says.
    pub exceptions: bool,
    /// Where the unit's call frame information goes, which
    /// `__GCC_HAVE_DWARF2_CFI_ASM` says.
    pub cfi: crate::target::Cfi,
    /// `-fmacro-prefix-map` (and the macro half of `-ffile-prefix-map`).
    pub macro_prefix_map: PrefixMap,
    /// Pre-resolved `(__DATE__, __TIME__)` strings from the driver so every
    /// operand in one invocation shares one timestamp; `None` resolves from
    /// `SOURCE_DATE_EPOCH` / local clock.
    pub compile_time: Option<(String, String)>,
    /// What optimization was asked for.
    ///
    /// The same value the optimizer is given, so `__OPTIMIZE__`,
    /// `__OPTIMIZE_SIZE__` and `__NO_INLINE__` are derived from what the
    /// compiler will actually do rather than from a copy of it. A capability
    /// macro that can disagree with the capability is the failure this
    /// arrangement exists to prevent.
    pub optimization: crate::opt::Optimization,
}

/// Define the macros that say what optimization is being done.
///
/// GCC and Clang agree on all three: `__OPTIMIZE__` whenever the level is not
/// zero, `__OPTIMIZE_SIZE__` when optimizing for size, and `__NO_INLINE__`
/// when functions are not inlined on their merits -- at `-O0`, or under
/// `-fno-inline` at any level.
///
/// `__NO_INLINE__` does not mean `always_inline` stops working. GCC defines it
/// and still honours the attribute, and glibc's `__fortify_function` depends
/// on exactly that combination.
///
/// Defined before `-D` and `-U` are applied, so a user can still override any
/// of them, which is also what GCC allows.
fn define_optimization_macros(pp: &mut Preprocessor, opt: crate::opt::Optimization) {
    if opt.optimizes() {
        pp.define_macro(Macro::predefined("__OPTIMIZE__", Some("1")));
    }
    if opt.for_size() {
        pp.define_macro(Macro::predefined("__OPTIMIZE_SIZE__", Some("1")));
    }
    if !opt.inlines_generally() {
        pp.define_macro(Macro::predefined("__NO_INLINE__", Some("1")));
    }
}

/// Define `__PIC__`/`__pic__` and `__PIE__`/`__pie__`, as gcc and clang do,
/// from the position independence the code is generated with. Code that
/// tests them -- inline asm and `.S` files choosing between a GOT and a direct
/// access -- otherwise took the absolute path in position-independent code.
///
/// The value is gcc's: 1 for `-fpic`/`-fpie`, 2 for `-fPIC`/`-fPIE` and the
/// PIE default. Mach-O code is always position independent, and clang
/// defines `__PIC__` there unconditionally.
fn define_pic_macros(
    pp: &mut Preprocessor,
    target: &Target,
    pos: crate::target::PositionIndependence,
) {
    let Some(level) = pos.macro_level(target) else {
        return;
    };
    let value = Some(level.macro_value());
    pp.define_macro(Macro::predefined("__PIC__", value));
    pp.define_macro(Macro::predefined("__pic__", value));
    if pos.is_pie() {
        pp.define_macro(Macro::predefined("__PIE__", value));
        pp.define_macro(Macro::predefined("__pie__", value));
    }
}

/// Define the feature macros of the x86-64 extensions the ISA options and
/// `-march=` ask for (`__MMX__`, `__SSE4_1__`, `__AVX2__` and the rest), as
/// gcc does. Code tests them to choose its path. The baseline's are here
/// too: `__SSE__` and `__SSE2__` with their `_MATH__` forms, which
/// `-mno-sse` and `-mno-sse2` take away, and gcc's `_SOFT_FLOAT` once
/// `-mno-80387` has taken the x87.
fn define_isa_macros(pp: &mut Preprocessor, target: &Target, isa: crate::target::X86Isa) {
    if target.arch != crate::target::Arch::X86_64 {
        return;
    }
    let base = [
        (isa.has_sse(), "__SSE__"),
        (isa.has_sse2(), "__SSE2__"),
        (isa.has_sse(), "__SSE_MATH__"),
        (isa.has_sse2(), "__SSE2_MATH__"),
        (!isa.has_x87(), "_SOFT_FLOAT"),
    ];
    let names = base
        .into_iter()
        .filter_map(|(on, name)| on.then_some(name))
        .chain(isa.macros());
    for name in names {
        pp.define_macro(Macro::predefined(name, Some("1")));
    }
}

/// Define gcc's `__CET__` for the `-fcf-protection` level; see
/// [`crate::target::CfProtection::cet_macro`].
fn define_cet_macro(pp: &mut Preprocessor, target: &Target, cf: crate::target::CfProtection) {
    if let Some(value) = cf.cet_macro(target) {
        pp.define_macro(Macro::predefined("__CET__", Some(&value.to_string())));
    }
}

/// Define gcc's `__GCC_HAVE_DWARF2_CFI_ASM` when the unit's call frame
/// information is written as `.cfi_*` directives -- as gcc's
/// `dwarf2out_do_cfi_asm` answers: whenever there are unwind tables, or
/// `-g` keeps the rules for the debugger. Hand-written assembly and inline
/// `asm` (glibc's `CFI_*` macros, the Linux kernel's) write their own
/// directives only then: with none open, the assembler refuses them.
fn define_cfi_macro(pp: &mut Preprocessor, cfi: crate::target::Cfi) {
    if cfi.emitted() {
        pp.define_macro(Macro::predefined("__GCC_HAVE_DWARF2_CFI_ASM", Some("1")));
    }
}

/// Define gcc's `__EXCEPTIONS` under `-fexceptions`, which glibc's libio
/// and `<pthread.h>` read to choose the `cleanup` attribute for their locks
/// and cancellation handlers.
fn define_exceptions_macro(pp: &mut Preprocessor, exceptions: bool) {
    if exceptions {
        pp.define_macro(Macro::predefined("__EXCEPTIONS", Some("1")));
    }
}

/// What preprocessing found, beyond the tokens.
///
/// The `Preprocessor` is a local of the function below and is dropped when it
/// returns, so anything a caller wants to *collect* has to leave through here.
#[derive(Debug, Default)]
pub struct PreprocessOutcome {
    /// Every macro in force at the end, as `#define` lines, sorted (`-dM`).
    /// Empty unless asked for: rendering them is not free.
    pub macro_definitions: Vec<String>,
    /// Under `-dD`, the macros the compiler predefines, as `#define` lines,
    /// sorted. Empty otherwise.
    pub initial_definitions: Vec<String>,
    /// Under `-dD`, the command line's `-D` and `-U` as the `#define` and
    /// `#undef` lines they stand for, in the order applied. Empty otherwise.
    pub cmdline_definitions: Vec<String>,
    /// Every header opened, in the order first opened, with whether it came
    /// from a system directory (the `-M` family). Empty unless asked for.
    pub dependencies: Vec<(PathBuf, bool)>,
}

/// Preprocess tokens with command-line defines and undefines, collecting
/// whatever [`PreprocessConfig`] asked to be collected.
///
/// This is the entry point for preprocessing: lexer output in, preprocessed
/// tokens out. A caller that wants only the tokens ignores the outcome.
pub fn preprocess_collecting(
    tokens: Vec<Token>,
    target: &Target,
    idents: &mut IdentTable,
    filename: &str,
    config: &PreprocessConfig<'_>,
) -> (Vec<Token>, PreprocessOutcome) {
    let mut cache = HeaderCache::new();
    preprocess_collecting_with_cache(tokens, target, idents, filename, config, &mut cache)
}

/// Like [`preprocess_collecting`], reusing a caller-owned [`HeaderCache`] so
/// header probes and tokenized header streams are shared across translation
/// units in one compiler invocation.
pub fn preprocess_collecting_with_cache(
    tokens: Vec<Token>,
    target: &Target,
    idents: &mut IdentTable,
    filename: &str,
    config: &PreprocessConfig<'_>,
    header_cache: &mut HeaderCache,
) -> (Vec<Token>, PreprocessOutcome) {
    let mut pp = Preprocessor::new_with_cache(target, filename, &config.search, header_cache);
    if let Some((date, time)) = &config.compile_time {
        pp.compile_date = date.clone();
        pp.compile_time = time.clone();
    }

    // -nostdinc drops the bundled headers as well as the target's own
    // directories, which is what gcc does: `gcc -nostdinc` cannot find
    // <stddef.h> either, its own include directory being one of the standard
    // ones. The directories themselves are left out in
    // `Preprocessor::new`, which is the only place that knows which of them
    // came from `-isystem`.
    if config.no_std_inc {
        pp.use_builtin_headers = false;
    }
    if config.no_builtin_inc {
        pp.use_builtin_headers = false;
    }
    // Included files are lexed as the source is.
    pp.lexer_mode = config.language;
    pp.trigraphs = config.trigraphs;
    pp.preprocessed = config.preprocessed;
    pp.comments = config.comments;
    pp.collect_dependencies = config.collect_dependencies;
    pp.macro_prefix_map = config.macro_prefix_map.clone();

    let assembly = config.language == LexerMode::Assembly;
    // Assembly is not C, so nothing the C standard predefines applies.
    if assembly {
        pp.undef_macro("__STDC__");
        pp.undef_macro("__STDC_VERSION__");
        pp.undef_macro("__STDC_HOSTED__");
    }

    if config.undef {
        pp.keep_only_standard_macros();
    } else {
        define_optimization_macros(&mut pp, config.optimization);
        define_pic_macros(&mut pp, target, config.position);
        define_isa_macros(&mut pp, target, config.isa);
        define_cet_macro(&mut pp, target, config.cf_protection);
        define_exceptions_macro(&mut pp, config.exceptions);
        define_cfi_macro(&mut pp, config.cfi);
        if idents.strict && !assembly {
            pp.macros.retain(|name, _| name.starts_with('_'));
            pp.define_macro(Macro::predefined("__STRICT_ANSI__", Some("1")));
        }
    }
    // gcc's mark of assembler-with-cpp, which `-undef` keeps.
    if assembly {
        pp.define_macro(Macro::predefined("__ASSEMBLER__", Some("1")));
    }

    pp.set_include_paths(config.include_paths);

    // `-dD`: the definitions the compiler starts with, then the command
    // line's directives as applied; from the source on each directive is
    // carried where it stands, `-include`d ones too.
    let initial_definitions = if config.keep_definitions {
        pp.macro_definitions(idents)
    } else {
        Vec::new()
    };
    // -D, then -U, which wins
    let cmdline_definitions = pp.apply_cmdline_macros(config.defines, config.undefines, idents);
    pp.preprocess_only = config.preprocess_only;
    pp.keep_definitions = config.keep_definitions;

    if let Some(first) = tokens.first() {
        diag::reset_line_map(first.pos.stream);
    }

    let output = pp.preprocess_unit(tokens, config.imacros, config.pre_includes, idents);

    let outcome = PreprocessOutcome {
        macro_definitions: if config.dump_macros {
            pp.macro_definitions(idents)
        } else {
            Vec::new()
        },
        cmdline_definitions: if config.keep_definitions {
            cmdline_definitions
        } else {
            Vec::new()
        },
        initial_definitions,
        dependencies: std::mem::take(&mut pp.dependencies),
    };
    (output, outcome)
}

// Assembly File Preprocessing

/// A preprocessed `.S`: the text for `as`, and the headers it read.
#[derive(Debug, Default)]
pub struct AsmPreprocessed {
    /// The preprocessed assembly, as bytes; see [`preprocess_asm_file`].
    pub text: Vec<u8>,
    /// See [`PreprocessOutcome::dependencies`].
    pub dependencies: Vec<(PathBuf, bool)>,
}

/// A `.S` operand that could not be preprocessed.
///
/// The diagnostics have already been printed; this only reports *that* they
/// were, so the caller does not have to interrogate a global to find out.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct AsmPreprocessFailed;

impl std::fmt::Display for AsmPreprocessFailed {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "preprocessing failed")
    }
}

impl std::error::Error for AsmPreprocessFailed {}

/// Lex and preprocess an assembly file (`.S`) as gcc's assembler-with-cpp
/// does: the preprocessed tokens, what [`PreprocessConfig`] asked to be
/// collected, and the stream the file was registered as.
///
/// The same preprocessor as C, whatever `config.language` says: the file is
/// lexed in assembly mode (`'` opens no literal, `#` that names no directive
/// is text), its headers likewise, and the predefined macros are
/// assembler-with-cpp's.
pub fn preprocess_asm_collecting(
    content: &[u8],
    target: &Target,
    idents: &mut IdentTable,
    filename: &str,
    config: &PreprocessConfig<'_>,
) -> (Vec<Token>, PreprocessOutcome, u32) {
    // Clear per-unit streams and `#pragma GCC diagnostic` state before
    // preprocessing a `.S` file so pragmas from a preceding `.c` operand in
    // the same driver invocation never leak into it.
    diag::clear_streams();
    let stream_id = diag::init_stream(filename);
    let tokens = Tokenizer::new_with_mode(content, stream_id, idents, LexerMode::Assembly)
        .keeping_comments(config.comments.lexed())
        .tokenize();
    let config = PreprocessConfig {
        language: LexerMode::Assembly,
        ..config.clone()
    };
    let (tokens, outcome) = preprocess_collecting(tokens, target, idents, filename, &config);
    (tokens, outcome, stream_id)
}

/// Preprocess an assembly file (.S) and return the preprocessed text.
///
/// See [`preprocess_asm_collecting`].
///
/// # Returns
/// The preprocessed assembly text, as bytes, with the headers read when
/// [`PreprocessConfig::collect_dependencies`] asks: a string literal's payload is a
/// byte sequence, so rendering it through a Rust `String` would re-encode
/// every byte >= 0x80. `Err` means this call reported a diagnostic -- a
/// `#error`, a missing include -- and the bytes are not worth assembling.
///
/// The error count is compared against a snapshot taken on entry, rather than
/// `diag::has_error()` being read afterwards, because that flag is a sticky
/// process-global: reading it tells you whether *anything* has failed since
/// the process started, not whether this call did. A caller that gets that
/// wrong condemns every later operand once any earlier one has failed.
pub fn preprocess_asm_file(
    content: &[u8],
    target: &Target,
    filename: &str,
    config: &PreprocessConfig<'_>,
) -> Result<AsmPreprocessed, AsmPreprocessFailed> {
    let errors_on_entry = diag::error_count();
    let mut strings = IdentTable::new();
    let (preprocessed, outcome, _) =
        preprocess_asm_collecting(content, target, &mut strings, filename, config);
    // Write preprocessed assembly through the unified `-E` writer with line
    // markers kept so `as` attributes diagnostics (and `-g` debug lines) to
    // the real source and header locations instead of a temporary file.
    let mut text = Vec::new();
    let _ = super::ppoutput::write_preprocessed(
        &mut text,
        &preprocessed,
        &strings,
        filename,
        super::ppoutput::InitialDefinitions::default(),
        super::ppoutput::Layout {
            markers: true,
            language: LexerMode::Assembly,
            preprocessed: false,
        },
    );

    if diag::error_count() != errors_on_entry {
        return Err(AsmPreprocessFailed);
    }
    Ok(AsmPreprocessed {
        text,
        dependencies: outcome.dependencies,
    })
}

#[cfg(test)]
#[path = "test_preprocess.rs"]
mod tests;
#[cfg(test)]
#[path = "test_preprocess_directives.rs"]
mod tests_directives;
