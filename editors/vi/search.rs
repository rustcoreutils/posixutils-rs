//
// Copyright (c) 2025-2026 Jeff Garzik
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//

//! Search and pattern matching for vi.
//!
//! POSIX vi supports:
//! - / forward search
//! - ? backward search
//! - n repeat last search
//! - N repeat in opposite direction
//! - Pattern matching with BRE (Basic Regular Expressions)

use crate::buffer::{next_char_boundary, prev_char_boundary, Buffer, Position};
use crate::bytes::TextRegex;
use crate::error::{Result, ViError};
use crate::ex::command::CTRL_V;
use crate::options::Options;
use plib::regex::{Match, RegexFlags};
use std::borrow::Cow;

/// Direction of search.
#[derive(Debug, Clone, Copy, PartialEq)]
pub enum SearchDirection {
    /// Search forward (/).
    Forward,
    /// Search backward (?).
    Backward,
}

impl SearchDirection {
    /// Get the opposite direction.
    pub fn opposite(self) -> Self {
        match self {
            SearchDirection::Forward => SearchDirection::Backward,
            SearchDirection::Backward => SearchDirection::Forward,
        }
    }
}

/// Search state for the editor.
#[derive(Debug)]
pub struct SearchState {
    /// Last search pattern.
    pattern: Option<String>,
    /// Compiled regex.
    regex: Option<TextRegex>,
    /// Last search direction.
    direction: SearchDirection,
    /// Whether search wraps at file boundaries.
    wrapscan: bool,
    /// Whether search is case-insensitive.
    ignorecase: bool,
    /// Whether magic mode is on (special chars in patterns).
    magic: bool,
}

impl Default for SearchState {
    fn default() -> Self {
        Self::new()
    }
}

impl SearchState {
    /// Create a new search state.
    pub fn new() -> Self {
        Self {
            pattern: None,
            regex: None,
            direction: SearchDirection::Forward,
            wrapscan: true,
            ignorecase: false,
            magic: true,
        }
    }

    /// Update search options from editor options.
    pub fn update_options(&mut self, opts: &Options) {
        self.wrapscan = opts.wrapscan;
        self.ignorecase = opts.ignorecase;
        self.magic = opts.magic;
    }

    /// Maximum allowed pattern length to prevent ReDoS attacks.
    const MAX_PATTERN_LEN: usize = 4096;

    /// Set a new search pattern.
    pub fn set_pattern(&mut self, pattern: &str, direction: SearchDirection) -> Result<()> {
        // Limit pattern length to prevent ReDoS attacks
        if pattern.len() > Self::MAX_PATTERN_LEN {
            return Err(ViError::InvalidPattern(format!(
                "Pattern too long (max {} characters)",
                Self::MAX_PATTERN_LEN
            )));
        }

        let regex = compile_pattern(pattern, self.ignorecase, self.magic)?;

        self.pattern = Some(pattern.to_string());
        self.regex = Some(regex);
        self.direction = direction;

        Ok(())
    }

    /// The compiled current pattern.
    pub fn compiled(&self) -> Option<&TextRegex> {
        self.regex.as_ref()
    }

    /// Get the current pattern.
    pub fn pattern(&self) -> Option<&str> {
        self.pattern.as_deref()
    }

    /// Get the current direction.
    pub fn direction(&self) -> SearchDirection {
        self.direction
    }

    /// Check if a pattern is set.
    pub fn has_pattern(&self) -> bool {
        self.regex.is_some()
    }

    /// Search forward from a position: to the first match after the
    /// cursor, or with wrapscan, round from the first line to the last
    /// match before it (POSIX vi, Find Regular Expression).  Each line is
    /// matched whole, so `^` and `$` are its ends.
    pub fn search_forward(&self, buffer: &Buffer, from: Position) -> Result<Position> {
        let regex = self.regex.as_ref().ok_or(ViError::NoPreviousSearch)?;
        let first_at =
            |content: &str, at: usize| regex.captures_at(content, at).map(|caps| caps[0].start);
        let (start_line, start_col) = (from.line, from.column);
        if let Some(line) = buffer.line(start_line) {
            let content = line.content();
            let after = next_char_boundary(content, start_col).unwrap_or(content.len());
            if let Some(s) = first_at(content, after).filter(|&s| landing(content, s) > start_col) {
                return Ok(Position::new(start_line, s));
            }
        }
        let later = (start_line + 1)..=buffer.line_count();
        let wrapped = if self.wrapscan { 1..start_line } else { 1..1 };
        for line_num in later.chain(wrapped) {
            if let Some(line) = buffer.line(line_num) {
                if let Some(s) = first_at(line.content(), 0) {
                    return Ok(Position::new(line_num, s));
                }
            }
        }
        if self.wrapscan {
            if let Some(line) = buffer.line(start_line) {
                if let Some(s) = first_at(line.content(), 0).filter(|&s| s < start_col) {
                    return Ok(Position::new(start_line, s));
                }
            }
        }
        Err(ViError::PatternNotFound(
            self.pattern.clone().unwrap_or_default(),
        ))
    }

    /// Search backward from a position: to the last match before the
    /// cursor, or with wrapscan, round from the last line to the first
    /// match after it.  Each line is matched whole, as for
    /// [`Self::search_forward`].
    pub fn search_backward(&self, buffer: &Buffer, from: Position) -> Result<Position> {
        let regex = self.regex.as_ref().ok_or(ViError::NoPreviousSearch)?;
        let last_where = |content: &str, keep: &dyn Fn(usize) -> bool| {
            regex
                .match_starts(content)
                .into_iter()
                .filter(|&s| keep(s))
                .last()
        };
        let (start_line, start_col) = (from.line, from.column);
        if let Some(line) = buffer.line(start_line) {
            if let Some(s) = last_where(line.content(), &|s| s < start_col) {
                return Ok(Position::new(start_line, s));
            }
        }
        let earlier = (1..start_line).rev();
        let wrap_to = if self.wrapscan {
            buffer.line_count()
        } else {
            start_line
        };
        for line_num in earlier.chain(((start_line + 1)..=wrap_to).rev()) {
            if let Some(line) = buffer.line(line_num) {
                if let Some(s) = last_where(line.content(), &|_| true) {
                    return Ok(Position::new(line_num, s));
                }
            }
        }
        if self.wrapscan {
            if let Some(line) = buffer.line(start_line) {
                let content = line.content();
                if let Some(s) = last_where(content, &|s| landing(content, s) > start_col) {
                    return Ok(Position::new(start_line, s));
                }
            }
        }
        Err(ViError::PatternNotFound(
            self.pattern.clone().unwrap_or_default(),
        ))
    }

    /// Search in the current direction.
    pub fn search(&self, buffer: &Buffer, from: Position) -> Result<Position> {
        match self.direction {
            SearchDirection::Forward => self.search_forward(buffer, from),
            SearchDirection::Backward => self.search_backward(buffer, from),
        }
    }

    /// Search in the opposite direction.
    pub fn search_opposite(&self, buffer: &Buffer, from: Position) -> Result<Position> {
        match self.direction {
            SearchDirection::Forward => self.search_backward(buffer, from),
            SearchDirection::Backward => self.search_forward(buffer, from),
        }
    }

    /// Find all matches in a line.
    pub fn find_all_in_line(&self, line: &str) -> Vec<(usize, usize)> {
        let mut matches = Vec::new();
        if let Some(regex) = &self.regex {
            for mat in regex.find_iter(line) {
                matches.push((mat.start, mat.end));
            }
        }
        matches
    }
}

/// Compile a vi pattern as the editor's searches do: a POSIX BRE, with the
/// `magic` and `ignorecase` edit options applied.  Every RE the editor
/// matches -- searches, search addresses -- goes through here, so an option
/// cannot hold for one and not another.
pub fn compile_pattern(pattern: &str, ignorecase: bool, magic: bool) -> Result<TextRegex> {
    let mut flags = RegexFlags::bre();
    if ignorecase {
        flags = flags.ignore_case();
    }
    TextRegex::new(&convert_pattern(pattern, magic), flags)
        .map_err(|e| ViError::InvalidPattern(e.to_string()))
}

/// `pattern` as it reads under `nomagic`, spelled so that it reads the
/// same whatever `magic` is.
pub fn literal_pattern(pattern: &str) -> String {
    convert_pattern(pattern, false)
}

/// Convert a vi pattern to a POSIX Basic Regular Expression for the libc
/// engine (`plib::regex`).
fn convert_pattern(pattern: &str, magic: bool) -> String {
    if magic {
        // vi "magic" mode is exactly POSIX BRE — `. * ^ $ [ ] \` are
        // special, `\( \) \{ \}` group/repeat, and `+ ? | ( ) { }` are
        // literal — plus the `\<`/`\>` word-boundary escapes, which glibc
        // BRE supports natively. So the pattern passes through unchanged.
        return pattern.to_string();
    }
    // "nomagic": only `^` and `$` keep their special meaning; every other
    // BRE metacharacter must be escaped so libc treats it literally.
    // Backslash escapes are preserved as-is (so `\(`, `\{`, `\<`, etc.
    // remain special).
    let mut result = String::new();
    let mut chars = pattern.chars();
    while let Some(c) = chars.next() {
        match c {
            '\\' => {
                result.push('\\');
                if let Some(next) = chars.next() {
                    result.push(next);
                }
            }
            '^' | '$' => result.push(c),
            // Make the BRE metacharacters literal.
            '.' | '*' | '[' | ']' => {
                result.push('\\');
                result.push(c);
            }
            _ => result.push(c),
        }
    }
    result
}

/// Where the cursor goes for a match starting at byte `start` of a line:
/// there, or for a match at the end of the line (an empty one, as for
/// `$`), its last character.
fn landing(content: &str, start: usize) -> usize {
    if start < content.len() {
        start
    } else {
        prev_char_boundary(content, content.len()).unwrap_or(0)
    }
}

/// Pending case conversion applied to replacement text as it is emitted.
#[derive(Clone, Copy, PartialEq)]
enum CaseMode {
    None,
    /// `\u` / `\l`: applies to the next character only.
    OneUpper,
    OneLower,
    /// `\U` / `\L`: applies until `\e` or `\E`.
    Upper,
    Lower,
}

/// Build a `:s` replacement string for one match from its capture groups.
///
/// Supports `&` (whole match), `\1`-`\9` (back-references), `\&` (literal `&`),
/// `\\` (literal backslash), `~` (the previous replacement, passed in as
/// `prev`), the POSIX case escapes `\u \l \U \L \e \E` (POSIX ex, Replacement
/// Strings), and a carriage return -- `\`-escaped, or `^V`-quoted in vi -- as a
/// line split.  With `magic` off, `&` and `~` are literal and `\&` and `\~` are
/// the special ones.
fn build_replacement(
    template: &str,
    input: &str,
    matches: &[Match],
    prev: &str,
    magic: bool,
) -> String {
    let mut result = String::with_capacity(template.len() + 16);
    let mut chars = template.chars();
    // `sticky` is the \U/\L mode; `one_shot` is a pending \u/\l for one char.
    let mut sticky = CaseMode::None;
    let mut one_shot = CaseMode::None;

    // Emit `s` honoring any pending case conversion.
    let push = |result: &mut String, s: &str, sticky: &mut CaseMode, one: &mut CaseMode| {
        for ch in s.chars() {
            let converted = match *one {
                CaseMode::OneUpper => {
                    *one = CaseMode::None;
                    ch.to_uppercase().collect::<String>()
                }
                CaseMode::OneLower => {
                    *one = CaseMode::None;
                    ch.to_lowercase().collect::<String>()
                }
                _ => match *sticky {
                    CaseMode::Upper => ch.to_uppercase().collect::<String>(),
                    CaseMode::Lower => ch.to_lowercase().collect::<String>(),
                    _ => ch.to_string(),
                },
            };
            result.push_str(&converted);
        }
    };

    while let Some(c) = chars.next() {
        // Under nomagic the escape is what makes `&` and `~` special, so
        // `\&` reads as `&` would with magic, and `&` as `\&`.
        let c = match c {
            '\\' if !magic => match chars.clone().next() {
                Some(k @ ('&' | '~')) => {
                    chars.next();
                    k
                }
                _ => c,
            },
            '&' | '~' if !magic => {
                push(&mut result, &c.to_string(), &mut sticky, &mut one_shot);
                continue;
            }
            _ => c,
        };
        match c {
            '&' => {
                let m = matches[0];
                let text = input[m.start..m.end].to_string();
                push(&mut result, &text, &mut sticky, &mut one_shot);
            }
            // `~` stands for the previous replacement text.
            '~' => push(&mut result, prev, &mut sticky, &mut one_shot),
            // POSIX ex `substitute`: a carriage return entered in the
            // replacement -- `^V^M` in open or vi mode, `\` and a newline in ex
            // -- splits the line there, and is itself discarded.
            '\r' => result.push('\n'),
            // vi keeps a `^V` on the command line with the character it
            // quotes; here it quotes that character, and a quoted carriage
            // return is the split above.
            CTRL_V => match chars.next() {
                Some('\r') => result.push('\n'),
                Some(q) => push(&mut result, &q.to_string(), &mut sticky, &mut one_shot),
                None => {}
            },
            // POSIX ex, Replacement Strings: after a backslash, any character
            // but these is itself -- `\n` is `n`, `\t` is `t`.
            '\\' => match chars.next() {
                Some('\r') | Some('\n') => result.push('\n'),
                Some('&') => push(&mut result, "&", &mut sticky, &mut one_shot),
                Some('~') => push(&mut result, "~", &mut sticky, &mut one_shot),
                Some('\\') => push(&mut result, "\\", &mut sticky, &mut one_shot),
                Some('u') => one_shot = CaseMode::OneUpper,
                Some('l') => one_shot = CaseMode::OneLower,
                Some('U') => sticky = CaseMode::Upper,
                Some('L') => sticky = CaseMode::Lower,
                Some('e') | Some('E') => sticky = CaseMode::None,
                Some(d @ '1'..='9') => {
                    let idx = d as usize - '0' as usize;
                    if let Some(m) = matches.get(idx) {
                        if m.end > m.start {
                            let text = input[m.start..m.end].to_string();
                            push(&mut result, &text, &mut sticky, &mut one_shot);
                        }
                    }
                }
                Some(other) => {
                    let text = other.to_string();
                    push(&mut result, &text, &mut sticky, &mut one_shot);
                }
                None => result.push('\\'),
            },
            _ => {
                let text = c.to_string();
                push(&mut result, &text, &mut sticky, &mut one_shot);
            }
        }
    }

    result
}

/// Substitute engine for :s command.
#[derive(Debug)]
/// Everything `:s` needs, gathered in one struct.
pub struct SubstituteConfig<'a> {
    /// The BRE to match.
    pub pattern: &'a str,
    /// Replacement template.
    pub replacement: &'a str,
    /// `g` -- every match on the line, not just the first.
    pub global: bool,
    /// `c` -- confirm each substitution.
    pub confirm: bool,
    /// The `ignorecase` edit option.
    pub ignorecase: bool,
    /// The `magic` edit option.
    pub magic: bool,
    /// Previous replacement text, which `~` expands to.
    pub prev_replacement: &'a str,
}

impl<'a> SubstituteConfig<'a> {
    /// Minimal config: just a pattern and replacement, every flag off.
    pub fn new(pattern: &'a str, replacement: &'a str) -> Self {
        Self {
            pattern,
            replacement,
            global: false,
            confirm: false,
            ignorecase: false,
            magic: true,
            prev_replacement: "",
        }
    }

    /// Substitute every match on the line (`g`).
    pub fn with_global(mut self, v: bool) -> Self {
        self.global = v;
        self
    }

    /// Honor the `ignorecase` edit option.
    pub fn with_ignorecase(mut self, v: bool) -> Self {
        self.ignorecase = v;
        self
    }
}

pub struct Substitutor {
    /// Pattern regex.
    regex: TextRegex,
    /// Replacement string.
    replacement: String,
    /// Global flag (all matches on line).
    global: bool,
    /// Confirm flag.
    confirm: bool,
    /// Previous replacement, for `~`.
    prev_replacement: String,
    /// The `magic` edit option, for the replacement's `&` and `~`.
    magic: bool,
}

impl Substitutor {
    /// Create a new substitutor.
    pub fn new(cfg: SubstituteConfig<'_>) -> Result<Self> {
        // Compiled as every RE the editor matches is, `magic` and
        // `ignorecase` applied.
        let regex = compile_pattern(cfg.pattern, cfg.ignorecase, cfg.magic)?;

        Ok(Self {
            regex,
            replacement: cfg.replacement.to_string(),
            global: cfg.global,
            confirm: cfg.confirm,
            prev_replacement: cfg.prev_replacement.to_string(),
            magic: cfg.magic,
        })
    }

    /// Substitute in a single line: the line as it becomes, and the
    /// number of substitutions.  A line nothing changes is `line` itself,
    /// borrowed: `:%s` on a large buffer copies only the lines it changes.
    pub fn substitute_line<'a>(&self, line: &'a str) -> (Cow<'a, str>, usize) {
        let mut result = String::new();
        let mut last_end = 0usize;
        let mut pos = 0usize;
        let mut count = 0usize;

        while let Some(caps) = self.regex.captures_at(line, pos) {
            let m = caps[0];
            let (ms, me) = (m.start, m.end);
            result.push_str(&line[last_end..ms]);
            result.push_str(&build_replacement(
                &self.replacement,
                line,
                &caps,
                &self.prev_replacement,
                self.magic,
            ));
            last_end = me;
            count += 1;

            // Advance past this match, keeping `pos` on a char boundary.
            let next = if me > ms {
                me
            } else {
                line[me..]
                    .chars()
                    .next()
                    .map(|c| me + c.len_utf8())
                    .unwrap_or(me + 1)
            };
            if next > line.len() {
                break;
            }
            pos = next;

            if !self.global {
                break;
            }
        }

        if count == 0 {
            return (Cow::Borrowed(line), 0);
        }
        result.push_str(&line[last_end..]);
        (Cow::Owned(result), count)
    }

    /// Check if confirm mode is on.
    pub fn needs_confirm(&self) -> bool {
        self.confirm
    }

    /// Substitute in a single line, asking `confirm` whether to apply each
    /// match. Used for the `c` flag; `substitute_line` is the unconditional
    /// form. Returns (new_line, substitutions_applied).
    pub fn substitute_line_confirmed<'a, F>(
        &self,
        line: &'a str,
        mut confirm: F,
    ) -> (Cow<'a, str>, usize)
    where
        F: FnMut(&str, usize, usize) -> bool,
    {
        let mut result = String::new();
        let mut last_end = 0usize;
        let mut pos = 0usize;
        let mut count = 0usize;

        while let Some(caps) = self.regex.captures_at(line, pos) {
            let m = caps[0];
            let (ms, me) = (m.start, m.end);
            result.push_str(&line[last_end..ms]);
            if confirm(line, ms, me) {
                result.push_str(&build_replacement(
                    &self.replacement,
                    line,
                    &caps,
                    &self.prev_replacement,
                    self.magic,
                ));
                count += 1;
            } else {
                result.push_str(&line[ms..me]);
            }
            last_end = me;

            let next = if me > ms {
                me
            } else {
                line[me..]
                    .chars()
                    .next()
                    .map(|c| me + c.len_utf8())
                    .unwrap_or(me + 1)
            };
            if next > line.len() {
                break;
            }
            pos = next;

            if !self.global {
                break;
            }
        }

        if count == 0 {
            return (Cow::Borrowed(line), 0);
        }
        result.push_str(&line[last_end..]);
        (Cow::Owned(result), count)
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn make_buffer(text: &str) -> Buffer {
        Buffer::from_text(text)
    }

    #[test]
    fn test_search_forward_simple() {
        let buffer = make_buffer("hello world\nfoo bar\nhello again");
        let mut search = SearchState::new();
        search
            .set_pattern("hello", SearchDirection::Forward)
            .unwrap();

        // Search from start should find "hello" at beginning of line 1
        let pos = search.search_forward(&buffer, Position::new(1, 0)).unwrap();
        // Search starts after current position, so first match at (1,0) is skipped
        // and we find "hello" on line 3
        assert_eq!(pos, Position::new(3, 0));

        // Search from line 3 should wrap to line 1
        let pos = search.search_forward(&buffer, Position::new(3, 0)).unwrap();
        assert_eq!(pos, Position::new(1, 0));
    }

    /// A search sees each line whole: `$` is the end of the line, never
    /// where the cursor cuts it, and a match where the cursor already is
    /// -- on an empty line, or `$` from the last character -- is not the
    /// next one.
    #[test]
    fn test_search_sees_the_whole_line() {
        let find = |text: &str, pat: &str, dir, at: (usize, usize)| {
            let mut search = SearchState::new();
            search.set_pattern(pat, dir).unwrap();
            let from = Position::new(at.0, at.1);
            match dir {
                SearchDirection::Forward => search.search_forward(&make_buffer(text), from),
                SearchDirection::Backward => search.search_backward(&make_buffer(text), from),
            }
            .ok()
            .map(|p| (p.line, p.column))
        };
        use SearchDirection::{Backward, Forward};
        // Backward from `c`: "ab" is not a line that ends in `b`.
        assert_eq!(find("abc\n", "b$", Backward, (1, 2)), None);
        assert_eq!(find("abc\nb\n", "b$", Backward, (1, 2)), Some((2, 0)));
        // Forward, wrapping onto the start line: "a" is not a line either.
        assert_eq!(find("ab\nzz\n", "a$", Forward, (1, 1)), None);
        // Forward from an empty line: the next empty line, not this one.
        assert_eq!(find("\nx\n\n", "^$", Forward, (1, 0)), Some((3, 0)));
        // `$` from the last character is the next line's end.
        assert_eq!(find("abc\nd\n", "$", Forward, (1, 2)), Some((2, 1)));
        // Overlapping matches all count going backward.
        assert_eq!(find("aaa\n", "aa", Backward, (1, 2)), Some((1, 1)));
    }

    #[test]
    fn test_search_forward_wrap() {
        let buffer = make_buffer("hello world\nfoo bar");
        let mut search = SearchState::new();
        search
            .set_pattern("hello", SearchDirection::Forward)
            .unwrap();

        // Start after the only match - should wrap
        let pos = search.search_forward(&buffer, Position::new(2, 0)).unwrap();
        assert_eq!(pos, Position::new(1, 0));
    }

    #[test]
    fn test_search_backward_simple() {
        let buffer = make_buffer("hello world\nfoo bar\nhello again");
        let mut search = SearchState::new();
        search
            .set_pattern("hello", SearchDirection::Backward)
            .unwrap();

        let pos = search
            .search_backward(&buffer, Position::new(3, 5))
            .unwrap();
        assert_eq!(pos, Position::new(3, 0));

        let pos = search
            .search_backward(&buffer, Position::new(3, 0))
            .unwrap();
        assert_eq!(pos, Position::new(1, 0));
    }

    #[test]
    fn test_search_no_wrap() {
        let buffer = make_buffer("hello world\nfoo bar");
        let mut search = SearchState::new();
        search.wrapscan = false;
        search
            .set_pattern("hello", SearchDirection::Forward)
            .unwrap();

        // Start after the only match - should fail without wrap
        let result = search.search_forward(&buffer, Position::new(2, 0));
        assert!(result.is_err());
    }

    #[test]
    fn test_search_ignorecase() {
        let buffer = make_buffer("Hello World");
        let mut search = SearchState::new();
        // Must set ignorecase BEFORE set_pattern since regex is compiled in set_pattern
        search.ignorecase = true;
        search
            .set_pattern("hello", SearchDirection::Forward)
            .unwrap();

        // Search finds "Hello" even though pattern is "hello" (case insensitive)
        // Buffer: "Hello World" - match is at column 0
        // Search from (1, 0) searches starting at column 1, so we look for any match
        // Actually, the match "Hello" starts at 0, but search starts at 1...
        // Let's search from end of line to wrap back
        let pos = search.search_forward(&buffer, Position::new(1, 5)).unwrap();
        assert_eq!(pos, Position::new(1, 0));
    }

    #[test]
    fn test_search_not_found() {
        let buffer = make_buffer("hello world");
        let mut search = SearchState::new();
        search.set_pattern("xyz", SearchDirection::Forward).unwrap();

        let result = search.search_forward(&buffer, Position::new(1, 0));
        assert!(result.is_err());
    }

    #[test]
    fn test_substitute_simple() {
        let sub = Substitutor::new(SubstituteConfig::new("foo", "bar")).unwrap();
        let (result, count) = sub.substitute_line("foo baz foo");
        assert_eq!(result, "bar baz foo");
        assert_eq!(count, 1);
    }

    #[test]
    fn test_substitute_global() {
        let sub = Substitutor::new(SubstituteConfig::new("foo", "bar").with_global(true)).unwrap();
        let (result, count) = sub.substitute_line("foo baz foo");
        assert_eq!(result, "bar baz bar");
        assert_eq!(count, 2);
    }

    #[test]
    fn test_substitute_ampersand() {
        let sub = Substitutor::new(SubstituteConfig::new("foo", "[&]")).unwrap();
        let (result, _) = sub.substitute_line("foo bar");
        assert_eq!(result, "[foo] bar");
    }

    #[test]
    fn test_substitute_no_match() {
        let sub = Substitutor::new(SubstituteConfig::new("xyz", "abc")).unwrap();
        let (result, count) = sub.substitute_line("foo bar");
        assert_eq!(result, "foo bar");
        assert_eq!(count, 0);
        // The line itself, not a copy.
        assert!(matches!(result, Cow::Borrowed(_)));
    }

    #[test]
    fn test_substitute_bre_grouping_backref() {
        // POSIX BRE \(...\) grouping with \1/\2 back-references in pattern and
        // replacement. The old ERE engine could not do in-pattern back-refs.
        let sub = Substitutor::new(SubstituteConfig::new(r"\(a\)\(b\)", r"\2\1").with_global(true))
            .unwrap();
        let (result, count) = sub.substitute_line("ab ab");
        assert_eq!(result, "ba ba");
        assert_eq!(count, 2);
    }

    #[test]
    fn test_substitute_bre_interval() {
        // BRE \{n\} interval.
        let sub = Substitutor::new(SubstituteConfig::new(r"a\{2\}", "X")).unwrap();
        let (result, count) = sub.substitute_line("caab");
        assert_eq!(result, "cXb");
        assert_eq!(count, 1);
    }

    #[test]
    fn test_substitute_bre_plus_is_literal() {
        // In BRE, '+' is an ordinary character (not "one or more").
        let sub = Substitutor::new(SubstituteConfig::new("a+", "X")).unwrap();
        let (result, count) = sub.substitute_line("a+b");
        assert_eq!(result, "Xb");
        assert_eq!(count, 1);
    }

    #[test]
    fn test_search_bre_grouping() {
        let buffer = make_buffer("apple\nbanana\ncherry");
        let mut search = SearchState::new();
        // \(rr\) — BRE grouping; matches "cherry".
        search
            .set_pattern(r"\(rr\)", SearchDirection::Forward)
            .unwrap();
        let pos = search.search_forward(&buffer, Position::new(1, 0)).unwrap();
        assert_eq!(pos.line, 3);
    }

    #[test]
    fn test_no_previous_search() {
        let search = SearchState::new();
        let buffer = make_buffer("hello");
        let result = search.search(&buffer, Position::new(1, 0));
        assert!(result.is_err());
    }

    #[test]
    fn test_search_direction_opposite() {
        assert_eq!(
            SearchDirection::Forward.opposite(),
            SearchDirection::Backward
        );
        assert_eq!(
            SearchDirection::Backward.opposite(),
            SearchDirection::Forward
        );
    }

    #[test]
    fn test_pattern_length_limit() {
        let mut search = SearchState::new();

        // Pattern at exactly the limit should succeed
        let pattern = "a".repeat(SearchState::MAX_PATTERN_LEN);
        assert!(search
            .set_pattern(&pattern, SearchDirection::Forward)
            .is_ok());

        // Pattern exceeding the limit should fail
        let pattern = "a".repeat(SearchState::MAX_PATTERN_LEN + 1);
        let result = search.set_pattern(&pattern, SearchDirection::Forward);
        assert!(result.is_err());
        if let Err(ViError::InvalidPattern(msg)) = result {
            assert!(msg.contains("too long"));
        } else {
            panic!("Expected InvalidPattern error");
        }
    }
}
