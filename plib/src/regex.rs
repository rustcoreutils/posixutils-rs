//
// Copyright (c) 2024-2026 Jeff Garzik
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//

//! POSIX Regular Expression support using regcomp/regexec.
//!
//! This module provides a safe Rust wrapper around POSIX regex functions,
//! supporting both Basic Regular Expressions (BRE) and Extended Regular
//! Expressions (ERE).
//!
//! On Unix the functions are the C library's. Windows has none, so there
//! they are musl's, vendored in `plib/vendor/musl-regex` and compiled by
//! `plib/build.rs` under `plib_`-prefixed names. Matching is per character
//! under the C runtime's `LC_CTYPE`, which [`crate::diag::init_locale`] makes
//! UTF-8 on Windows; `wchar_t` is 16 bits there, so characters above U+FFFF
//! are not supported: like a byte that begins no character, they match
//! nothing.
//!
//! Text need not be valid in the locale's encoding. A sequence that does not
//! decode is no character: no part of a pattern matches it, and the rest of
//! the text is searched, as glibc's `regexec` and GNU grep do. Where the C
//! library's `regexec` gives up on such text instead (macOS, and musl's on
//! Windows), the text is searched a piece at a time; see `Regex::exec_runs`.
//!
//! # Example
//!
//! ```ignore
//! use plib::regex::{Regex, RegexFlags};
//!
//! // Simple BRE matching
//! let re = Regex::new("hello", RegexFlags::default())?;
//! assert!(re.is_match("hello world"));
//!
//! // ERE with case-insensitive matching
//! let re = Regex::new("hello+", RegexFlags::ere().ignore_case())?;
//! assert!(re.is_match("HELLOOO"));
//! ```

use ffi::{
    regcomp, regerror, regexec, regfree, RegMatchT, RegexT, REG_EXTENDED, REG_ICASE, REG_NOTBOL,
    REG_NOTEOL,
};
use std::ffi::{c_char, c_int, CStr, CString};
use std::io::{Error, ErrorKind};
use std::ptr;

/// The C library's regex.
#[cfg(unix)]
mod ffi {
    #[cfg(any(target_vendor = "apple", all(target_os = "linux", target_env = "gnu")))]
    pub use libc::REG_STARTEND;
    pub use libc::{
        regcomp, regerror, regex_t as RegexT, regexec, regfree, regmatch_t as RegMatchT,
        REG_EXTENDED, REG_ICASE, REG_NOTBOL, REG_NOTEOL,
    };
}

/// musl's regex, built by `build.rs` under `plib_` names. The layouts and
/// values mirror `vendor/musl-regex/include/regex.h`, which is musl's own
/// except that `regoff_t` is `ptrdiff_t`: musl's pointer-sized `_Addr`, which
/// on 64-bit Windows is not `long` (32 bits there).
#[cfg(windows)]
mod ffi {
    use std::ffi::{c_char, c_int, c_void};

    /// Only ever handled through a pointer by the C side.
    #[repr(C)]
    pub struct RegexT {
        _re_nsub: usize,
        _opaque: *mut c_void,
        _padding: [*mut c_void; 4],
        _nsub2: usize,
        _padding2: c_char,
    }

    /// `regoff_t` is `ptrdiff_t`.
    #[repr(C)]
    pub struct RegMatchT {
        pub rm_so: isize,
        pub rm_eo: isize,
    }

    pub const REG_EXTENDED: c_int = 1;
    pub const REG_ICASE: c_int = 2;
    pub const REG_NOTBOL: c_int = 1;
    pub const REG_NOTEOL: c_int = 2;
    /// plib's addition to musl; see `vendor/musl-regex/README.md`.
    pub const REG_STARTEND: c_int = 4;

    extern "C" {
        #[link_name = "plib_regcomp"]
        pub fn regcomp(preg: *mut RegexT, pattern: *const c_char, cflags: c_int) -> c_int;
        #[link_name = "plib_regexec"]
        pub fn regexec(
            preg: *const RegexT,
            input: *const c_char,
            nmatch: usize,
            pmatch: *mut RegMatchT,
            eflags: c_int,
        ) -> c_int;
        #[link_name = "plib_regfree"]
        pub fn regfree(preg: *mut RegexT);
        #[link_name = "plib_regerror"]
        pub fn regerror(
            errcode: c_int,
            preg: *const RegexT,
            errbuf: *mut c_char,
            errbuf_size: usize,
        ) -> usize;
    }
}

/// Whether `regexec` returned a match. Anything but 0 is none: `REG_NOMATCH`,
/// or an error -- macOS's `REG_ILLSEQ` for text that is not valid in the
/// locale's encoding -- which leaves the match offsets unset. Taking an error
/// for a match made it an empty one at the start of the text.
fn matched(result: c_int) -> bool {
    result == 0
}

/// Whether the C library's `regexec` searches text holding a sequence the
/// locale cannot decode. glibc's does, as GNU grep expects: such a byte is no
/// character, so `.` and a bracket expression never match it, and the rest of
/// the text is searched. Apple's (TRE) stops with `REG_ILLSEQ` and musl's
/// (Windows, vendored) with `REG_NOMATCH`, so nothing in the text matches;
/// [`Regex::exec`] then searches the pieces between such sequences itself.
const REGEXEC_SEARCHES_UNDECODABLE: bool = cfg!(all(target_os = "linux", target_env = "gnu"));

/// Whether a search from an offset sees the text before it, as
/// [`Regex::captures_at_bytes`] means it to: where the C library's
/// `regexec` has `REG_STARTEND` reading before `rm_so`.  Elsewhere the
/// search starts afresh at the offset (Apple's `REG_STARTEND`, or the rest
/// of the text on its own), and a word boundary (`\<`) can match at the
/// offset inside a word.
pub const SEARCH_FROM_SEES_CONTEXT: bool =
    cfg!(any(windows, all(target_os = "linux", target_env = "gnu")));

/// Maximum number of capture groups supported
pub const MAX_CAPTURES: usize = 10;

/// Flags controlling regex compilation behavior.
#[derive(Debug, Clone, Copy, Default)]
pub struct RegexFlags {
    /// Use Extended Regular Expressions (ERE) instead of Basic (BRE)
    pub extended: bool,
    /// Perform case-insensitive matching
    pub ignore_case: bool,
}

impl RegexFlags {
    /// Create flags for Basic Regular Expression (BRE) mode.
    /// This is the default.
    pub fn bre() -> Self {
        Self::default()
    }

    /// Create flags for Extended Regular Expression (ERE) mode.
    pub fn ere() -> Self {
        Self {
            extended: true,
            ignore_case: false,
        }
    }

    /// Enable case-insensitive matching.
    pub fn ignore_case(mut self) -> Self {
        self.ignore_case = true;
        self
    }

    /// Convert to regcomp cflags
    fn to_cflags(self) -> c_int {
        let mut cflags = 0;
        if self.extended {
            cflags |= REG_EXTENDED;
        }
        if self.ignore_case {
            cflags |= REG_ICASE;
        }
        cflags
    }
}

/// A text to search, held as the NUL-terminated string `regexec` reads,
/// made once for any number of searches.
#[derive(Debug, Clone)]
pub struct Subject {
    /// The text as a C string; or, when it holds a NUL of its own and so is
    /// no C string, the text, which nothing matches in.
    text: Result<CString, Vec<u8>>,
}

impl Subject {
    pub fn new(text: &[u8]) -> Self {
        Subject {
            text: CString::new(text).map_err(|e| e.into_vec()),
        }
    }

    /// The text.
    pub fn bytes(&self) -> &[u8] {
        match &self.text {
            Ok(c) => c.as_bytes(),
            Err(v) => v,
        }
    }

    /// The text as a C string, unless it holds a NUL.
    fn c_text(&self) -> Option<&CStr> {
        self.text.as_deref().ok()
    }
}

/// A match location within the input string.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Default)]
pub struct Match {
    /// Start byte offset of the match
    pub start: usize,
    /// End byte offset of the match (exclusive)
    pub end: usize,
}

impl Match {
    /// Returns true if this is an empty/invalid match.
    pub fn is_empty(&self) -> bool {
        self.start == self.end
    }

    /// Extract the matched substring from the original input.
    ///
    /// # Panics
    ///
    /// Panics if the match does not fall on character boundaries. Offsets come
    /// from `regexec` and are byte offsets, and in a single-byte locale a
    /// pattern such as `.` matches one byte of a multi-byte character. Use
    /// [`Match::as_bytes`] where the input may not be text.
    pub fn as_str<'a>(&self, input: &'a str) -> &'a str {
        &input[self.start..self.end]
    }

    /// Extract the matched bytes from the original input.
    pub fn as_bytes<'a>(&self, input: &'a [u8]) -> &'a [u8] {
        &input[self.start..self.end]
    }
}

/// A compiled POSIX regular expression.
pub struct Regex {
    raw: RegexT,
    /// Original pattern, kept for Clone and Debug. Bytes rather than a String
    /// because POSIX patterns are byte strings.
    pattern: Vec<u8>,
    /// Flags used for compilation, kept for Clone
    flags: RegexFlags,
    /// An empty pattern is not compiled at all; see [`Regex::new_bytes`].
    empty: bool,
}

// SAFETY: regex_t is thread-safe for matching (regexec is reentrant)
unsafe impl Send for Regex {}
unsafe impl Sync for Regex {}

impl Regex {
    /// Compile a new regular expression with the given flags.
    ///
    /// # Arguments
    ///
    /// * `pattern` - The regex pattern string
    /// * `flags` - Compilation flags (BRE vs ERE, case sensitivity)
    ///
    /// # Errors
    ///
    /// Returns an error if the pattern is invalid.
    pub fn new(pattern: &str, flags: RegexFlags) -> std::io::Result<Self> {
        Self::new_bytes(pattern.as_bytes(), flags)
    }

    /// Compile a regular expression given as bytes.
    ///
    /// POSIX patterns are byte strings, and this is the implementation the
    /// `&str` entry points delegate to.
    pub fn new_bytes(pattern: &[u8], flags: RegexFlags) -> std::io::Result<Self> {
        // An empty pattern matches the empty string at the start of the
        // subject. It is not handed to regcomp: macOS rejects it outright with
        // REG_EMPTY, and rewriting it to something else (".*" was tried) gives
        // a pattern with entirely different behavior. Matching it directly
        // makes both platforms agree, and agree with what glibc's regcomp
        // already does for it.
        if pattern.is_empty() {
            return Ok(Regex {
                raw: unsafe { std::mem::zeroed::<RegexT>() },
                pattern: Vec::new(),
                flags,
                empty: true,
            });
        }

        let c_pattern =
            CString::new(pattern).map_err(|e| Error::new(ErrorKind::InvalidInput, e))?;

        let mut raw = unsafe { std::mem::zeroed::<RegexT>() };
        let cflags = flags.to_cflags();

        let result = unsafe { regcomp(&mut raw, c_pattern.as_ptr(), cflags) };

        if result != 0 {
            // Get the error message using regerror
            let err_msg = Self::get_error_message(result, &raw);
            unsafe { regfree(&mut raw) };
            return Err(Error::new(
                ErrorKind::InvalidInput,
                format!(
                    "invalid regex '{}': {}",
                    String::from_utf8_lossy(pattern),
                    err_msg
                ),
            ));
        }

        Ok(Regex {
            raw,
            pattern: pattern.to_vec(),
            flags,
            empty: false,
        })
    }

    /// Compile a Basic Regular Expression (BRE).
    ///
    /// Convenience method equivalent to `Regex::new(pattern, RegexFlags::bre())`.
    pub fn bre(pattern: &str) -> std::io::Result<Self> {
        Self::new(pattern, RegexFlags::bre())
    }

    /// Compile an Extended Regular Expression (ERE).
    ///
    /// Convenience method equivalent to `Regex::new(pattern, RegexFlags::ere())`.
    pub fn ere(pattern: &str) -> std::io::Result<Self> {
        Self::new(pattern, RegexFlags::ere())
    }

    /// Compile a Basic Regular Expression (BRE) given as bytes.
    pub fn bre_bytes(pattern: &[u8]) -> std::io::Result<Self> {
        Self::new_bytes(pattern, RegexFlags::bre())
    }

    /// Compile an Extended Regular Expression (ERE) given as bytes.
    pub fn ere_bytes(pattern: &[u8]) -> std::io::Result<Self> {
        Self::new_bytes(pattern, RegexFlags::ere())
    }

    /// All capture groups set to an empty match at `offset`, the result for an
    /// empty pattern.
    fn empty_captures(offset: usize) -> Vec<Match> {
        vec![
            Match {
                start: offset,
                end: offset
            };
            MAX_CAPTURES
        ]
    }

    /// Get error message from regcomp failure using regerror.
    fn get_error_message(errcode: c_int, regex: &RegexT) -> String {
        let mut errbuf = [0u8; 256];
        unsafe {
            regerror(
                errcode,
                regex as *const RegexT,
                errbuf.as_mut_ptr() as *mut c_char,
                errbuf.len(),
            );
        }

        // Find null terminator and convert to string
        let len = errbuf.iter().position(|&b| b == 0).unwrap_or(errbuf.len());
        String::from_utf8_lossy(&errbuf[..len]).to_string()
    }

    /// Search `text` with `regexec`, filling `pmatch` (which may be empty)
    /// with byte offsets into `text`. False when there is no match, or
    /// `text` holds a NUL, which a C string cannot carry.
    ///
    /// Where the C library's `regexec` cannot search past a sequence the
    /// locale does not decode (see [`REGEXEC_SEARCHES_UNDECODABLE`]), a text
    /// it finds nothing in is searched again a piece at a time by
    /// [`Regex::exec_runs`].
    fn exec(&self, text: &[u8], pmatch: &mut [RegMatchT], eflags: c_int) -> bool {
        self.exec_subject(&Subject::new(text), 0, pmatch, eflags)
    }

    /// As [`Regex::exec`], for a match that starts at or after `from`, the
    /// text before `from` being context: `^` does not match at `from` unless
    /// it is 0, and a word boundary at `from` looks at the character before
    /// it. Offsets are into `text`; `pmatch` must not be empty.
    fn exec_from(&self, text: &[u8], from: usize, pmatch: &mut [RegMatchT], eflags: c_int) -> bool {
        self.exec_subject(&Subject::new(text), from, pmatch, eflags)
    }

    /// As [`Regex::exec_from`], on a [`Subject`]: its C string is made
    /// once, for every search of it.  `pmatch` may be empty when `from` is
    /// 0.
    fn exec_subject(
        &self,
        subject: &Subject,
        from: usize,
        pmatch: &mut [RegMatchT],
        eflags: c_int,
    ) -> bool {
        let Some(c_text) = subject.c_text() else {
            return false;
        };
        let found = if from == 0 {
            self.exec_c(c_text, pmatch, eflags)
        } else {
            self.exec_c_from(c_text, from, pmatch, eflags)
        };
        if found {
            return true;
        }
        if REGEXEC_SEARCHES_UNDECODABLE {
            return false;
        }
        let text = subject.bytes();
        match crate::locale::wchar_runs(text) {
            Some(runs) => self.exec_runs(text, &runs, from, pmatch, eflags),
            None => false,
        }
    }

    /// Search `text` one run at a time, `runs` being the pieces between the
    /// sequences the locale cannot decode, as
    /// [`crate::locale::wchar_runs`] gives them.
    ///
    /// Such a sequence is no character, so nothing a pattern can say matches
    /// it, and no match can include it: every match lies within one run, and
    /// the first run that holds a match holds the leftmost one. Only the
    /// first run starts the text and only the last ends it, so the others are
    /// searched with `REG_NOTBOL` or `REG_NOTEOL`: `^` and `$` match where
    /// they would in the whole text, and nowhere else. The offsets found are
    /// moved back to `text`'s, and the text itself is never changed.
    ///
    /// A word boundary is the exception: next to such a sequence the run's
    /// own start or end counts as a non-word character, so `\<` matches
    /// after one, where glibc's `regexec` takes the byte as part of a word.
    ///
    /// A match must start at or after `from`, as for [`Regex::exec_from`]:
    /// runs that end before it are skipped, and the one it falls inside is
    /// searched from there.
    fn exec_runs(
        &self,
        text: &[u8],
        runs: &[std::ops::Range<usize>],
        from: usize,
        pmatch: &mut [RegMatchT],
        eflags: c_int,
    ) -> bool {
        let last = runs.len() - 1;
        for (i, run) in runs.iter().enumerate() {
            if run.end < from {
                continue;
            }
            let mut run_eflags = eflags;
            if i > 0 {
                run_eflags |= REG_NOTBOL;
            }
            if i < last {
                run_eflags |= REG_NOTEOL;
            }
            // `text` holds no NUL: exec made a C string of it.
            let Ok(c_run) = CString::new(&text[run.clone()]) else {
                return false;
            };
            let found = if from > run.start {
                self.exec_c_from(&c_run, from - run.start, pmatch, run_eflags)
            } else {
                self.exec_c(&c_run, pmatch, run_eflags)
            };
            if found {
                for m in pmatch.iter_mut().filter(|m| m.rm_so >= 0) {
                    m.rm_so = (m.rm_so as usize + run.start) as _;
                    m.rm_eo = (m.rm_eo as usize + run.start) as _;
                }
                return true;
            }
        }
        false
    }

    /// One `regexec` call on a C string.
    fn exec_c(&self, text: &CStr, pmatch: &mut [RegMatchT], eflags: c_int) -> bool {
        let pmatch_ptr = if pmatch.is_empty() {
            ptr::null_mut()
        } else {
            pmatch.as_mut_ptr()
        };
        let result = unsafe { regexec(&self.raw, text.as_ptr(), pmatch.len(), pmatch_ptr, eflags) };
        matched(result)
    }

    /// One `regexec` call on a C string, for a match that starts at or after
    /// byte `from`, the text before it being context, as for
    /// [`Regex::exec_from`]. `REG_STARTEND` does that here: glibc's
    /// `regexec`, and plib's musl on Windows, read the character before
    /// `rm_so`. Offsets are into `text`.
    #[cfg(any(windows, all(target_os = "linux", target_env = "gnu")))]
    fn exec_c_from(
        &self,
        text: &CStr,
        from: usize,
        pmatch: &mut [RegMatchT],
        eflags: c_int,
    ) -> bool {
        pmatch[0].rm_so = from as _;
        pmatch[0].rm_eo = text.count_bytes() as _;
        let result = unsafe {
            regexec(
                &self.raw,
                text.as_ptr(),
                pmatch.len(),
                pmatch.as_mut_ptr(),
                eflags | ffi::REG_STARTEND,
            )
        };
        matched(result)
    }

    /// Apple's `regexec` has `REG_STARTEND`, but starts afresh at
    /// `rm_so`: the character before `from` is unseen, and a word boundary
    /// at `from` is taken as if a non-word character came before it; with
    /// `REG_NOTBOL`, `^` does not match there.  The flag still matters:
    /// it gives the end of the text, which `regexec` would otherwise
    /// measure afresh on every call, making a walk over a long line's
    /// matches quadratic.  Offsets are into `text`, as the BSD
    /// `regexec(3)` has them.
    #[cfg(target_vendor = "apple")]
    fn exec_c_from(
        &self,
        text: &CStr,
        from: usize,
        pmatch: &mut [RegMatchT],
        eflags: c_int,
    ) -> bool {
        pmatch[0].rm_so = from as _;
        pmatch[0].rm_eo = text.count_bytes() as _;
        let result = unsafe {
            regexec(
                &self.raw,
                text.as_ptr(),
                pmatch.len(),
                pmatch.as_mut_ptr(),
                eflags | REG_NOTBOL | ffi::REG_STARTEND,
            )
        };
        matched(result)
    }

    /// As the `REG_STARTEND` versions above, where the C library's
    /// `regexec` has no such flag: the rest of the text is searched on its
    /// own, with `REG_NOTBOL`. The character before `from` is then unseen,
    /// and a word boundary at `from` is taken as if a non-word character
    /// came before it.
    #[cfg(not(any(
        windows,
        target_vendor = "apple",
        all(target_os = "linux", target_env = "gnu")
    )))]
    fn exec_c_from(
        &self,
        text: &CStr,
        from: usize,
        pmatch: &mut [RegMatchT],
        eflags: c_int,
    ) -> bool {
        let rest = CStr::from_bytes_with_nul(&text.to_bytes_with_nul()[from..])
            .expect("a C string's tail is a C string");
        if !self.exec_c(rest, pmatch, eflags | REG_NOTBOL) {
            return false;
        }
        for m in pmatch.iter_mut().filter(|m| m.rm_so >= 0) {
            m.rm_so = (m.rm_so as usize + from) as _;
            m.rm_eo = (m.rm_eo as usize + from) as _;
        }
        true
    }

    /// Returns true if the pattern matches anywhere in the input string.
    ///
    /// # Arguments
    ///
    /// * `text` - The string to search
    ///
    /// # Returns
    ///
    /// `true` if the pattern matches, `false` otherwise.
    pub fn is_match(&self, text: &str) -> bool {
        self.is_match_bytes(text.as_bytes())
    }

    /// Returns true if the pattern matches anywhere in the input bytes.
    pub fn is_match_bytes(&self, text: &[u8]) -> bool {
        if self.empty {
            return true;
        }
        self.exec(text, &mut [], 0)
    }

    /// Find the first match in the input string.
    ///
    /// # Arguments
    ///
    /// * `text` - The string to search
    ///
    /// # Returns
    ///
    /// `Some(Match)` with the location of the first match, or `None` if no match.
    pub fn find(&self, text: &str) -> Option<Match> {
        self.find_bytes(text.as_bytes())
    }

    /// Find the first match in the input bytes.
    pub fn find_bytes(&self, text: &[u8]) -> Option<Match> {
        if self.empty {
            return Some(Match { start: 0, end: 0 });
        }
        let mut pmatch = RegMatchT {
            rm_so: -1,
            rm_eo: -1,
        };

        if !self.exec(text, std::slice::from_mut(&mut pmatch), 0) || pmatch.rm_so < 0 {
            return None;
        }

        Some(Match {
            start: pmatch.rm_so as usize,
            end: pmatch.rm_eo as usize,
        })
    }

    /// Find the first match, treating the start of the string as NOT the beginning of a line.
    /// This prevents `^` from matching at the start of `text`.
    pub fn find_notbol(&self, text: &str) -> Option<Match> {
        self.find_notbol_bytes(text.as_bytes())
    }

    /// As [`Regex::find_notbol`], over bytes.
    pub fn find_notbol_bytes(&self, text: &[u8]) -> Option<Match> {
        self.find_bytes_flags(text, true, false)
    }

    /// The first match in the bytes `text`, which are a piece of a longer
    /// subject: `not_bol` says the start of `text` is not the start of the
    /// subject, so `^` cannot match there, and `not_eol` that its end is
    /// not the end, so `$` cannot match there.
    pub fn find_bytes_flags(&self, text: &[u8], not_bol: bool, not_eol: bool) -> Option<Match> {
        if self.empty {
            return Some(Match { start: 0, end: 0 });
        }
        let mut pmatch = RegMatchT {
            rm_so: -1,
            rm_eo: -1,
        };
        let mut eflags = 0;
        if not_bol {
            eflags |= REG_NOTBOL;
        }
        if not_eol {
            eflags |= REG_NOTEOL;
        }
        if !self.exec(text, std::slice::from_mut(&mut pmatch), eflags) || pmatch.rm_so < 0 {
            return None;
        }
        Some(Match {
            start: pmatch.rm_so as usize,
            end: pmatch.rm_eo as usize,
        })
    }

    /// The first match in `text`, a whole line, that starts at or after
    /// `from`: the text before `from` is context, so `^` matches only at the
    /// start of `text`, and a word boundary (`\<`, `\>`, `\b`, `\B`) at
    /// `from` looks at the character before it. `not_eol` says the end of
    /// `text` is not the end of the line, so `$` cannot match there. Offsets
    /// are into `text`.
    ///
    /// Searching `&text[from..]` instead loses the character before `from`:
    /// after `grep -o '\bx'` matched the first `x` of `xx`, `\b` matched
    /// again before the second.
    ///
    /// On macOS the C library cannot see that character (see
    /// [`Regex::exec_c_from`]), and a word boundary at `from` is taken as if
    /// a non-word character came before it.
    pub fn find_bytes_at(&self, text: &[u8], from: usize, not_eol: bool) -> Option<Match> {
        if from > text.len() {
            return None;
        }
        if self.empty {
            return Some(Match {
                start: from,
                end: from,
            });
        }
        let mut pmatch = RegMatchT {
            rm_so: -1,
            rm_eo: -1,
        };
        let eflags = if not_eol { REG_NOTEOL } else { 0 };
        if !self.exec_from(text, from, std::slice::from_mut(&mut pmatch), eflags)
            || pmatch.rm_so < 0
        {
            return None;
        }
        Some(Match {
            start: pmatch.rm_so as usize,
            end: pmatch.rm_eo as usize,
        })
    }

    /// Find all capture groups in the input string.
    ///
    /// Group 0 is always the entire match. Groups 1-9 are the parenthesized
    /// subexpressions (in BRE: `\(...\)`, in ERE: `(...)`).
    ///
    /// # Arguments
    ///
    /// * `text` - The string to search
    ///
    /// # Returns
    ///
    /// `Some(Vec<Match>)` with all capture groups, or `None` if no match.
    /// Empty/unused groups have `start == end == 0`.
    pub fn captures(&self, text: &str) -> Option<Vec<Match>> {
        self.captures_bytes(text.as_bytes())
    }

    /// Find all capture groups in the input bytes.
    ///
    /// Offsets are byte offsets, so a caller holding text must slice with
    /// [`Match::as_bytes`] or check character boundaries itself.
    pub fn captures_bytes(&self, text: &[u8]) -> Option<Vec<Match>> {
        if self.empty {
            return Some(Self::empty_captures(0));
        }
        let mut pmatch: [RegMatchT; MAX_CAPTURES] = unsafe { std::mem::zeroed() };

        if !self.exec(text, &mut pmatch, 0) {
            return None;
        }

        let matches: Vec<Match> = pmatch
            .iter()
            .map(|m| {
                if m.rm_so >= 0 && m.rm_eo >= 0 {
                    Match {
                        start: m.rm_so as usize,
                        end: m.rm_eo as usize,
                    }
                } else {
                    Match::default()
                }
            })
            .collect();

        Some(matches)
    }

    /// Execute regex and return captures, continuing from a given offset.
    ///
    /// This is useful for finding multiple matches in a string.
    ///
    /// # Arguments
    ///
    /// * `text` - The string to search (full string, not a slice)
    /// * `offset` - Byte offset to start searching from
    ///
    /// The text before `offset` is context, as for [`Regex::find_bytes_at`]:
    /// `^` matches only at the start of `text`, and a word boundary at
    /// `offset` looks at the character before it.
    ///
    /// # Returns
    ///
    /// `Some(Vec<Match>)` with captures (positions relative to start of `text`),
    /// or `None` if no match found at or after offset.
    pub fn captures_at(&self, text: &str, offset: usize) -> Option<Vec<Match>> {
        self.captures_at_bytes(text.as_bytes(), offset)
    }

    /// As [`Regex::captures_at`], over bytes.
    pub fn captures_at_bytes(&self, text: &[u8], offset: usize) -> Option<Vec<Match>> {
        self.captures_in(&Subject::new(text), offset)
    }

    /// As [`Regex::captures_at_bytes`], on a [`Subject`]: for the many
    /// searches of one text that walking its matches takes, each costing
    /// the search and not a copy of the text as well.
    pub fn captures_in(&self, subject: &Subject, offset: usize) -> Option<Vec<Match>> {
        if offset > subject.bytes().len() {
            return None;
        }
        if self.empty {
            return Some(Self::empty_captures(offset));
        }
        let mut pmatch: [RegMatchT; MAX_CAPTURES] = unsafe { std::mem::zeroed() };
        if !self.exec_subject(subject, offset, &mut pmatch, 0) {
            return None;
        }
        Some(
            pmatch
                .iter()
                .map(|m| {
                    if m.rm_so >= 0 && m.rm_eo >= 0 {
                        Match {
                            start: m.rm_so as usize,
                            end: m.rm_eo as usize,
                        }
                    } else {
                        Match::default()
                    }
                })
                .collect(),
        )
    }

    /// As [`Regex::captures_at_bytes`], but `text[offset..]` is searched on
    /// its own, with no context before it, and the caller says whether
    /// `offset` is not the beginning of a line (`not_bol`), so `^` must not
    /// match there.
    ///
    /// A caller that rewrites `text` as it goes needs this: once a
    /// replacement at the start has been made, offset 0 of the new text is no
    /// longer the beginning of the original line.
    pub fn captures_at_bytes_notbol(
        &self,
        text: &[u8],
        offset: usize,
        not_bol: bool,
    ) -> Option<Vec<Match>> {
        if offset > text.len() {
            return None;
        }
        if self.empty {
            return Some(Self::empty_captures(offset));
        }

        let substring = &text[offset..];

        let mut pmatch: [RegMatchT; MAX_CAPTURES] = unsafe { std::mem::zeroed() };

        // Without REG_NOTBOL a global substitute re-anchors `^` at every
        // restart: `s/^/> /g` on "abc" produced "> a> b> c> ".
        let flags = if not_bol { REG_NOTBOL } else { 0 };

        if !self.exec(substring, &mut pmatch, flags) {
            return None;
        }

        // Adjust positions to be relative to original string start
        let matches: Vec<Match> = pmatch
            .iter()
            .map(|m| {
                if m.rm_so >= 0 && m.rm_eo >= 0 {
                    Match {
                        start: offset + m.rm_so as usize,
                        end: offset + m.rm_eo as usize,
                    }
                } else {
                    Match::default()
                }
            })
            .collect();

        Some(matches)
    }

    /// Returns an iterator over all non-overlapping matches in the input.
    pub fn find_iter<'r, 't>(&'r self, text: &'t str) -> MatchIter<'r, 't> {
        MatchIter {
            regex: self,
            text,
            offset: 0,
        }
    }

    /// Returns the original pattern as text, or the empty string if the
    /// pattern is not valid UTF-8 (only a byte constructor can produce that).
    pub fn as_str(&self) -> &str {
        std::str::from_utf8(&self.pattern).unwrap_or_default()
    }

    /// Returns the original pattern bytes.
    pub fn as_bytes(&self) -> &[u8] {
        &self.pattern
    }
}

impl Clone for Regex {
    fn clone(&self) -> Self {
        // Re-compile the pattern (regex_t cannot be safely copied)
        Regex::new_bytes(&self.pattern, self.flags).expect("failed to clone already-valid regex")
    }
}

impl Drop for Regex {
    fn drop(&mut self) {
        // An empty pattern was never compiled, so there is nothing to free.
        if !self.empty {
            unsafe { regfree(&mut self.raw) }
        }
    }
}

impl std::fmt::Debug for Regex {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("Regex")
            .field("pattern", &String::from_utf8_lossy(&self.pattern))
            .field("flags", &self.flags)
            .finish()
    }
}

impl PartialEq for Regex {
    fn eq(&self, other: &Self) -> bool {
        self.pattern == other.pattern
            && self.flags.extended == other.flags.extended
            && self.flags.ignore_case == other.flags.ignore_case
    }
}

impl Eq for Regex {}

/// Iterator over all non-overlapping matches in a string.
pub struct MatchIter<'r, 't> {
    regex: &'r Regex,
    text: &'t str,
    offset: usize,
}

impl Iterator for MatchIter<'_, '_> {
    type Item = Match;

    fn next(&mut self) -> Option<Self::Item> {
        if self.offset > self.text.len() {
            return None;
        }

        // The text before the offset is context for `^` and word boundaries.
        let result = self
            .regex
            .find_bytes_at(self.text.as_bytes(), self.offset, false)?;

        // Move past this match for the next iteration, and past one more
        // character after an empty match, so that each is found once.
        self.offset = if !result.is_empty() {
            result.end
        } else {
            let mut next = result.end + 1;
            while next < self.text.len() && !self.text.is_char_boundary(next) {
                next += 1;
            }
            next
        };

        Some(result)
    }
}

#[cfg(test)]
mod tests {

    #[test]
    fn empty_pattern_matches_empty_at_the_start() {
        // macOS regcomp rejects an empty pattern outright, so it is matched
        // directly rather than compiled; both platforms must agree with what
        // glibc does for it.
        let re = Regex::bre("").expect("an empty pattern is valid");
        assert!(re.is_match("abc"));
        assert_eq!(re.find("abc"), Some(Match { start: 0, end: 0 }));
        let caps = re.captures("abc").expect("empty matches");
        assert_eq!(caps[0], Match { start: 0, end: 0 });
        assert_eq!(
            re.captures_at("abc", 2).unwrap()[0],
            Match { start: 2, end: 2 }
        );
        assert_eq!(re.as_str(), "");
    }

    #[test]
    fn byte_patterns_and_subjects() {
        // POSIX operands are byte strings, and need not be valid text.
        //
        // `.` matches an invalid-UTF-8 byte only in the C locale, so this holds
        // the locale lock: a `locale` test running in parallel would otherwise
        // have the process in UTF-8 and `\xff` would match nothing.
        let _guard = crate::locale_test_lock();
        let re = Regex::bre_bytes(b"a.b").expect("valid");
        let subject = b"xa\xffb";
        let caps = re.captures_bytes(subject).expect("should match");
        assert_eq!(caps[0], Match { start: 1, end: 4 });
        assert_eq!(caps[0].as_bytes(subject), b"a\xffb");
        assert!(re.is_match_bytes(subject));
        assert_eq!(re.find_bytes(subject), Some(Match { start: 1, end: 4 }));
    }

    #[test]
    fn byte_and_str_entry_points_agree() {
        let re = Regex::bre("h\\(.*\\)o").expect("valid");
        assert_eq!(re.captures("hello"), re.captures_bytes(b"hello"));
        assert_eq!(re.find("hello"), re.find_bytes(b"hello"));
        assert_eq!(re.is_match("hello"), re.is_match_bytes(b"hello"));
    }

    #[test]
    fn match_offsets_are_bytes_not_characters() {
        // The offsets come from regexec and are byte offsets; a caller holding
        // text has to slice with as_bytes or check boundaries.
        //
        // Locale-dependent for the same reason: in UTF-8 the two bytes of "é"
        // are one character, so `..` would need a second one.
        let _guard = crate::locale_test_lock();
        let re = Regex::bre("..").expect("valid");
        let subject = "é".as_bytes(); // two bytes, one character
        let m = re.find_bytes(subject).expect("matches two bytes");
        assert_eq!(m, Match { start: 0, end: 2 });
        assert_eq!(m.as_bytes(subject), subject);
    }
    use super::*;

    /// A subject searched many times finds what a fresh search would; one
    /// holding a NUL matches nothing.
    #[test]
    fn test_captures_in_a_subject() {
        let re = Regex::bre("a").unwrap();
        let subject = Subject::new(b"xaxa");
        assert_eq!(subject.bytes(), b"xaxa");
        let at = |from| re.captures_in(&subject, from).map(|c| c[0].start);
        assert_eq!((at(0), at(2), at(4), at(5)), (Some(1), Some(3), None, None));
        let start = Regex::bre("^x").unwrap();
        assert_eq!(start.captures_in(&subject, 0).map(|c| c[0].start), Some(0));
        assert_eq!(start.captures_in(&subject, 2), None);
        assert!(re.captures_in(&Subject::new(b"a\0a"), 0).is_none());
    }

    #[test]
    fn test_bre_simple_match() {
        let re = Regex::bre("hello").unwrap();
        assert!(re.is_match("hello world"));
        assert!(re.is_match("say hello"));
        assert!(!re.is_match("HELLO"));
        assert!(!re.is_match("hi"));
    }

    #[test]
    fn test_ere_simple_match() {
        let re = Regex::ere("hello+").unwrap();
        assert!(re.is_match("hellooooo"));
        assert!(re.is_match("hello"));
        assert!(!re.is_match("hell"));
    }

    #[test]
    fn test_case_insensitive() {
        let re = Regex::new("hello", RegexFlags::bre().ignore_case()).unwrap();
        assert!(re.is_match("HELLO"));
        assert!(re.is_match("Hello"));
        assert!(re.is_match("hello"));
    }

    #[test]
    fn test_ere_case_insensitive() {
        let re = Regex::new("hello+", RegexFlags::ere().ignore_case()).unwrap();
        assert!(re.is_match("HELLOOO"));
        assert!(re.is_match("Hello"));
    }

    #[test]
    fn test_find() {
        let re = Regex::bre("world").unwrap();
        let m = re.find("hello world").unwrap();
        assert_eq!(m.start, 6);
        assert_eq!(m.end, 11);
        assert_eq!(m.as_str("hello world"), "world");
    }

    #[test]
    fn test_find_no_match() {
        let re = Regex::bre("xyz").unwrap();
        assert!(re.find("hello world").is_none());
    }

    #[test]
    fn test_find_iter() {
        let re = Regex::bre("a").unwrap();
        let matches: Vec<Match> = re.find_iter("abracadabra").collect();
        assert_eq!(matches.len(), 5);
        assert_eq!(matches[0], Match { start: 0, end: 1 });
        assert_eq!(matches[1], Match { start: 3, end: 4 });
        assert_eq!(matches[2], Match { start: 5, end: 6 });
        assert_eq!(matches[3], Match { start: 7, end: 8 });
        assert_eq!(matches[4], Match { start: 10, end: 11 });
    }

    #[test]
    fn test_captures_bre() {
        // BRE uses \( \) for groups
        let re = Regex::bre(r"^\(.*\)$").unwrap();
        let caps = re.captures("hello").unwrap();
        assert_eq!(caps[0], Match { start: 0, end: 5 }); // Full match
        assert_eq!(caps[1], Match { start: 0, end: 5 }); // Group 1
    }

    #[test]
    fn test_captures_ere() {
        // ERE uses ( ) for groups
        let re = Regex::ere(r"^(.*)$").unwrap();
        let caps = re.captures("hello").unwrap();
        assert_eq!(caps[0], Match { start: 0, end: 5 }); // Full match
        assert_eq!(caps[1], Match { start: 0, end: 5 }); // Group 1
    }

    #[test]
    fn test_invalid_pattern() {
        let result = Regex::bre("[invalid");
        assert!(result.is_err());
        let err = result.unwrap_err();
        assert!(err.to_string().contains("invalid regex"));
    }

    #[test]
    fn test_clone() {
        let re1 = Regex::bre("hello").unwrap();
        let re2 = re1.clone();
        assert!(re2.is_match("hello"));
        assert_eq!(re1.as_str(), re2.as_str());
    }

    #[test]
    fn test_empty_pattern() {
        // An empty pattern is matched directly rather than compiled, so this
        // holds on macOS too, where regcomp rejects it.
        let re = Regex::bre("").unwrap();
        assert!(re.is_match("anything"));
    }

    #[test]
    fn test_anchors() {
        let re = Regex::bre("^hello$").unwrap();
        assert!(re.is_match("hello"));
        assert!(!re.is_match("hello world"));
        assert!(!re.is_match("say hello"));
    }

    #[test]
    fn test_special_bre_chars() {
        // In BRE, ( is literal, \( is grouping
        let re = Regex::bre("main(").unwrap();
        assert!(re.is_match("int main() {"));
    }

    #[test]
    fn test_special_ere_chars() {
        // In ERE, ( is grouping, \( is literal
        let re = Regex::ere(r"main\(").unwrap();
        assert!(re.is_match("int main() {"));
    }

    #[test]
    fn test_captures_at_empty_string() {
        // Regression test: captures_at must use `offset > text.len()` not `offset >= text.len()`
        // to allow patterns like ^$ to match empty strings
        let re = Regex::bre("^$").unwrap();

        // Pattern ^$ should match an empty string
        let caps = re.captures("");
        assert!(caps.is_some(), "^$ should match empty string");

        // captures_at with offset 0 on empty string should also match
        let caps = re.captures_at("", 0);
        assert!(
            caps.is_some(),
            "captures_at(\"\", 0) should match ^$ pattern"
        );

        // The match should be at position 0..0 (zero-length match)
        let caps = caps.unwrap();
        assert_eq!(caps[0].start, 0);
        assert_eq!(caps[0].end, 0);

        // captures_at with offset past end should return None
        let caps = re.captures_at("", 1);
        assert!(caps.is_none(), "captures_at(\"\", 1) should return None");
    }

    #[test]
    fn test_find_iter_empty_string() {
        // Regression test: find_iter must handle empty strings correctly
        let re = Regex::bre("^$").unwrap();

        // find_iter on empty string should yield exactly one match
        let matches: Vec<Match> = re.find_iter("").collect();
        assert_eq!(matches.len(), 1, "^$ should match empty string once");
        assert_eq!(matches[0], Match { start: 0, end: 0 });
    }

    #[test]
    fn test_find_iter_multibyte_zero_width() {
        // Regression test: zero-width match must not split multi-byte UTF-8 characters
        // "aéb" — é is 2 bytes (U+00E9), so "a*" zero-width matches between bytes
        // must skip to the next char boundary
        let re = Regex::ere("a*").unwrap();
        let matches: Vec<Match> = re.find_iter("aéb").collect();
        // Expected: "a" at 0..1, "" at 1..1 (before é), "" at 3..3 (before b), "" at 4..4 (end)
        assert_eq!(matches.len(), 4, "should produce 4 matches without panic");
        assert_eq!(matches[0], Match { start: 0, end: 1 });
    }

    #[test]
    fn test_captures_at_end_of_string() {
        // Test that $ anchor works at end of non-empty string
        let re = Regex::bre("$").unwrap();

        // $ should match at the end of "hello" (position 5)
        let caps = re.captures_at("hello", 5);
        assert!(
            caps.is_some(),
            "$ should match at end of string (offset == len)"
        );
        let caps = caps.unwrap();
        assert_eq!(caps[0].start, 5);
        assert_eq!(caps[0].end, 5);
    }

    /// Past offset 0 the substring's first byte is not a beginning of line.
    /// Without REG_NOTBOL a global substitute loop re-anchors `^` at each
    /// restart, so `s/^/> /g` on "abc" yielded "> a> b> c> ".
    #[test]
    fn test_captures_at_does_not_reanchor_bol() {
        let re = Regex::new("^", RegexFlags::bre()).unwrap();
        assert!(
            re.captures_at("abc", 0).is_some(),
            "^ must match at the start of the text"
        );
        for offset in 1..=3 {
            assert!(
                re.captures_at("abc", offset).is_none(),
                "^ must not match at offset {}",
                offset
            );
        }
    }

    /// `$` is unaffected: the substring really does end where the text ends.
    #[test]
    fn test_captures_at_bytes_notbol_follows_the_caller() {
        // Text rewritten in place: offset 0 is no longer the start of a line
        // once a replacement has been made there.
        let re = Regex::new("^a", RegexFlags::bre()).unwrap();
        assert!(re.captures_at_bytes_notbol(b"ab", 0, false).is_some());
        assert!(re.captures_at_bytes_notbol(b"ab", 0, true).is_none());
        let caret = Regex::new("^", RegexFlags::bre()).unwrap();
        assert!(caret.captures_at_bytes_notbol(b"ab", 1, false).is_some());
    }

    #[test]
    fn test_captures_at_still_matches_eol() {
        let re = Regex::new("$", RegexFlags::bre()).unwrap();
        assert!(re.captures_at("abc", 3).is_some());
    }

    #[test]
    fn bre_backreference() {
        let re = Regex::bre(r"^\(a*\)b\1$").unwrap();
        let caps = re.captures("aabaa").expect("matches");
        assert_eq!(caps[0], Match { start: 0, end: 5 });
        assert_eq!(caps[1], Match { start: 0, end: 2 });
        assert!(!re.is_match("aaba"));

        let re = Regex::bre(r"\(ab\)\1").unwrap();
        assert_eq!(re.find("xxabab"), Some(Match { start: 2, end: 6 }));
        assert!(!re.is_match("abba"));
    }

    /// POSIX picks the longest of the leftmost matches, not the first
    /// alternative that matches.
    #[test]
    fn leftmost_longest() {
        let re = Regex::ere("a|ab").unwrap();
        assert_eq!(re.find("xabc"), Some(Match { start: 1, end: 3 }));

        let re = Regex::ere("(a|ab)(c|bcd)").unwrap();
        assert_eq!(re.find("abcd"), Some(Match { start: 0, end: 4 }));

        let re = Regex::bre("x*").unwrap();
        assert_eq!(re.find("xxxy"), Some(Match { start: 0, end: 3 }));
    }

    #[test]
    fn bracket_classes() {
        let re = Regex::ere("[[:digit:]]+").unwrap();
        assert_eq!(re.find("ab123c"), Some(Match { start: 2, end: 5 }));

        let re = Regex::ere("[[:alpha:]][[:alnum:]_]*").unwrap();
        assert_eq!(re.find("12 foo_9 x"), Some(Match { start: 3, end: 8 }));

        let re = Regex::ere("[[:upper:]][[:lower:]]+").unwrap();
        assert_eq!(re.find("abc Def"), Some(Match { start: 4, end: 7 }));

        // blank is space and tab, and not newline.
        let re = Regex::ere("a[[:blank:]]b").unwrap();
        assert!(re.is_match("a b"));
        assert!(re.is_match("a\tb"));
        assert!(!re.is_match("a\nb"));

        let re = Regex::ere("[^[:space:]]+").unwrap();
        assert_eq!(re.find(" \t xy z"), Some(Match { start: 3, end: 5 }));

        let re = Regex::bre("[[:punct:]]").unwrap();
        assert_eq!(re.find("ab,c"), Some(Match { start: 2, end: 3 }));

        assert!(Regex::bre("[[:nosuchclass:]]").is_err());
    }

    #[test]
    fn ignore_case_ranges_and_backreferences() {
        let re = Regex::new("[a-c]x", RegexFlags::bre().ignore_case()).unwrap();
        assert_eq!(re.find("zBX"), Some(Match { start: 1, end: 3 }));

        // The group itself ignores case. Whether the back-reference then
        // matches its text in another case differs: glibc's does, musl's
        // (Windows) compares bytes.
        let re = Regex::new(r"\(ab\)\1", RegexFlags::bre().ignore_case()).unwrap();
        assert!(re.is_match("ABAB"));
        assert!(re.is_match("xAbAb"));
    }

    #[test]
    fn notbol_suppresses_caret_only() {
        let re = Regex::bre("^a").unwrap();
        assert_eq!(re.find("abc"), Some(Match { start: 0, end: 1 }));
        assert_eq!(re.find_notbol("abc"), None);

        let re = Regex::bre("a").unwrap();
        assert_eq!(re.find_notbol("abc"), Some(Match { start: 0, end: 1 }));

        let re = Regex::bre("c$").unwrap();
        assert_eq!(re.find_notbol("abc"), Some(Match { start: 2, end: 3 }));
    }

    /// Restores `LC_CTYPE` when dropped, so a failing assertion cannot leave
    /// the process in another locale for the tests after it.
    /// On Windows it also restores plib's own reading of `LC_CTYPE`, which
    /// [`crate::diag::init_locale`] sets beside the C runtime's.
    struct CtypeRestore {
        saved: Vec<u8>,
        #[cfg(windows)]
        mode: crate::locale::CtypeMode,
    }

    impl Drop for CtypeRestore {
        fn drop(&mut self) {
            gettextrs::setlocale(gettextrs::LocaleCategory::LcCType, self.saved.clone());
            #[cfg(windows)]
            crate::locale::set_ctype_mode(self.mode);
        }
    }

    /// Switch `LC_CTYPE` to UTF-8 until the result is dropped. `None` when the
    /// C runtime has no UTF-8 locale: a Unix host may have none installed,
    /// and the msvcrt that the Windows `-gnu` targets link (as under Wine)
    /// has none at all. The UCRT of an MSVC build always has one.
    fn utf8_ctype() -> Option<CtypeRestore> {
        use gettextrs::{setlocale, LocaleCategory};
        const NAMES: &[&str] = if cfg!(windows) {
            &[".UTF-8"]
        } else {
            &["C.UTF-8", "C.utf8", "en_US.UTF-8", "en_US.utf8"]
        };
        // SAFETY: a null locale only queries; the returned string is copied
        // before the next setlocale call can invalidate it.
        let saved = unsafe {
            let p = libc::setlocale(libc::LC_CTYPE, ptr::null());
            assert!(!p.is_null(), "LC_CTYPE has a name");
            std::ffi::CStr::from_ptr(p).to_bytes().to_vec()
        };
        let restore = CtypeRestore {
            saved,
            #[cfg(windows)]
            mode: crate::locale::ctype_mode(),
        };
        let found = NAMES
            .iter()
            .any(|name| setlocale(LocaleCategory::LcCType, *name).is_some());
        #[cfg(target_env = "msvc")]
        assert!(found, "the UCRT accepts setlocale(LC_CTYPE, \".UTF-8\")");
        #[cfg(windows)]
        if found {
            crate::locale::set_ctype_mode(crate::locale::CtypeMode::Unicode);
        }
        found.then_some(restore)
    }

    /// Under a UTF-8 `LC_CTYPE` a multibyte character is one character to the
    /// pattern, and offsets are still bytes.
    #[test]
    fn utf8_multibyte_pattern() {
        let _guard = crate::locale_test_lock();
        let Some(_ctype) = utf8_ctype() else {
            return;
        };

        // "é" is two bytes but one character, so `.` takes all of it.
        let re = Regex::bre("^.$").unwrap();
        assert!(re.is_match("é"));
        let re = Regex::bre("^..$").unwrap();
        assert!(!re.is_match("é"));

        let re = Regex::ere("é+").unwrap();
        assert_eq!(re.find("xééy"), Some(Match { start: 1, end: 5 }));

        let re = Regex::ere("[àé]x").unwrap();
        assert_eq!(re.find("aàx"), Some(Match { start: 1, end: 4 }));

        let re = Regex::ere("[^é]").unwrap();
        assert_eq!(re.find("éa"), Some(Match { start: 2, end: 3 }));

        // Back-references after a multibyte character: musl's backtracking
        // matcher took every character to be one byte here, which the vendored
        // copy fixes (see vendor/musl-regex/README.md). Apple's libc regex
        // comes from the same TRE code and still has the flaw, and on macOS
        // plib uses the system engine, so these hold everywhere but there.
        if cfg!(not(target_vendor = "apple")) {
            let re = Regex::bre(r"\(ü\)\1").unwrap();
            assert_eq!(re.find("aüü"), Some(Match { start: 1, end: 5 }));
            let re = Regex::bre(r"\(a\)\1").unwrap();
            assert_eq!(re.find("üaa"), Some(Match { start: 2, end: 4 }));
            let re = Regex::bre(r"\(.\)\1").unwrap();
            assert_eq!(re.find("xéüü"), Some(Match { start: 3, end: 7 }));
        }
    }

    /// A piece of a subject matches `^` and `$` only at the subject's ends.
    #[test]
    fn find_bytes_flags_anchors_only_at_the_subject_ends() {
        let find = |pattern: &str, text: &str, not_bol, not_eol| {
            Regex::ere(pattern)
                .unwrap()
                .find_bytes_flags(text.as_bytes(), not_bol, not_eol)
        };
        let at = |start, end| Some(Match { start, end });
        assert_eq!(find("^a", "ab", false, false), at(0, 1));
        assert_eq!(find("^a", "ab", true, false), None);
        assert_eq!(find("b$", "ab", false, false), at(1, 2));
        assert_eq!(find("b$", "ab", false, true), None);
        assert_eq!(find("b", "ab", true, true), at(1, 2));
    }

    /// A search from an offset sees the text before it: `^` does not match
    /// there, and a word boundary there looks at the character before it.
    #[test]
    fn find_bytes_at_sees_the_character_before() {
        let find = |pattern: &str, text: &str, from| {
            Regex::bre(pattern)
                .unwrap()
                .find_bytes_at(text.as_bytes(), from, false)
        };
        let at = |start, end| Some(Match { start, end });
        assert_eq!(find("^x", "xx", 0), at(0, 1));
        assert_eq!(find("^x", "xx", 1), None);
        assert_eq!(find("x", "xx yxx", 1), at(1, 2));
        assert_eq!(find("x$", "xx", 1), at(1, 2));
        assert_eq!(find("x*", "xx", 2), at(2, 2));
        assert_eq!(find("x", "xx", 3), None);
        assert_eq!(find("", "xx", 1), at(1, 1));
        let re = Regex::bre("x$").unwrap();
        assert_eq!(re.find_bytes_at(b"xx", 1, true), None);
        // Apple's regexec cannot be shown the character before `from`.
        if cfg!(not(target_vendor = "apple")) {
            assert_eq!(find(r"\bx", "xx yxx", 1), None);
            assert_eq!(find(r"\<x", "xx yxx", 1), None);
            assert_eq!(find(r"\Bx", "xx yxx", 1), at(1, 2));
            assert_eq!(find(r"\bx", "xx yx x", 1), at(6, 7));
            // A back-reference takes the other matcher in musl.
            assert_eq!(find(r"\b\(x\)\1", "xxx xx", 1), at(4, 6));
            assert_eq!(find(r"\B\(x\)\1", "xxx xx", 1), at(1, 3));
        }
    }

    /// `find_iter` and `captures_at` search on with the text before the
    /// offset as context, and find an empty match once.
    #[test]
    fn later_searches_see_the_text_before_them() {
        let re = Regex::bre("$").unwrap();
        let found: Vec<Match> = re.find_iter("ab").collect();
        assert_eq!(found, [Match { start: 2, end: 2 }]);
        let re = Regex::bre("x*").unwrap();
        let found: Vec<Match> = re.find_iter("axb").collect();
        assert_eq!(
            found,
            [
                Match { start: 0, end: 0 },
                Match { start: 1, end: 2 },
                Match { start: 2, end: 2 },
                Match { start: 3, end: 3 },
            ]
        );
        let re = Regex::bre(r"\(x\)\(y\)*").unwrap();
        let caps = re.captures_at("axx", 2).unwrap();
        assert_eq!(caps[0], Match { start: 2, end: 3 });
        assert_eq!(caps[1], Match { start: 2, end: 3 });
        assert_eq!(caps[2], Match::default());
        assert_eq!(re.captures_at("axx", 4), None);
        if cfg!(not(target_vendor = "apple")) {
            let re = Regex::bre(r"\bx").unwrap();
            let found: Vec<Match> = re.find_iter("xx yxx").collect();
            assert_eq!(found, [Match { start: 0, end: 1 }]);
            assert_eq!(re.captures_at("xx", 1), None);
            let re = Regex::bre(r"\B").unwrap();
            let found: Vec<usize> = re.find_iter("ab c").map(|m| m.start).collect();
            assert_eq!(found, [1]);
        }
    }

    /// Under a UTF-8 `LC_CTYPE` the character before the offset a search
    /// starts from may be several bytes, or none at all.
    #[test]
    fn utf8_find_bytes_at_sees_the_character_before() {
        let _guard = crate::locale_test_lock();
        let Some(_ctype) = utf8_ctype() else {
            return;
        };
        let find = |pattern: &str, text: &[u8], from| {
            Regex::bre(pattern)
                .unwrap()
                .find_bytes_at(text, from, false)
        };
        let at = |start, end| Some(Match { start, end });
        assert_eq!(find("x", b"\xffx\xffx", 2), at(3, 4));
        if cfg!(not(target_vendor = "apple")) {
            assert_eq!(find(r"\bx", "éx".as_bytes(), 2), None);
            assert_eq!(find(r"\Bx", "éx".as_bytes(), 2), at(2, 3));
            assert_eq!(find(r"\Bx", "·éx".as_bytes(), 4), at(4, 5));
            assert_eq!(find(r"\bx", "·x".as_bytes(), 2), at(2, 3));
            // After a byte that begins no character.
            assert_eq!(find(r"\Bx", b"\xffxx", 2), at(2, 3));
        }
    }

    /// Under a UTF-8 `LC_CTYPE` a byte that begins no character is no
    /// character: nothing in a pattern matches it, `^` and `$` do not match
    /// beside it, and the rest of the text is still searched, on every
    /// platform, whatever the C library's `regexec` makes of such text.
    #[test]
    fn utf8_text_with_an_invalid_byte_is_searched() {
        let _guard = crate::locale_test_lock();
        let Some(_ctype) = utf8_ctype() else {
            return;
        };

        let find = |pattern: &str, text: &[u8]| Regex::bre(pattern).unwrap().find_bytes(text);
        let at = |start, end| Some(Match { start, end });
        assert!(Regex::bre("foo").unwrap().is_match_bytes(b"x\xff foo"));
        assert_eq!(find("foo", b"x\xff foo"), at(3, 6));
        assert_eq!(find("é", b"\xff\xfe\xc3\xa9"), at(2, 4));
        assert_eq!(find("o*$", b"foo\xff"), at(4, 4));
        assert_eq!(find("^", b"\xffa"), at(0, 0));
        assert_eq!(find("$", b"a\xff"), at(2, 2));
        for (pattern, text) in [
            ("x.", &b"x\xff"[..]),
            ("x[^a]", b"x\xff"),
            ("x.*foo", b"x\xff foo"),
            ("^a", b"\xffa"),
            ("a$", b"a\xff"),
            ("^$", b"\xff"),
            ("é", b"\xc3"),
        ] {
            assert_eq!(find(pattern, text), None, "{pattern:?} in {text:?}");
        }

        let re = Regex::bre(r"\(f\)\(o*\)").unwrap();
        let caps = re.captures_bytes(b"\xffx\xfffoo").unwrap();
        assert_eq!(
            &caps[..3],
            &[at(3, 6).unwrap(), at(3, 4).unwrap(), at(4, 6).unwrap()]
        );
        assert_eq!(caps[3], Match::default());
        // A search that starts later keeps its own offsets, and its own
        // REG_NOTBOL.
        let re = Regex::bre("^o").unwrap();
        assert_eq!(re.captures_at_bytes(b"f\xffoo", 1), None);
        let re = Regex::bre("o").unwrap();
        assert_eq!(
            re.captures_at_bytes(b"f\xffoo", 1).unwrap()[0],
            at(2, 3).unwrap()
        );
        assert_eq!(re.find_notbol_bytes(b"\xffo"), at(1, 2));
    }

    /// The search a run at a time against glibc's own, which searches such
    /// text itself: they must agree (word boundaries aside, which glibc
    /// takes the byte to be part of).
    #[cfg(all(target_os = "linux", target_env = "gnu"))]
    #[test]
    fn search_by_runs_agrees_with_glibc() {
        let _guard = crate::locale_test_lock();
        let Some(_ctype) = utf8_ctype() else {
            return;
        };

        let patterns = [
            "foo",
            "x.",
            "x[^a]",
            "x.*foo",
            "^x",
            "x$",
            "^$",
            "^",
            "$",
            "a$",
            "^a",
            "o*",
            r"\(f\)\(o*\)",
            "é",
            " f",
            ".*",
            r"\(.\)\1",
            "[[:alpha:]]*$",
        ];
        let texts: [&[u8]; 12] = [
            b"x\xff foo",
            b"x\xfffoo",
            b"a\xff",
            b"\xffa",
            b"\xff",
            b"\xff\xfe",
            b"\xc3\xa9\xff \xc3\xa9",
            b"\xc3",
            b"x\xe2\x82 foo",
            b"aa\xffbb\xffoo",
            b"",
            b"plain foo",
        ];
        for pattern in patterns {
            for ere in [false, true] {
                let flags = if ere {
                    RegexFlags::ere()
                } else {
                    RegexFlags::bre()
                };
                let Ok(re) = Regex::new(pattern, flags) else {
                    continue;
                };
                for text in texts {
                    for eflags in [0, REG_NOTBOL] {
                        let mut native: [RegMatchT; MAX_CAPTURES] = unsafe { std::mem::zeroed() };
                        let mut by_runs: [RegMatchT; MAX_CAPTURES] = unsafe { std::mem::zeroed() };
                        let found = re.exec(text, &mut native, eflags);
                        let whole = 0..text.len();
                        let runs = crate::locale::wchar_runs(text);
                        let runs = runs.as_deref().unwrap_or(std::slice::from_ref(&whole));
                        let found_by_runs = re.exec_runs(text, runs, 0, &mut by_runs, eflags);
                        let what = format!("{pattern:?} (ere {ere}) in {text:?}, eflags {eflags}");
                        assert_eq!(found, found_by_runs, "{what}");
                        if found {
                            let offsets = |m: &[RegMatchT]| {
                                m.iter().map(|m| (m.rm_so, m.rm_eo)).collect::<Vec<_>>()
                            };
                            assert_eq!(offsets(&native), offsets(&by_runs), "{what}");
                        }
                    }
                }
            }
        }
    }
}
