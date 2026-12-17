//
// Copyright (c) 2024-2026 Hemi Labs, Inc.
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//

//! Pure lexical helpers for the makefile scanner.
//!
//! Nothing here holds state or touches the filesystem, so each piece is
//! testable on its own.

/// The three parts of a rule line: `target...: [prerequisite...][; command]`.
#[derive(Debug, PartialEq, Eq)]
pub(crate) struct RuleLine {
    pub targets: Vec<String>,
    pub prerequisites: Vec<String>,
    /// The prerequisites after a `|` word: GNU make's order-only ones.
    pub order_only: Vec<String>,
    /// A command given inline after a `<semicolon>`, if any.
    pub inline: Option<String>,
    /// Written `target::`, the GNU double-colon form.
    pub double_colon: bool,
    /// The target pattern of a GNU static pattern rule,
    /// `targets: target-pattern: prereq-patterns`.
    pub target_pattern: Option<String>,
}

/// Drop a trailing comment. POSIX make, Makefile Syntax: a `#` and everything
/// after it, up to the newline, is a comment.
///
/// Must not be applied to command lines — POSIX make, Makefile Execution, hands
/// those to the shell verbatim, where `#` is meaningful (`@echo '#!/bin/sh'`).
///
/// A `#` after a backslash is a literal `#`, and the backslash goes (GNU
/// make): libzstd writes `NUM_SYMBOL := \#`, and build-essential
/// `$(shell grep -v '^\#' ...)`, where a comment would cut the reference in
/// half.
pub(crate) fn strip_comment(line: &str) -> std::borrow::Cow<'_, str> {
    // Most lines have no `#` at all, and then nothing is stripped.
    let Some(first_hash) = line.find('#') else {
        return std::borrow::Cow::Borrowed(line);
    };
    // Bytes rather than characters: `#` and `\` are ASCII, and every byte
    // of a multibyte character ends an escape just as the character does.
    // The scan starts at the backslashes just before the first `#`, if
    // any, as the escape state there depends only on them.
    let backslashes = line[..first_hash]
        .bytes()
        .rev()
        .take_while(|&b| b == b'\\')
        .count();
    let mut escaped = false;
    let mut end = line.len();
    for (i, &b) in line
        .as_bytes()
        .iter()
        .enumerate()
        .skip(first_hash - backslashes)
    {
        match b {
            b'#' if !escaped => {
                end = i;
                break;
            }
            b'\\' => escaped = !escaped,
            _ => escaped = false,
        }
    }
    let code = &line[..end];
    match code.contains("\\#") {
        true => std::borrow::Cow::Owned(code.replace("\\#", "#")),
        false => std::borrow::Cow::Borrowed(code),
    }
}

/// Write each `#` of `text` as `\#`, so that [`strip_comment`] gives it
/// back as it is rather than taking it for a comment.
pub(crate) fn escape_hashes(text: &str) -> std::borrow::Cow<'_, str> {
    match text.contains('#') {
        true => std::borrow::Cow::Owned(text.replace('#', "\\#")),
        false => std::borrow::Cow::Borrowed(text),
    }
}

/// Split on runs of `<blank>`. Deliberately not `split_whitespace`, which also
/// splits on vertical tab, form feed and carriage return; POSIX says `<blank>`,
/// which is `<space>` and `<tab>`.
pub(crate) fn split_words(s: &str) -> Vec<String> {
    s.split([' ', '\t'])
        .filter(|w| !w.is_empty())
        .map(String::from)
        .collect()
}

/// Split the prerequisite side on a `<semicolon>`. POSIX make, Target Rules:
/// text after the semicolon is a command line.
fn split_inline_command(rhs: &str) -> (&str, Option<String>) {
    match rhs.find(';') {
        Some(i) => (&rhs[..i], Some(rhs[i + 1..].trim_start().to_string())),
        None => (rhs, None),
    }
}

/// Split off the target pattern of a GNU static pattern rule.
///
/// `$(OBJS): %.o: %.c` (bzip2) has a second `:` on the prerequisite side,
/// and the single word before it is a `%` pattern. Anything else -- a `:` in
/// an ordinary prerequisite, `all: a:b` -- is left alone.
fn split_static_pattern(text: &str) -> (Option<String>, &str) {
    let Some(colon) = text.find(':') else {
        return (None, text);
    };
    let words = split_words(&text[..colon]);
    match words.as_slice() {
        [pattern] if pattern.contains('%') => (Some(pattern.clone()), &text[colon + 1..]),
        _ => (None, text),
    }
}

/// Split the prerequisite words at a `|` word into the normal and the
/// order-only prerequisites (GNU make). libzstd writes
/// `$(ZSTD_DYNLIB_DIR)/%.o : %.c | $(ZSTD_DYNLIB_DIR)`.
fn split_order_only(mut words: Vec<String>) -> (Vec<String>, Vec<String>) {
    match words.iter().position(|w| w == "|") {
        Some(bar) => {
            let order_only = words.split_off(bar + 1);
            words.pop();
            (words, order_only)
        }
        None => (words, Vec::new()),
    }
}

/// Parse `target [target...]: [prerequisite...][; command]` (POSIX make, Target
/// Rules).
///
/// Every character that is not a `<blank>`, `:`, `;` or `#` is an ordinary name
/// character — including `/` (paths), `(` and `)` (archive members such as
/// `lib.a(member.o)`), `~`, `%`, `"` and `=`.
pub(crate) fn split_rule_line(line: &str) -> Result<RuleLine, String> {
    let colon = line.find(':').ok_or("expected ':'")?;
    let (lhs, rhs) = (&line[..colon], &line[colon + 1..]);

    // `target:: prerequisites` is the GNU double-colon rule. Taking the first
    // `:` alone made the second one a prerequisite literally named `:`, and the
    // makefile failed with `no target ':'` (audit #86).
    let (rhs, double_colon) = match rhs.strip_prefix(':') {
        Some(rest) => (rest, true),
        None => (rhs, false),
    };

    // A semicolon left of the colon would otherwise yield a target literally
    // named `a;b`, silently.
    if lhs.contains(';') {
        return Err("';' before ':'".to_string());
    }

    // An empty target list is returned, not refused: the line was expanded
    // before it got here, and a list that expanded to nothing is a rule for
    // no target (see `Builder::close`).
    let targets = split_words(lhs);

    let (prereq_text, inline) = split_inline_command(rhs);
    let (target_pattern, prereq_text) = split_static_pattern(prereq_text);
    let (prerequisites, order_only) = split_order_only(split_words(prereq_text));
    Ok(RuleLine {
        targets,
        prerequisites,
        order_only,
        inline,
        double_colon,
        target_pattern,
    })
}

#[cfg(test)]
mod tests {
    use super::*;

    fn rule(line: &str) -> RuleLine {
        split_rule_line(line).expect("should parse")
    }

    #[test]
    fn strips_a_trailing_comment() {
        assert_eq!(strip_comment("comment: # this is a comment"), "comment: ");
        assert_eq!(strip_comment("no comment here"), "no comment here");
        assert_eq!(strip_comment("# whole line"), "");
        // An escaped `#` is literal; an escaped backslash escapes nothing.
        assert_eq!(strip_comment("X := \\# # c"), "X := # ");
        assert_eq!(strip_comment("X := a\\\\# c"), "X := a\\\\");
        assert_eq!(strip_comment(&escape_hashes("a#b")), "a#b");
    }

    /// The scan starts near the first `#`; it must still see the
    /// backslashes before it, however many, and non-ASCII text.
    #[test]
    fn strips_comments_as_a_character_by_character_scan_does() {
        fn by_characters(line: &str) -> String {
            let mut escaped = false;
            let mut end = line.len();
            for (i, c) in line.char_indices() {
                match c {
                    '#' if !escaped => {
                        end = i;
                        break;
                    }
                    '\\' => escaped = !escaped,
                    _ => escaped = false,
                }
            }
            line[..end].replace("\\#", "#")
        }
        for slashes in 0..6 {
            for line in [
                format!("a{}# c", "\\".repeat(slashes)),
                format!("{}#b # c", "\\".repeat(slashes)),
                format!("é{}#ü\\# # ö", "\\".repeat(slashes)),
                format!("x\\y{}#", "\\".repeat(slashes)),
            ] {
                assert_eq!(strip_comment(&line), by_characters(&line), "{line:?}");
            }
        }
    }

    #[test]
    fn splits_on_blanks_only() {
        assert_eq!(split_words("a  b\tc"), vec!["a", "b", "c"]);
        assert_eq!(split_words("   "), Vec::<String>::new());
        // <carriage-return> is not a <blank> and stays part of the word.
        assert_eq!(split_words("a\rb"), vec!["a\rb"]);
    }

    // Audit #27: a rule may name more than one target.
    #[test]
    fn accepts_multiple_targets() {
        assert_eq!(rule("a b: c").targets, vec!["a", "b"]);
    }

    // Audit #86: GNU's double-colon rule. Splitting on the first `:` made the
    // second one a prerequisite literally named `:`, which failed later with
    // `no target ':'` -- a diagnostic about the wrong thing entirely.
    #[test]
    fn recognizes_a_double_colon_rule() {
        let r = rule("all:: a");
        assert!(r.double_colon);
        assert_eq!(r.targets, vec!["all"]);
        assert_eq!(r.prerequisites, vec!["a"]);
        assert!(!rule("all: a").double_colon);
    }

    // A `:` on the prerequisite side is not the double-colon form.
    #[test]
    fn accepts_a_colon_in_a_prerequisite() {
        assert_eq!(rule("all: a:b").prerequisites, vec!["a:b"]);
    }

    // Audit #26: `/` is an ordinary name character, in both positions.
    #[test]
    fn accepts_slashes_in_names() {
        let r = rule("sub/dir/out: sub/dir/in.c");
        assert_eq!(r.targets, vec!["sub/dir/out"]);
        assert_eq!(r.prerequisites, vec!["sub/dir/in.c"]);
    }

    // POSIX make, Libraries: a name with parentheses is an archive member and
    // must survive intact for the archive-member mtime lookup.
    #[test]
    fn keeps_archive_member_targets_intact() {
        assert_eq!(
            rule("lib.a(member.o): member.c").targets,
            vec!["lib.a(member.o)"]
        );
    }

    #[test]
    fn takes_an_inline_command() {
        let r = rule("rule: dep ; echo hi");
        assert_eq!(r.prerequisites, vec!["dep"]);
        assert_eq!(r.inline.as_deref(), Some("echo hi"));
    }

    // POSIX make, Inference Rules: `target: ;` is the empty rule -- it has a
    // command, and that command is empty.
    #[test]
    fn empty_rule_has_one_empty_command() {
        let r = rule("rule: ;");
        assert!(r.prerequisites.is_empty());
        assert_eq!(r.inline.as_deref(), Some(""));
    }

    #[test]
    fn recognizes_a_static_pattern_rule() {
        let r = rule("a.o b.o: %.o: %.c common.h");
        assert_eq!(r.targets, vec!["a.o", "b.o"]);
        assert_eq!(r.target_pattern.as_deref(), Some("%.o"));
        assert_eq!(r.prerequisites, vec!["%.c", "common.h"]);
        // Without a `%` before the second colon it is not one.
        let r = rule("all: a:b");
        assert_eq!(r.target_pattern, None);
        assert_eq!(r.prerequisites, vec!["a:b"]);
    }

    #[test]
    fn splits_off_order_only_prerequisites() {
        let r = rule("obj/a.o: a.c a.h | obj");
        assert_eq!(r.prerequisites, vec!["a.c", "a.h"]);
        assert_eq!(r.order_only, vec!["obj"]);
        let r = rule("lib: | dir1 dir2");
        assert!(r.prerequisites.is_empty());
        assert_eq!(r.order_only, vec!["dir1", "dir2"]);
        let r = rule("%.o: %.c | %.d");
        assert_eq!(r.order_only, vec!["%.d"]);
    }

    #[test]
    fn inference_targets_parse() {
        assert_eq!(rule(".c.o:").targets, vec![".c.o"]);
        assert!(rule(".txt.out:  ").prerequisites.is_empty());
    }

    #[test]
    fn rejects_a_semicolon_before_the_colon() {
        assert!(split_rule_line("a;b: c").is_err());
    }

    #[test]
    fn rejects_a_line_without_a_colon() {
        assert!(split_rule_line("nocolon").is_err());
    }

    #[test]
    fn an_empty_target_list_is_returned_empty() {
        let r = rule(": c");
        assert!(r.targets.is_empty());
        assert_eq!(r.prerequisites, vec!["c"]);
    }
}
