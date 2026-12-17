//
// Copyright (c) 2025 Jeff Garzik
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//

//! The buffers text is yanked, deleted and put through (POSIX ex, the
//! `buffer` term): the unnamed buffer, the named buffers `a` to `z` (`A` to
//! `Z` append), and the numbered buffers `1` to `9`, which keep the last
//! deletes of the kinds vi numbers.

/// The text of a buffer, and whether it is in line mode.
#[derive(Debug, Clone)]
pub struct RegisterContent {
    /// The text content.
    pub text: String,
    /// Whether this is line-wise content.
    pub linewise: bool,
}

impl RegisterContent {
    /// Create new register content.
    pub fn new(text: String, linewise: bool) -> Self {
        Self { text, linewise }
    }

    /// Create character-wise content.
    pub fn chars(text: String) -> Self {
        Self::new(text, false)
    }

    /// Create line-wise content.
    pub fn lines(text: String) -> Self {
        Self::new(text, true)
    }

    /// Append `more` to this text, as an uppercase buffer name does: the
    /// mode becomes `more`'s, and at least one line is added -- a new line
    /// starts unless the text already ends one (POSIX ex, buffers).
    fn append(&mut self, more: RegisterContent) {
        if !self.text.is_empty() && !self.text.ends_with('\n') {
            self.text.push('\n');
        }
        self.text.push_str(&more.text);
        self.linewise = more.linewise;
    }
}

/// Every buffer.
#[derive(Debug, Default)]
pub struct Registers {
    /// The unnamed buffer.
    unnamed: Option<RegisterContent>,
    /// `a` to `z`.
    named: [Option<RegisterContent>; 26],
    /// `1` to `9`, most recent first.
    numbered: [Option<RegisterContent>; 9],
}

impl Registers {
    /// Create a new register storage.
    pub fn new() -> Self {
        Self::default()
    }

    /// The buffer called `name`: `"` is the unnamed one, an uppercase
    /// letter its lowercase buffer.
    pub fn get(&self, name: char) -> Option<&RegisterContent> {
        match name {
            '"' => self.unnamed.as_ref(),
            'a'..='z' | 'A'..='Z' => self.named[letter(name)].as_ref(),
            '1'..='9' => self.numbered[(name as u8 - b'1') as usize].as_ref(),
            _ => None,
        }
    }

    /// Get the default (unnamed) register.
    pub fn get_unnamed(&self) -> Option<&RegisterContent> {
        self.unnamed.as_ref()
    }

    /// Set the unnamed register.
    pub fn set_unnamed(&mut self, content: RegisterContent) {
        self.unnamed = Some(content);
    }

    /// Put `content` in the buffer called `name`: `"` is the unnamed
    /// one; a lowercase letter replaces a named buffer, an uppercase one
    /// appends to it.  The numbered buffers are filled only by
    /// [`Self::store`].
    pub fn set(&mut self, name: char, content: RegisterContent) {
        let slot = match name {
            '"' => &mut self.unnamed,
            'a'..='z' | 'A'..='Z' => &mut self.named[letter(name)],
            _ => return,
        };
        match slot {
            Some(existing) if name.is_ascii_uppercase() => existing.append(content),
            _ => *slot = Some(content),
        }
    }

    /// Keep `content`, yanked or deleted: in the unnamed buffer, in
    /// buffer `target` if one was named, and with `numbered` -- a vi `c`
    /// or `d` of the kind POSIX numbers -- in buffer 1, the numbered
    /// buffers moving up one and 9 falling off.
    pub fn store(&mut self, target: Option<char>, content: RegisterContent, numbered: bool) {
        if numbered {
            self.numbered.rotate_right(1);
            self.numbered[0] = Some(content.clone());
        }
        if let Some(name) = target {
            self.set(name, content.clone());
        }
        // An uppercase name appended: the unnamed buffer holds what was
        // stored this time, as ever.
        self.set_unnamed(content);
    }

    /// Store a yank: the unnamed buffer, and `register` if named.
    pub fn yank(&mut self, register: Option<char>, content: RegisterContent) {
        self.store(register, content, false);
    }
}

/// The index of letter `name`, either case.
fn letter(name: char) -> usize {
    (name.to_ascii_lowercase() as u8 - b'a') as usize
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn test_unnamed_register() {
        let mut regs = Registers::new();
        regs.set_unnamed(RegisterContent::chars("hello".to_string()));

        let content = regs.get_unnamed().unwrap();
        assert_eq!(content.text, "hello");
        assert!(!content.linewise);
    }

    #[test]
    fn test_named_register() {
        let mut regs = Registers::new();
        regs.set('a', RegisterContent::chars("test".to_string()));

        let content = regs.get('a').unwrap();
        assert_eq!(content.text, "test");
    }

    /// Appending adds a line, and takes the appended text's mode.
    #[test]
    fn test_uppercase_appends() {
        let mut regs = Registers::new();
        regs.set('a', RegisterContent::chars("hello".to_string()));
        regs.set('A', RegisterContent::chars("world".to_string()));
        let content = regs.get('a').unwrap();
        assert_eq!(
            (content.text.as_str(), content.linewise),
            ("hello\nworld", false)
        );
        regs.set('A', RegisterContent::lines("x\n".to_string()));
        let content = regs.get('A').unwrap();
        assert_eq!(
            (content.text.as_str(), content.linewise),
            ("hello\nworld\nx\n", true)
        );
        // Into an empty buffer, an uppercase name just stores.
        regs.set('B', RegisterContent::chars("b".to_string()));
        assert_eq!(regs.get('b').unwrap().text, "b");
    }

    #[test]
    fn test_numbered_registers_shift() {
        let mut regs = Registers::new();
        for i in 1..=10 {
            regs.store(None, RegisterContent::lines(format!("line{i}\n")), true);
        }
        // Most recent is in register 1; the first fell off 9.
        assert_eq!(regs.get('1').unwrap().text, "line10\n");
        assert_eq!(regs.get('2').unwrap().text, "line9\n");
        assert_eq!(regs.get('9').unwrap().text, "line2\n");
    }

    /// A named numbered store goes to both, and to the unnamed buffer.
    #[test]
    fn test_store_named_and_numbered() {
        let mut regs = Registers::new();
        regs.store(Some('a'), RegisterContent::lines("x\n".to_string()), true);
        assert_eq!(regs.get('a').unwrap().text, "x\n");
        assert_eq!(regs.get('1').unwrap().text, "x\n");
        assert_eq!(regs.get_unnamed().unwrap().text, "x\n");
        regs.store(None, RegisterContent::chars("y".to_string()), false);
        assert_eq!(regs.get('1').unwrap().text, "x\n");
        assert_eq!(regs.get_unnamed().unwrap().text, "y");
    }

    #[test]
    fn test_yank_sets_unnamed() {
        let mut regs = Registers::new();
        regs.yank(Some('a'), RegisterContent::chars("yanked".to_string()));

        // Both named and unnamed should be set
        assert_eq!(regs.get('a').unwrap().text, "yanked");
        assert_eq!(regs.get_unnamed().unwrap().text, "yanked");
    }
}
