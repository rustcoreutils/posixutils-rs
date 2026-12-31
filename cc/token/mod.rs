//
// Copyright (c) 2025-2026 Jeff Garzik
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//
// Token module - lexer and preprocessor
//

pub mod cursor;
pub mod lexer;
pub mod literal;
pub mod ppoutput;
pub mod preprocess;

// Re-export items used by main.rs
pub use lexer::{
    replace_trigraphs, show_token, spellings_merge, strip_bom, token_type_name, write_token,
    StreamTable, TokenType, Tokenizer,
};
pub use preprocess::{
    preprocess_asm_collecting, preprocess_asm_file, preprocess_collecting,
    preprocess_collecting_with_cache, HeaderCache, PreprocessConfig,
};
