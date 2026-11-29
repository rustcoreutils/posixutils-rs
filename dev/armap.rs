//
// Copyright (c) 2026 Jeff Garzik
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//

//! The archive symbol index, shared by ar and strip.

use object::{Object, ObjectSymbol, SymbolKind};

/// The names an archive's symbol index lists for one member: the symbols
/// it defines for other objects -- global or weak, defined or common.
/// A local symbol is not listed: no other object can resolve to it.
///
/// A name is the bytes the object file has for it: it need not be text in
/// any encoding, and is listed all the same.
///
/// `None` when `data` is not an object file at all, which is not the same
/// as an object that exports nothing (`Some` of an empty list): a symbol
/// table records the second.
pub fn member_symbols(data: &[u8]) -> Option<Vec<Vec<u8>>> {
    let file = object::read::File::parse(data).ok()?;
    Some(
        file.symbols()
            .filter(|s| s.is_global() && !s.is_undefined())
            .filter(|s| !matches!(s.kind(), SymbolKind::Section | SymbolKind::File))
            .filter_map(|s| s.name_bytes().ok().map(<[u8]>::to_vec))
            .collect(),
    )
}
