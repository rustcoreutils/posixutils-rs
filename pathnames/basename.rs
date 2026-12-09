//
// Copyright (c) 2024 Jeff Garzik
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//

use std::ffi::OsString;
use std::io::{self, Write};
use std::os::unix::ffi::OsStrExt;

use clap::Parser;
use gettextrs::gettext;
use plib::diag;

#[derive(Parser)]
#[command(
    version,
    about = gettext("basename - return non-directory portion of a pathname")
)]
struct Args {
    /// Pathname operand, optionally followed by a suffix operand.
    #[arg(
        required = true,
        trailing_var_arg = true,
        value_name = "STRING [SUFFIX]"
    )]
    operands: Vec<OsString>,
}

/// Compute the basename of `string`, removing `suffix` if present, following the
/// POSIX.1-2024 6-step algorithm operating on raw bytes.
fn basename_bytes<'a>(string: &'a [u8], suffix: Option<&[u8]>) -> &'a [u8] {
    // Step 1: a null string yields a null string (implementation choice; the
    // standard permits "." or null).
    if string.is_empty() {
        return b"";
    }

    // Steps 2 & 3: if the string consists entirely of <slash> characters, the
    // result is a single <slash>. (This also covers the "//" case.)
    if string.iter().all(|&b| b == b'/') {
        return b"/";
    }

    // Step 4: remove any trailing <slash> characters.
    let mut end = string.len();
    while end > 0 && string[end - 1] == b'/' {
        end -= 1;
    }
    let trimmed = &string[..end];

    // Step 5: remove the prefix up to and including the last <slash>.
    let comp = match trimmed.iter().rposition(|&b| b == b'/') {
        Some(pos) => &trimmed[pos + 1..],
        None => trimmed,
    };

    // Step 6: remove the suffix, but only if it differs from the whole result
    // and is a proper suffix of it.
    if let Some(suf) = suffix {
        if !suf.is_empty() && comp != suf {
            if let Some(stripped) = comp.strip_suffix(suf) {
                return stripped;
            }
        }
    }

    comp
}

fn show_basename(args: &Args) {
    if args.operands.len() > 2 {
        diag::error(&format!(
            "{} '{}'",
            gettext("extra operand"),
            args.operands[2].to_string_lossy()
        ));
        return;
    }

    let pathname = args.operands[0].as_bytes();
    let suffix = args.operands.get(1).map(|s| s.as_bytes());
    let result = basename_bytes(pathname, suffix);

    // FUTURE DIRECTIONS: treat an embedded <newline> in the output as an error.
    if result.contains(&b'\n') {
        diag::error(&gettext("result contains a newline character"));
        return;
    }

    let mut out = io::stdout().lock();
    if let Err(e) = out.write_all(result).and_then(|_| out.write_all(b"\n")) {
        diag::error(&format!(
            "{}: {}",
            gettext("write error"),
            diag::io_error_text(&e)
        ));
    }
}

fn main() -> Result<(), Box<dyn std::error::Error>> {
    diag::init_locale("basename");

    let args = plib::optarg::parse::<Args>();

    show_basename(&args);

    std::process::exit(diag::exit_status())
}
