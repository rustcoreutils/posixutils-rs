//
// Copyright (c) 2024-2026 Hemi Labs, Inc.
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//

use crate::compiler::compile_program;
use crate::interpreter::{interpret, CliAssignment};
use clap::{CommandFactory, Parser};
use compiler::SourceFile;
use gettextrs::gettext;
use std::ffi::OsString;
use std::fmt::Display;
use std::io::Read;
use std::os::unix::ffi::OsStringExt;

mod charset;
mod compiler;
mod interpreter;
mod program;
mod regex;

#[derive(Parser)]
#[command(version, about = gettext("awk - pattern scanning and processing language"))]
struct Args {
    #[arg(
        short = 'F',
        allow_hyphen_values = true,
        action = clap::ArgAction::Append,
        value_parser = clap::value_parser!(OsString),
        help = gettext("Define the input field separator")
    )]
    separator_strings: Vec<OsString>,

    #[arg(
        short = 'f',
        allow_hyphen_values = true,
        action = clap::ArgAction::Append,
        value_parser = clap::value_parser!(OsString),
        help = gettext("Specify the program files")
    )]
    program_files: Vec<OsString>,

    #[arg(
        short = 'v',
        allow_hyphen_values = true,
        action = clap::ArgAction::Append,
        value_parser = clap::value_parser!(OsString),
        help = gettext("Globals assignments, executed before the start of the program")
    )]
    assignments: Vec<OsString>,

    #[arg(
        trailing_var_arg = true,
        value_parser = clap::value_parser!(OsString)
    )]
    arguments: Vec<OsString>,
}

/// The value of `r`, or else the end of the run with its error, after
/// `prefix` (the compiler's errors carry their own location, so they have
/// none; the others begin with "awk: ").
fn exit_if_error<T, U: Display>(r: Result<T, U>, prefix: &str) -> T {
    match r {
        Ok(v) => v,
        Err(err) => {
            // A failed write to standard output ends the run like a runtime
            // error, but it is the output that failed, not the program.
            match interpreter::stdout_write_error() {
                Some(reason) => eprintln!("awk: {}: {reason}", gettext("write error")),
                None => eprintln!("{prefix}{err}"),
            }
            std::process::exit(1);
        }
    }
}

fn decode_os(s: OsString) -> String {
    charset::decode(s.into_vec())
}

fn main() {
    plib::diag::init_locale("awk");
    charset::init();

    let matches = plib::optarg::get_matches_from(Args::command(), plib::optarg::args_os::<Args>());

    // Collect -F and -v in the order given on the command line so that
    // `-F: -v FS=,` and `-v FS=, -F:` honor left-to-right precedence, and
    // repeated `-F` options let the last one win.
    let mut indexed_assignments: Vec<(usize, CliAssignment)> = Vec::new();
    if let (Some(indices), Some(values)) = (
        matches.indices_of("separator_strings"),
        matches.get_many::<OsString>("separator_strings"),
    ) {
        for (idx, val) in indices.zip(values) {
            indexed_assignments.push((idx, CliAssignment::FieldSeparator(decode_os(val.clone()))));
        }
    }
    if let (Some(indices), Some(values)) = (
        matches.indices_of("assignments"),
        matches.get_many::<OsString>("assignments"),
    ) {
        for (idx, val) in indices.zip(values) {
            indexed_assignments.push((idx, CliAssignment::Assignment(decode_os(val.clone()))));
        }
    }
    indexed_assignments.sort_by_key(|(idx, _)| *idx);
    let cli_assignments: Vec<CliAssignment> =
        indexed_assignments.into_iter().map(|(_, a)| a).collect();

    let program_files: Vec<OsString> = matches
        .get_many::<OsString>("program_files")
        .map(|vals| vals.cloned().collect())
        .unwrap_or_default();
    let arguments: Vec<String> = matches
        .get_many::<OsString>("arguments")
        .map(|vals| vals.cloned().map(decode_os).collect())
        .unwrap_or_default();

    let return_status = if !program_files.is_empty() {
        let mut sources = Vec::new();
        for source_file in &program_files {
            let mut contents = Vec::new();
            let reason = |e: std::io::Error| plib::diag::io_error_text(&e);
            let display_name = decode_os(source_file.clone());
            let read = if source_file == "-" {
                // POSIX: a progfile of '-' denotes the standard input.
                std::io::stdin()
                    .read_to_end(&mut contents)
                    .map_err(|e| gettext!("cannot read standard input: {}", reason(e)))
            } else {
                std::fs::File::open(source_file)
                    .map_err(|e| gettext!("cannot open file '{}': {}", display_name, reason(e)))
                    .and_then(|mut file| {
                        file.read_to_end(&mut contents).map_err(|e| {
                            gettext!("cannot read file '{}': {}", display_name, reason(e))
                        })
                    })
            };
            exit_if_error(read, "awk: ");
            sources.push(SourceFile {
                contents: charset::decode(contents),
                filename: display_name,
            });
        }
        let program = exit_if_error(compile_program(&sources), "");
        exit_if_error(interpret(program, &arguments, &cli_assignments), "awk: ")
    } else if !arguments.is_empty() {
        let program = exit_if_error(
            compile_program(&[SourceFile::stdin(arguments[0].clone())]),
            "",
        );
        exit_if_error(
            interpret(program, &arguments[1..], &cli_assignments),
            "awk: ",
        )
    } else {
        eprintln!("awk: {}", gettext("missing program argument"));
        1
    };
    // The output awk collected was written out at the end of the run; a
    // failure then is reported here, keeping the exit status.
    if let Err(error) = interpreter::flush_stdout() {
        eprintln!("awk: {error}");
        std::process::exit(return_status.max(1));
    }
    if let Some(reason) = interpreter::stdout_write_error() {
        eprintln!("awk: {}: {reason}", gettext("write error"));
        std::process::exit(return_status.max(1));
    }
    if !plib::diag::flush_stdout() {
        std::process::exit(return_status.max(1));
    }
    std::process::exit(return_status);
}
