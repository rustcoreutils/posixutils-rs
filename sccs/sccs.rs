//
// Copyright (c) 2025-2026 Jeff Garzik
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//

//! sccs - front end for the SCCS subsystem

use std::env;
use std::ffi::{OsStr, OsString};
use std::fs;
use std::io::Write;
use std::os::unix::ffi::{OsStrExt, OsStringExt};
use std::path::{Path, PathBuf};
use std::process::{self, Command, ExitCode};

use gettextrs::gettext;
use plib::sccsfile::paths;
use posixutils_sccs::optscan::Letters;

fn usage() -> ! {
    eprintln!(
        "{}",
        gettext("usage: sccs [-r] [-d path] [-p path] command [options...] [operands...]")
    );
    process::exit(2);
}

/// What the front end asks of an argument word. A word is bytes: a file
/// name or a comment on its way to a utility need not be UTF-8, and the
/// front end, which only sorts words into options and files, has no business
/// refusing one.
trait Word {
    /// Whether the word begins with `prefix`.
    fn starts(&self, prefix: &str) -> bool;
    /// The word after `prefix`, if it begins with it.
    fn after(&self, prefix: &str) -> Option<&OsStr>;
}

impl Word for OsStr {
    fn starts(&self, prefix: &str) -> bool {
        self.as_bytes().starts_with(prefix.as_bytes())
    }

    fn after(&self, prefix: &str) -> Option<&OsStr> {
        self.as_bytes()
            .strip_prefix(prefix.as_bytes())
            .map(OsStr::from_bytes)
    }
}

/// `prefix` and then `rest`, as one word.
fn joined(prefix: &str, rest: &OsStr) -> OsString {
    OsString::from_vec([prefix.as_bytes(), rest.as_bytes()].concat())
}

/// Partition `args` into options destined for the delta phase and options
/// destined for the get phase of a delget/deledit, plus the shared file
/// operands.
///
/// Routing is decided by the option *letter* (the character immediately after
/// the leading '-'), per the SCCS spec partitions, rather than by substring
/// matching of the whole token.  An option letter may legitimately route to
/// both phases (e.g. -s).  File operands (tokens not starting with '-') and
/// any unrecognized options are appended to both phases so the underlying
/// utility can diagnose them.
fn split_delget_opts<'a>(
    args: &[&'a OsStr],
    delta_letters: &str,
    get_letters: &str,
) -> (Vec<&'a OsStr>, Vec<&'a OsStr>) {
    let mut delta_opts = Vec::new();
    let mut get_opts = Vec::new();

    // A detached option-argument follows its option into whichever phase the
    // option went to. Classifying it by its own leading character sent it to
    // *both* phases as a file operand, so `sccs delget -y c1 g` committed the
    // delta and then ran the get phase on a nonexistent SCCS/s.c1 -- the same
    // invented-operand failure split_options fixes for the plain subcommands.
    let mut it = args.iter().copied().peekable();
    while let Some(a) = it.next() {
        let Some(rest) = a.after("-") else {
            // File operand: needed by both phases.
            delta_opts.push(a);
            get_opts.push(a);
            continue;
        };
        let Some(&letter) = rest.as_bytes().first() else {
            // A bare "-" operand.
            delta_opts.push(a);
            get_opts.push(a);
            continue;
        };

        let to_delta = delta_letters.as_bytes().contains(&letter);
        let to_get = get_letters.as_bytes().contains(&letter);
        // Unknown option: let both phases see it (and diagnose).
        let (to_delta, to_get) = if to_delta || to_get {
            (to_delta, to_get)
        } else {
            (true, true)
        };

        if to_delta {
            delta_opts.push(a);
        }
        if to_get {
            get_opts.push(a);
        }

        // Does this option consume the next token? Ask the utility that will
        // receive it.
        let attached = rest.len() > 1;
        let takes_value = (to_delta && Letters::of("delta").takes_next_word(letter))
            || (to_get && Letters::of("get").takes_next_word(letter));
        if !attached && takes_value {
            if let Some(value) = it.next() {
                if to_delta {
                    delta_opts.push(value);
                }
                if to_get {
                    get_opts.push(value);
                }
            }
        }
    }

    (delta_opts, get_opts)
}

/// Resolve a sibling SCCS utility relative to the directory of the running
/// executable.  Falls back to the bare command name (resolved via $PATH) when
/// the sibling cannot be located next to us.
fn sibling(cmd: &str) -> PathBuf {
    if let Ok(exe) = env::current_exe() {
        if let Some(dir) = exe.parent() {
            let candidate = dir.join(cmd);
            if candidate.exists() {
                return candidate;
            }
        }
    }
    PathBuf::from(cmd)
}

/// Drop elevated privileges by resetting the effective user/group ids to the
/// real ones.  This is a no-op when sccs is not installed setuid/setgid, and
/// the correct behavior for `sccs -r` when it is.
fn drop_privileges() {
    unsafe {
        if libc::setgid(libc::getgid()) != 0 {
            eprintln!("sccs: setgid: {}", std::io::Error::last_os_error());
            process::exit(1);
        }
        if libc::setuid(libc::getuid()) != 0 {
            eprintln!("sccs: setuid: {}", std::io::Error::last_os_error());
            process::exit(1);
        }
    }
}

/// Convert a file operand to SCCS file path
fn to_sfile(file: &OsStr, root_dir: &Path, sccs_dir: &OsStr) -> PathBuf {
    to_sfile_opt(file, root_dir, sccs_dir, false)
}

/// As [`to_sfile`], but `force_sccs_dir` keeps the `SCCS/` component even when
/// that directory does not exist yet.
///
/// `sccs create` is the one caller that needs it: it is *creating* the project,
/// so the sibling fallback below would put `s.foo.c` in the working directory,
/// where `sccs clean` and `sccs unedit` -- which address the SCCS directory
/// directly -- would never find it again.
fn to_sfile_created(file: &OsStr, root_dir: &Path, sccs_dir: &OsStr) -> PathBuf {
    to_sfile_opt(file, root_dir, sccs_dir, true)
}

fn to_sfile_opt(file: &OsStr, root_dir: &Path, sccs_dir: &OsStr, force_sccs_dir: bool) -> PathBuf {
    let path = Path::new(file);

    // If already an s-file, use as-is (but prepend root_dir)
    if path.file_name().is_some_and(|name| name.starts("s.")) {
        return root_dir.join(path);
    }

    // Get directory and filename components
    let dir = path.parent().unwrap_or(Path::new(""));
    let name = path.file_name().unwrap_or_default();

    // Build: root_dir / dir / sccs_dir / s.name, or root_dir / dir / s.name
    // when there is no SCCS directory to hold it.
    //
    // The fallback is what plib::sccsfile::paths::sfile_from_gfile does, and
    // what the utilities themselves therefore accept. Always inserting the
    // SCCS component left the front end unable to address a flat directory
    // that `get s.f` handles perfectly well.
    let mut base = root_dir.to_path_buf();
    if !dir.as_os_str().is_empty() {
        base = base.join(dir);
    }
    let sname = joined("s.", name);
    let in_sccs_dir = base.join(sccs_dir);
    if force_sccs_dir || in_sccs_dir.is_dir() {
        in_sccs_dir.join(sname)
    } else {
        base.join(sname)
    }
}

/// Split argv into options (with their arguments) and file operands.
fn split_options<'a>(cmd: &str, args: &[&'a OsStr]) -> (Vec<&'a OsStr>, Vec<&'a OsStr>) {
    let mut opts = Vec::new();
    let mut files = Vec::new();
    let mut it = args.iter().copied();

    while let Some(arg) = it.next() {
        // "--" ends the options; everything after is an operand.
        if arg == "--" {
            files.extend(it);
            break;
        }
        if arg == "-" || !arg.starts("-") {
            files.push(arg);
            continue;
        }

        opts.push(arg);

        // Short options cluster, so scan for the first letter that takes an
        // argument. What is left of the token is that argument; if nothing
        // is, and the argument is not an optional one, it is the next token.
        // The utility's own table decides: the front end used to split argv
        // on a leading '-', which made the value of any separated option a
        // file operand (`sccs get -r 1.1 f` reached get as
        // `-r SCCS/s.f SCCS/s.1.1`), and inventing an operand is a worse
        // failure than diagnosing a missing argument.
        let letters = Letters::of(cmd);
        let group = &arg.as_bytes()[1..];
        let consumes = group
            .iter()
            .position(|&c| letters.ends_group(c))
            .is_some_and(|at| at + 1 == group.len() && letters.takes_next_word(group[at]));
        if consumes {
            if let Some(value) = it.next() {
                opts.push(value);
            }
        }
    }

    (opts, files)
}

/// The source file a `sccs create` operand names, relative to the -d root.
///
/// This is the file the user is handing to admin, not a g-file that get
/// produced, so it is the operand as given.
fn to_source_file(file: &OsStr, root_dir: &Path) -> PathBuf {
    root_dir.join(file)
}

/// The working file a retrieval of `sfile` produces.
///
/// `get` writes the g-file as a bare name in the current directory, and
/// `delta` and `unget` look for it there. The front end computed
/// `root_dir.join(file)` instead, so under -d it addressed a different file
/// than the utilities it drives -- the exact placement bug plib's
/// gfile_from_sfile was fixed for. Asking plib is what keeps them agreed.
fn to_gfile(sfile: &Path) -> PathBuf {
    paths::gfile_from_sfile(sfile).unwrap_or_else(|| PathBuf::from("."))
}

/// One editing record, mirroring a p-file entry:
/// (g-file, old-SID, new-SID, user, date, time).
struct EditInfo {
    gfile: OsString,
    old_sid: String,
    new_sid: String,
    user: plib::sccsfile::Login,
    date: String,
    time: String,
}

/// What the p-files of an SCCS directory say is being edited.
struct Editing {
    /// The edits recorded.
    edits: Vec<EditInfo>,
    /// The g-files whose p-file could not be read. Each may be being
    /// edited: nothing says it is not. They have been diagnosed.
    unreadable: Vec<OsString>,
}

/// Read the p-files of the SCCS directory. With `ignore_branches` (`-b`),
/// edits that will make a branch delta are left out: "to get a list of files
/// being edited that are not on branches: sccs info -b" (POSIX sccs).
fn get_editing_info(
    root_dir: &Path,
    sccs_dir: &OsStr,
    ignore_branches: bool,
    user_filter: Option<&[u8]>,
) -> Editing {
    let mut results = Vec::new();
    let mut unreadable = Vec::new();

    let sccs_path = root_dir.join(sccs_dir);
    if let Ok(entries) = fs::read_dir(&sccs_path) {
        for entry in entries.flatten() {
            let path = entry.path();
            if let Some(name) = path.file_name() {
                if let Some(gfile) = name.after("p.") {
                    // Parse with the shared p-file reader rather than by hand.
                    // The hand-rolled version required five whitespace fields
                    // where PfileEntry::parse requires four and defaults the
                    // time, so a line every other utility accepts was silently
                    // dropped here -- and it detected a branch by counting '.'
                    // characters instead of asking the SID.
                    //
                    // A p-file that cannot be read is reported, and its file
                    // counted as possibly being edited. Taken for "no
                    // edits", it had `sccs clean` remove the working file.
                    let entries = fs::read(&path).and_then(|c| {
                        plib::sccsfile::parse_pfile(&c).map_err(posixutils_sccs::invalid_input)
                    });
                    let entries = match entries {
                        Ok(entries) => entries,
                        Err(e) => {
                            eprintln!(
                                "sccs: {}: {}",
                                path.display(),
                                plib::diag::io_error_text(&e)
                            );
                            unreadable.push(gfile.to_owned());
                            continue;
                        }
                    };

                    for entry in entries {
                        if ignore_branches && !entry.new_sid.is_trunk() {
                            continue;
                        }
                        if let Some(u) = user_filter {
                            if entry.user.as_bytes() != u {
                                continue;
                            }
                        }

                        results.push(EditInfo {
                            gfile: gfile.to_owned(),
                            old_sid: entry.old_sid.to_string(),
                            new_sid: entry.new_sid.to_string(),
                            user: entry.user,
                            date: entry.datetime.date_string(),
                            time: entry.datetime.time_string(),
                        });
                    }
                }
            }
        }
    }

    Editing {
        edits: results,
        unreadable,
    }
}

fn main() -> ExitCode {
    plib::diag::init_locale("sccs");

    let args: Vec<OsString> = env::args_os().collect();

    if args.len() < 2 {
        usage();
    }

    let mut root_dir = PathBuf::from(".");
    let mut sccs_dir = OsString::from("SCCS");
    let mut use_real_uid = false;
    let mut arg_idx = 1;

    // Parse sccs-specific options
    while arg_idx < args.len() {
        let arg = args[arg_idx].as_os_str();
        if arg == "-r" {
            use_real_uid = true;
            arg_idx += 1;
        } else if arg == "-d" {
            arg_idx += 1;
            if arg_idx >= args.len() {
                usage();
            }
            root_dir = PathBuf::from(&args[arg_idx]);
            arg_idx += 1;
        } else if let Some(stripped) = arg.after("-d") {
            root_dir = PathBuf::from(stripped);
            arg_idx += 1;
        } else if arg == "-p" {
            arg_idx += 1;
            if arg_idx >= args.len() {
                usage();
            }
            sccs_dir = args[arg_idx].clone();
            arg_idx += 1;
        } else if let Some(stripped) = arg.after("-p") {
            sccs_dir = stripped.to_owned();
            arg_idx += 1;
        } else if arg.starts("-") {
            // Unknown option - might be for the subcommand
            break;
        } else {
            break;
        }
    }

    // Check PROJECTDIR if -d not specified and root_dir is still default.
    // The resolution lives in plib because `make` needs the same rule; this
    // copy also dropped the spec's final branch (PROJECTDIR, "Otherwise, the
    // value shall be used as a relative pathname"), so a value that was neither
    // absolute nor a user with src/source silently resolved to nothing.
    if root_dir == Path::new(".") {
        if let Some(dir) = plib::projectdir::from_env() {
            root_dir = dir;
        }
    }

    if arg_idx >= args.len() {
        usage();
    }

    // A command's name is text; one that is not is no command of ours, and
    // is reported as such below.
    let command_word = &args[arg_idx];
    let command = command_word.to_str().unwrap_or_default();
    arg_idx += 1;

    // Collect remaining args (options and operands for the command)
    let remaining_args: Vec<&OsStr> = args[arg_idx..].iter().map(OsString::as_os_str).collect();

    // Handle pseudo-utilities
    match command {
        "edit" => {
            // Equivalent to get -e
            run_sccs_command(
                "get",
                &["-e"],
                &remaining_args,
                &root_dir,
                &sccs_dir,
                use_real_uid,
            )
        }

        "unedit" => {
            // Equivalent to unget
            run_sccs_command(
                "unget",
                &[],
                &remaining_args,
                &root_dir,
                &sccs_dir,
                use_real_uid,
            )
        }

        "delget" => {
            // delta then get.  Per spec: -m -p -r -s -y -> delta;
            // -b -c -e -i -k -l -s -x -> get.
            let (delta_opts, get_opts) = split_delget_opts(&remaining_args, "mprsy", "bceiklsx");

            let code = run_sccs_command(
                "delta",
                &[],
                &delta_opts,
                &root_dir,
                &sccs_dir,
                use_real_uid,
            );
            if code != ExitCode::SUCCESS {
                return code;
            }
            run_sccs_command("get", &[], &get_opts, &root_dir, &sccs_dir, use_real_uid)
        }

        "deledit" => {
            // delta then get -e.  Same partition as delget, but the get phase
            // is forced into -e mode, so -e is not routed from the argv here.
            let (delta_opts, get_opts) = split_delget_opts(&remaining_args, "mprsy", "bciklsx");

            let code = run_sccs_command(
                "delta",
                &[],
                &delta_opts,
                &root_dir,
                &sccs_dir,
                use_real_uid,
            );
            if code != ExitCode::SUCCESS {
                return code;
            }
            run_sccs_command(
                "get",
                &["-e"],
                &get_opts,
                &root_dir,
                &sccs_dir,
                use_real_uid,
            )
        }

        "create" => {
            // admin -i then rename original
            let files: Vec<&OsStr> = remaining_args
                .iter()
                .filter(|a| !a.starts("-"))
                .copied()
                .collect();
            let opts: Vec<&OsStr> = remaining_args
                .iter()
                .filter(|a| a.starts("-"))
                .copied()
                .collect();

            for file in &files {
                let sfile = to_sfile_created(file, &root_dir, &sccs_dir);
                let gfile = to_source_file(file, &root_dir);

                // Ensure SCCS directory exists
                if let Some(parent) = sfile.parent() {
                    fs::create_dir_all(parent).ok();
                }

                // Run admin -i<gfile> <sfile>
                let mut cmd_args = opts.clone();
                let init_arg = joined("-i", gfile.as_os_str());
                cmd_args.push(&init_arg);

                if use_real_uid {
                    drop_privileges();
                }
                let status = Command::new(sibling("admin"))
                    .args(&cmd_args)
                    .arg(&sfile)
                    .status();

                match status {
                    Ok(s) if s.success() => {
                        // Rename original file to ,file
                        let backup = gfile
                            .parent()
                            .unwrap_or(Path::new("."))
                            .join(joined(",", gfile.file_name().unwrap_or_default()));
                        fs::rename(&gfile, backup).ok();
                    }
                    Ok(s) => {
                        return ExitCode::from(s.code().unwrap_or(1) as u8);
                    }
                    Err(e) => {
                        eprintln!("sccs: admin: {}", plib::diag::io_error_text(&e));
                        return ExitCode::FAILURE;
                    }
                }
            }
            ExitCode::SUCCESS
        }

        "fix" => {
            // Remove delta but leave copy with changes
            // Requires -r SID
            let sid_opt = remaining_args.iter().find_map(|a| a.after("-r"));

            let Some(sid) = sid_opt else {
                eprintln!("sccs: {}", gettext("fix requires -r SID"));
                return ExitCode::FAILURE;
            };

            let files: Vec<&OsStr> = remaining_args
                .iter()
                .filter(|a| !a.starts("-"))
                .copied()
                .collect();

            for file in &files {
                let sfile = to_sfile(file, &root_dir, &sccs_dir);

                if use_real_uid {
                    drop_privileges();
                }

                // Get the version being fixed
                let status = Command::new(sibling("get"))
                    .arg("-k")
                    .arg(joined("-r", sid))
                    .arg(&sfile)
                    .status();

                if let Ok(s) = status {
                    if !s.success() {
                        return ExitCode::from(s.code().unwrap_or(1) as u8);
                    }
                }

                // Remove the delta
                let status = Command::new(sibling("rmdel"))
                    .arg(joined("-r", sid))
                    .arg(&sfile)
                    .status();

                if let Ok(s) = status {
                    if !s.success() {
                        return ExitCode::from(s.code().unwrap_or(1) as u8);
                    }
                }
            }
            ExitCode::SUCCESS
        }

        "info" | "check" | "tell" => {
            // List files being edited
            let mut branch_only = false;
            let mut user_filter: Option<Vec<u8>> = None;

            for arg in &remaining_args {
                if *arg == "-b" {
                    branch_only = true;
                } else if let Some(stripped) = arg.after("-u") {
                    user_filter = Some(stripped.as_bytes().to_vec());
                } else if *arg == "-U" {
                    match plib::sccsfile::real_login_name() {
                        Ok(login) => user_filter = Some(login.to_vec()),
                        Err(e) => {
                            eprintln!("sccs: {e}");
                            return ExitCode::FAILURE;
                        }
                    }
                }
            }

            let editing =
                get_editing_info(&root_dir, &sccs_dir, branch_only, user_filter.as_deref());
            let info = &editing.edits;
            // A p-file that could not be read has been reported; the
            // listing is of the rest, and the status says it is not whole.
            let status = if editing.unreadable.is_empty() {
                ExitCode::SUCCESS
            } else {
                ExitCode::FAILURE
            };

            if command == "check" {
                if info.is_empty() {
                    status
                } else {
                    ExitCode::FAILURE
                }
            } else if command == "tell" {
                // File names are bytes, and go out as they are.
                let mut out = std::io::stdout().lock();
                for e in info {
                    let _ = out.write_all(&[e.gfile.as_bytes(), b"\n"].concat());
                }
                status
            } else {
                // info: report the full p-file detail
                // (old-SID new-SID user date time).
                if info.is_empty() {
                    println!("{}", gettext("Nothing being edited."));
                } else {
                    let mut out = std::io::stdout().lock();
                    for e in info {
                        let rest = format!(
                            ": {} {} {} ",
                            gettext("being edited:"),
                            e.old_sid,
                            e.new_sid
                        );
                        let when = format!(" {} {}\n", e.date, e.time);
                        let _ = out.write_all(
                            &[
                                e.gfile.as_bytes(),
                                rest.as_bytes(),
                                &e.user,
                                when.as_bytes(),
                            ]
                            .concat(),
                        );
                    }
                }
                status
            }
        }

        "clean" => {
            // Remove files that can be recreated from SCCS
            let branch_only = remaining_args.iter().any(|a| *a == "-b");
            let info = get_editing_info(&root_dir, &sccs_dir, branch_only, None);
            // A file whose p-file could not be read may be being edited,
            // and is kept.
            let editing: Vec<&OsStr> = info
                .edits
                .iter()
                .map(|e| e.gfile.as_os_str())
                .chain(info.unreadable.iter().map(OsString::as_os_str))
                .collect();

            // Find g-files in current directory
            if let Ok(entries) = fs::read_dir(&root_dir) {
                for entry in entries.flatten() {
                    let path = entry.path();
                    if path.is_file() {
                        if let Some(name) = path.file_name() {
                            // Check if corresponding s-file exists
                            let sfile = root_dir.join(&sccs_dir).join(joined("s.", name));
                            if sfile.exists() && !editing.contains(&name) {
                                fs::remove_file(&path).ok();
                            }
                        }
                    }
                }
            }
            if info.unreadable.is_empty() {
                ExitCode::SUCCESS
            } else {
                ExitCode::FAILURE
            }
        }

        "diffs" => {
            // Diff current vs SCCS version
            let files: Vec<&OsStr> = remaining_args
                .iter()
                .filter(|a| !a.starts("-"))
                .copied()
                .collect();

            let get_opts: Vec<&OsStr> = remaining_args
                .iter()
                .filter(|a| ["-r", "-c", "-i", "-x", "-t"].iter().any(|o| a.starts(o)))
                .copied()
                .collect();

            let mut diff_opts: Vec<&OsStr> = remaining_args
                .iter()
                .filter(|a| {
                    ["-l", "-s", "-e", "-f", "-h", "-b"]
                        .iter()
                        .any(|o| a.starts(o))
                })
                .copied()
                .collect();

            // Handle -C -> -c for diff
            if remaining_args.iter().any(|a| *a == "-C") {
                diff_opts.push(OsStr::new("-c"));
            }

            if use_real_uid {
                drop_privileges();
            }

            for file in files.iter() {
                let sfile = to_sfile(file, &root_dir, &sccs_dir);
                let gfile = to_gfile(&sfile);

                // The retrieved text goes to a temporary file created with
                // mkstemp. A name built from the pid was guessable, and the
                // plain create-and-truncate that followed would happily write
                // through a symlink an attacker had left in its place -- in a
                // binary that carries drop_privileges() precisely because it
                // may be installed setuid.
                let mut tmp = match plib::tmp::Builder::new().prefix("sccs_diff.").tempfile() {
                    Ok(t) => t,
                    Err(e) => {
                        eprintln!("sccs: {}", plib::diag::io_error_text(&e));
                        return ExitCode::FAILURE;
                    }
                };

                let mut get_cmd = Command::new(sibling("get"));
                get_cmd.args(&get_opts).arg("-p").arg("-s").arg(&sfile);

                if let Ok(o) = get_cmd.output() {
                    if tmp.as_file_mut().write_all(&o.stdout).is_err() {
                        continue;
                    }

                    // Run diff (a system tool, not an SCCS sibling).
                    Command::new("diff")
                        .args(&diff_opts)
                        .arg(tmp.path())
                        .arg(&gfile)
                        .status()
                        .ok();
                }
            }
            ExitCode::SUCCESS
        }

        "print" => {
            // Equivalent to prs (verbose info)
            run_sccs_command(
                "prs",
                &[],
                &remaining_args,
                &root_dir,
                &sccs_dir,
                use_real_uid,
            )
        }

        // Standard SCCS utilities
        "admin" | "delta" | "get" | "prs" | "rmdel" | "sact" | "unget" | "val" | "what" => {
            run_sccs_command(
                command,
                &[],
                &remaining_args,
                &root_dir,
                &sccs_dir,
                use_real_uid,
            )
        }

        _ => {
            eprintln!(
                "sccs: {} '{}'",
                gettext("unknown command"),
                command_word.display()
            );
            ExitCode::FAILURE
        }
    }
}

fn run_sccs_command(
    cmd: &str,
    extra_opts: &[&str],
    args: &[&OsStr],
    root_dir: &Path,
    sccs_dir: &OsStr,
    use_real_uid: bool,
) -> ExitCode {
    // Separate options (with their arguments) from file operands.
    let (opts, files) = split_options(cmd, args);

    // Convert file operands to s-file paths
    let sfiles: Vec<PathBuf> = files
        .iter()
        .map(|f| to_sfile(f, root_dir, sccs_dir))
        .collect();

    // When -r was requested, drop to the real uid/gid before spawning.
    if use_real_uid {
        drop_privileges();
    }

    let mut command = Command::new(sibling(cmd));
    command.args(extra_opts);
    command.args(&opts);
    for sfile in &sfiles {
        command.arg(sfile);
    }

    match command.status() {
        Ok(status) => {
            if status.success() {
                ExitCode::SUCCESS
            } else {
                ExitCode::from(status.code().unwrap_or(1) as u8)
            }
        }
        Err(e) => {
            eprintln!("sccs: {}: {}", cmd, plib::diag::io_error_text(&e));
            ExitCode::FAILURE
        }
    }
}
