//
// Copyright (c) 2024-2026 Jeff Garzik
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//

use std::io::{self, Write};
use std::os::unix::fs::MetadataExt;
use std::path::PathBuf;

use clap::Parser;
use gettextrs::gettext;
use plib::utmpx::Utmpx;
use plib::{curuser, platform, utmpx};

/// who - display who is on the system
#[derive(Parser)]
#[command(version, about = gettext("who - display who is on the system"))]
struct Args {
    #[arg(short, long, help = gettext("Process all utmpx entries"))]
    all: bool,

    #[arg(short, long, help = gettext("Print the time and date of the last reboot"))]
    boot: bool,

    #[arg(short, long, help = gettext("List all processes that have expired and not been respawned"))]
    dead: bool,

    #[arg(short = 'H', long, help = gettext("Print column headings above the regular output"))]
    heading: bool,

    #[arg(short, long, help = gettext("List only those lines on which the system is waiting for someone to login"))]
    login: bool,

    #[arg(short = 'm', long, help = gettext("Output only information about the current terminal"))]
    current_terminal: bool,

    #[arg(short, long, help = gettext("List any other process that is currently active and has been previously spawned by init"))]
    process: bool,

    #[arg(short = 'q', long, help = gettext("List only the names and the number of users currently logged on"))]
    summary: bool,

    #[arg(short, long, help = gettext("Print the current run-level of the init process"))]
    runlevel: bool,

    // Short format is the default; -s is accepted explicitly and is mutually
    // exclusive with -T. No default_value_t (an always-true unread default
    // conflicting with the group was fragile — #W7); the output dispatch keys
    // off `terminals`.
    #[arg(short, long = "short", group = "output", help = gettext("List only the name, line, and time fields (default)"))]
    short_format: bool,

    #[arg(short = 't', long = "time", help = gettext("Indicate the last change to the system clock"))]
    last_change: bool,

    #[arg(short = 'T', long, group = "output", help = gettext("Show the state of each terminal"))]
    terminals: bool,

    // Internal selection flag for USER_PROCESS entries (the default view). Not
    // a POSIX option; hidden from --help so it doesn't pollute the public CLI
    // surface (#W5).
    #[arg(long, hide = true, help = gettext("Normal selection of information"))]
    userproc: bool,

    #[arg(short = 'u', long = "users", help = gettext("Write \"idle time\" for each displayed user"))]
    idle_time: bool,

    #[arg(help = gettext("Gather information from FILE, instead of default utmp file"))]
    file: Option<PathBuf>,
}

// Convert timestamp into the POSIX who time format. Uses libc strftime via
// plib so LC_TIME (month names) and TZ are honored (#W4); the result is in the
// encoding of LC_TIME, not necessarily UTF-8.
fn fmt_timestamp(ts: libc::time_t) -> Vec<u8> {
    // No-op where time_t is i64 (Linux/macOS), a widening on 32-bit time_t
    // targets; mirrors plib::locale::strftime_bytes's own handling.
    #[allow(clippy::useless_conversion)]
    let secs = i64::from(ts);
    plib::locale::strftime_bytes("%b %e %H:%M", secs).unwrap_or_default()
}

// Get terminal state for -T option: + (write allowed), - (write denied), ? (unknown)
fn get_terminal_state(line: &str) -> char {
    if line == "system boot" {
        return ' ';
    }
    let path = format!("/dev/{}", line);
    match std::fs::metadata(&path) {
        Ok(meta) => {
            let mode = meta.mode();
            // Check group write permission (o+w would be 0o002, g+w is 0o020)
            if mode & 0o020 != 0 {
                '+'
            } else {
                '-'
            }
        }
        Err(_) => '?',
    }
}

// Get idle time for -u option
fn get_idle_time(line: &str) -> String {
    if line == "system boot" {
        return "   .".to_string();
    }
    let path = format!("/dev/{}", line);
    match std::fs::metadata(&path) {
        Ok(meta) => {
            let atime = meta.atime();
            let now = std::time::SystemTime::now()
                .duration_since(std::time::UNIX_EPOCH)
                .unwrap()
                .as_secs() as i64;
            // Clamp negative values (clock skew / atime in the future) to 0.
            let idle_secs = (now - atime).max(0);
            if idle_secs < 60 {
                "   .".to_string() // Active in last minute
            } else if idle_secs > 24 * 60 * 60 {
                " old".to_string()
            } else {
                let hours = idle_secs / 3600;
                let mins = (idle_secs % 3600) / 60;
                format!("{:02}:{:02}", hours, mins)
            }
        }
        Err(_) => "   ?".to_string(),
    }
}

// Clean up the id field - take only first 4 chars or until first non-alphanumeric
fn clean_id_field(id: &str) -> String {
    id.chars()
        .take_while(|c| c.is_alphanumeric() || *c == '~' || *c == '/')
        .take(4)
        .collect::<String>()
}

// Get the comment field to display for an entry
fn get_comment_field(entry: &Utmpx) -> String {
    let clean_id = clean_id_field(&entry.id);
    if !clean_id.is_empty() && entry.typ != platform::USER_PROCESS {
        format!("id={}", clean_id)
    } else if !entry.host.is_empty() && entry.typ == platform::USER_PROCESS {
        format!("({})", entry.host)
    } else {
        String::new()
    }
}

// The <name> field: POSIX requires the literal "LOGIN" for login-process
// entries (the lines on which the system waits for someone to log in) (#W2).
fn display_name(typ: libc::c_short, user: &str) -> &str {
    if typ == platform::LOGIN_PROCESS {
        "LOGIN"
    } else {
        user
    }
}

// The <exit> field: POSIX requires it for dead processes, carrying the
// termination and exit values of the expired process (#W1). None for other
// entry types or on platforms without ut_exit (macOS).
fn exit_field(typ: libc::c_short, exit_status: Option<(i16, i16)>) -> Option<String> {
    if typ == platform::DEAD_PROCESS {
        exit_status.map(|(term, exit)| format!("term={} exit={}", term, exit))
    } else {
        None
    }
}

fn print_fmt_short(args: &Args, entry: &Utmpx, line: &str) {
    let head = format!("{:<16} {:<12} ", display_name(entry.typ, &entry.user), line);
    print_line(args, entry, line, head);
}

fn print_fmt_term(args: &Args, entry: &Utmpx, line: &str) {
    let term_state = get_terminal_state(line);
    let head = format!(
        "{:<16} {} {:<12} ",
        display_name(entry.typ, &entry.user),
        term_state,
        line
    );
    print_line(args, entry, line, head);
}

// Write `head`, then the time, then the -u and <exit> fields. The time is in
// the encoding of LC_TIME, so the line is assembled as bytes.
fn print_line(args: &Args, entry: &Utmpx, line: &str, head: String) {
    let mut out = head.into_bytes();
    out.extend_from_slice(&fmt_timestamp(entry.timestamp));
    let mut tail = String::new();
    if args.idle_time {
        tail.push_str(&format!(" {} {:>5}", get_idle_time(line), entry.pid));
        let comment = get_comment_field(entry);
        if !comment.is_empty() {
            tail.push(' ');
            tail.push_str(&comment);
        }
    }
    if let Some(exit) = exit_field(entry.typ, entry.exit_status) {
        tail.push(' ');
        tail.push_str(&exit);
    }
    tail.push('\n');
    out.extend_from_slice(tail.as_bytes());
    if let Err(e) = io::stdout().write_all(&out) {
        plib::diag::write_error(&e);
        std::process::exit(1);
    }
}

fn current_terminal() -> Option<String> {
    curuser::tty().map(|s| {
        if let Some(st) = s.strip_prefix("/dev/") {
            st.to_owned()
        } else {
            s
        }
    })
}

fn print_entry(args: &Args, entry: &Utmpx) {
    // Skip if current_terminal option is set and this entry is not for the current terminal
    if args.current_terminal {
        match current_terminal() {
            Some(current_tty) => {
                if entry.line != current_tty {
                    return;
                }
            }
            None => {
                // No tty available, skip all entries for -m
                return;
            }
        }
    }

    let mut selected = false;
    if (args.boot && entry.typ == platform::BOOT_TIME)
        || (args.userproc && entry.typ == platform::USER_PROCESS)
        || (args.dead && entry.typ == platform::DEAD_PROCESS)
        || (args.login && entry.typ == platform::LOGIN_PROCESS)
        || (args.runlevel && entry.typ == platform::RUN_LVL)
        || (args.process && entry.typ == platform::INIT_PROCESS)
        || (args.last_change
            && (entry.typ == platform::OLD_TIME || entry.typ == platform::NEW_TIME))
    {
        selected = true;
    }

    if !selected {
        return;
    }

    let line = match entry.typ {
        platform::BOOT_TIME => "system boot",
        _ => entry.line.as_str(),
    };

    if args.terminals {
        print_fmt_term(args, entry, line);
    } else {
        print_fmt_short(args, entry, line);
    }
}

fn show_utmpx_entries(args: &Args) -> Result<(), Box<dyn std::error::Error>> {
    if args.heading {
        if args.idle_time && args.terminals {
            // -H -u -T format
            println!(
                "{:<16}  {:<12} {:<16} {:>5} {:>5} {}",
                gettext("NAME"),
                gettext("LINE"),
                gettext("TIME"),
                gettext("IDLE"),
                gettext("PID"),
                gettext("COMMENT")
            );
        } else if args.idle_time {
            // -H -u format
            println!(
                "{:<16} {:<12} {:<16} {:>5} {:>5} {}",
                gettext("NAME"),
                gettext("LINE"),
                gettext("TIME"),
                gettext("IDLE"),
                gettext("PID"),
                gettext("COMMENT")
            );
        } else if args.terminals {
            // -H -T format
            println!(
                "{:<16}  {:<12} {}",
                gettext("NAME"),
                gettext("LINE"),
                gettext("TIME")
            );
        } else {
            // -H format
            println!(
                "{:<16} {:<12} {}",
                gettext("NAME"),
                gettext("LINE"),
                gettext("TIME")
            );
        }
    }

    let entries = match &args.file {
        Some(path) => utmpx::load_from_file(path)?,
        None => utmpx::load(),
    };
    for entry in &entries {
        print_entry(args, entry);
    }
    Ok(())
}

fn show_utmpx_summary(file: Option<&PathBuf>) -> Result<(), Box<dyn std::error::Error>> {
    let entries = match file {
        Some(path) => utmpx::load_from_file(path)?,
        None => utmpx::load(),
    };
    let users: Vec<&str> = entries
        .iter()
        .filter(|e| !e.user.is_empty() && e.typ == platform::USER_PROCESS)
        .map(|e| e.user.as_str())
        .collect();

    // Print users horizontally, space-separated (POSIX format)
    println!("{}", users.join(" "));
    println!("# users={}", users.len());
    Ok(())
}

fn main() -> Result<(), Box<dyn std::error::Error>> {
    plib::diag::init_locale("who");

    // `args_os`: `args` panics on an argument that is not valid UTF-8, and
    // the FILE operand is a pathname.
    let args: Vec<std::ffi::OsString> = std::env::args_os().skip(1).collect();
    let am_i = args.len() == 2 && args[0] == "am" && (args[1] == "i" || args[1] == "I");

    // parse command line arguments; if "who am i", use special args
    let mut args = {
        if am_i {
            Args::parse_from(["who", "-m"])
        } else {
            plib::optarg::parse::<Args>()
        }
    };
    if args.all {
        args.userproc = true;
        args.boot = true;
        args.dead = true;
        args.login = true;
        args.process = true;
        args.runlevel = true;
        args.last_change = true;
        args.terminals = true;
        args.idle_time = true;
    } else if !args.boot && !args.dead && !args.login && !args.process && !args.runlevel {
        args.userproc = true;
    }

    if args.summary {
        show_utmpx_summary(args.file.as_ref())?;
    } else {
        show_utmpx_entries(&args)?;
    }

    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;

    // -l entries display the literal name "LOGIN" (#W2).
    #[test]
    fn login_process_name_is_login() {
        assert_eq!(display_name(platform::LOGIN_PROCESS, "whatever"), "LOGIN");
        assert_eq!(display_name(platform::USER_PROCESS, "alice"), "alice");
        assert_eq!(display_name(platform::DEAD_PROCESS, "bob"), "bob");
    }

    // -d dead processes carry an <exit> field; other types do not (#W1).
    #[test]
    fn dead_process_exit_field() {
        assert_eq!(
            exit_field(platform::DEAD_PROCESS, Some((9, 0))),
            Some("term=9 exit=0".to_string())
        );
        assert_eq!(exit_field(platform::DEAD_PROCESS, None), None);
        assert_eq!(exit_field(platform::USER_PROCESS, Some((0, 0))), None);
    }
}
