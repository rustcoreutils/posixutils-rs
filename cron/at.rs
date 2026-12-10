//
// Copyright (c) 2024-2026 Hemi Labs, Inc.
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//

use chrono::Utc;
use clap::Parser;
use cron::spool::{
    at, check_user_access, get_job_dir, print_err_and_exit, read_commands_from_stdin,
};
use gettextrs::gettext;

use std::{
    collections::BTreeMap,
    fs::{self, File},
    io::{self, Read, Write},
    os::unix::fs::MetadataExt,
    path::{Path, PathBuf},
};

/// at - execute commands at a later time
#[derive(Parser, Debug)]
#[command(
    author,
    version,
    about = gettext("at - execute commands at a later time"),
    long_about = gettext("The 'at' command schedules commands to be executed later.\n\
                  Usage:\n\
                  at [-m] [-f file] [-q queuename] -t time_arg\n\
                  at [-m] [-f file] [-q queuename] timespec...\n\
                  at -r at_job_id...\n\
                  at -l -q queuename\n\
                  at -l [at_job_id...]"
))]
struct Args {
    /// Displays a list of all scheduled jobs
    #[arg(short = 'l', long = "list", help = gettext("Displays a list of all scheduled jobs"))]
    list: bool,

    /// Specifies the pathname of a file to be used as the source of the at-job, instead of standard input.
    #[arg(short = 'f', long = "file", allow_hyphen_values = true, value_name = "FILE", help = gettext("Specifies the pathname of a file to be used as the source of the at-job, instead of standard input."))]
    file: Option<PathBuf>,

    /// Send mail to the invoking user after the at-job has run.
    #[arg(short = 'm', long = "mail", help = gettext("Send mail to the invoking user after the at-job has run."))]
    mail: bool,

    /// Specify in which queue to schedule a job for submission.
    #[arg(short = 'q', long = "queue", allow_hyphen_values = true, value_name = "QUEUENAME", help = gettext("Specify in which queue to schedule a job for submission."))]
    queue: Option<char>,

    /// Remove the jobs with the specified at_job_id operands that were previously scheduled by the at utility.
    #[arg(short = 'r', long = "remove", help = gettext("Remove the jobs with the specified at_job_id operands that were previously scheduled by the at utility."))]
    remove: bool,

    /// Submit the job to be run at the time specified by the time option-argument.
    #[arg(short = 't', long = "time", allow_hyphen_values = true, value_name = "TIME_ARG", help = gettext("Submit the job to be run at the time specified by the time option-argument."))]
    time: Option<String>,

    /// timespec words (when submitting), or at_job_id operands with -l / -r.
    #[arg(value_name = "ARG", help = gettext("timespec words, or at_job_id operands with -l/-r"))]
    operands: Vec<String>,
}

/// Parse the operand list as numeric at_job_id values (used with -l / -r).
fn parse_job_ids(operands: &[String]) -> Result<Vec<u32>, String> {
    operands
        .iter()
        .map(|s| {
            s.parse::<u32>()
                .map_err(|e| format!("invalid at_job_id '{s}': {e}"))
        })
        .collect()
}

fn main() -> std::process::ExitCode {
    // Initialize the locale before clap parses, so the gettext-decorated help and
    // diagnostics are localized (audit #A12).
    plib::diag::init_locale("at");

    // Returning `Result` from `main` makes Rust's `Termination` impl print the
    // `Debug` of the boxed error -- `Error: TimespecPatternNotFound("...")`,
    // with Rust struct syntax, an internal variant name and no utility prefix.
    // Every failure has to read as one `at: <message>` line instead. The
    // counter is consulted too, because a diagnostic emitted mid-run (the `-l`
    // "no such job" path) must still decide the status.
    if let Err(e) = at_main() {
        plib::diag::error(&plib::diag::error_text(e.as_ref()));
    }
    if plib::diag::has_errors() {
        std::process::ExitCode::FAILURE
    } else {
        std::process::ExitCode::SUCCESS
    }
}

fn at_main() -> Result<(), Box<dyn std::error::Error>> {
    let args = plib::optarg::try_parse::<Args>().unwrap_or_else(|err| {
        // Help and version are written to standard output with status 0.
        if !err.use_stderr() {
            plib::optarg::exit(err);
        }
        eprintln!("{}", err);
        std::process::exit(1);
    });

    if let Some(queue) = args.queue {
        if !queue.is_ascii_lowercase() {
            return Err(gettext(
                "Invalid queue name. Queue must be a single lowercase ASCII letter.",
            )
            .into());
        }
    }

    if args.remove {
        if args.list
            || args.time.is_some()
            || args.file.is_some()
            || args.mail
            || args.queue.is_some()
        {
            return Err(
                gettext("Option '-r' cannot be used with '-l', '-t', '-m', '-q' or '-f'").into(),
            );
        }
        let ids = parse_job_ids(&args.operands)?;
        if ids.is_empty() {
            // POSIX: `at -r at_job_id...` requires at least one operand.
            return Err(gettext("at -r requires at least one at_job_id operand").into());
        }
        remove_jobs(&ids)?;
        return Ok(());
    }

    if args.list {
        if args.time.is_some() || args.file.is_some() || args.mail {
            return Err(gettext("Option '-l' cannot be used with '-t', '-m' or -f").into());
        }
        let ids = parse_job_ids(&args.operands)?;
        if args.queue.is_some() && !ids.is_empty() {
            return Err(
                gettext("at -l -q queuename cannot be used with at_job_id operands").into(),
            );
        }

        let list = list_jobs(get_job_dir()?, real_uid());
        // No early return on an empty spool: it used to fire *before* the
        // requested ids were looked up, so `at -l 99999` against an empty
        // spool said nothing at all and exited 0. An id that is not there is
        // reported whether the spool is empty or merely lacks it.
        if let Some(queue) = args.queue {
            for job in jobs_in_queue(queue, &list) {
                print_job(job);
            }
        } else if !ids.is_empty() {
            for id in ids {
                if let Some(job) = list.get(&id) {
                    print_job(job);
                } else {
                    plib::diag::error(&format!("no such job: {id}"));
                }
            }
        } else {
            for job in list.values() {
                print_job(job);
            }
        }
        return Ok(());
    }

    // Submission path: a -t time_arg, or a timespec built from the operands.
    let time = match (&args.time, args.operands.is_empty()) {
        (Some(_), false) => {
            return Err(gettext("a timespec and the -t option cannot be used together").into())
        }
        (None, true) => print_err_and_exit(1, gettext("you need a timespec or the -t option")),
        (Some(time_arg), true) => {
            // The `touch -t` form, read in the user's timezone.
            let seconds = plib::date_arg::parse_posix_t(time_arg)?;
            let when = chrono::DateTime::from_timestamp(seconds, 0)
                .ok_or_else(|| gettext("date out of range"))?;
            timespec::not_in_the_past(when, Utc::now())?
        }
        (None, false) => {
            // "All of the timespec operands are interpreted as if they were
            // separated by <space> characters and concatenated."
            timespec::parse(&args.operands.join(" "))?
                .to_date_time(Utc::now(), timespec::Zone::Local)?
        }
    };

    // Verify authorization before reading commands from stdin or `-f`.
    check_user_access()?;

    let cmd = match args.file {
        Some(path) => {
            let path = if path.is_absolute() {
                path
            } else {
                std::env::current_dir().ok().unwrap_or_default().join(path)
            };

            // Name the file, and render the errno through `io_error_text`:
            // `io::Error`'s own Display appends " (os error 2)", which no
            // other utility on the system says.
            let mut file = open_as_invoking_user(&path)
                .map_err(|e| format!("{}: {}", path.display(), plib::diag::io_error_text(&e)))?;

            let mut buf = Vec::new();
            file.read_to_end(&mut buf)
                .map_err(|e| format!("{}: {}", path.display(), plib::diag::io_error_text(&e)))?;

            buf
        }
        None => read_commands_from_stdin("at", &time)?,
    };

    let _ = at(args.queue, &time, cmd, args.mail).inspect_err(|err| print_err_and_exit(1, err));

    Ok(())
}

/// Open `path` for reading with the access of the user who ran `at`.
///
/// In an `at` installed set-uid or set-gid, opening `-f file` with the
/// effective ids would read any file the privileged owner may -- and the
/// contents would come back to the user, since the job runs as the user and
/// its output is mailed to them.  So the effective ids are set to the real
/// ones for the open, and restored before the job is written to the spool.
fn open_as_invoking_user(path: &Path) -> std::io::Result<File> {
    if plib::curuser::real_and_effective_ids_match() {
        return File::open(path);
    }
    // SAFETY: these calls take and return plain integers.  The group is
    // changed first and restored last, since dropping the user id first
    // could leave no permission to change the group.
    unsafe {
        let (euid, egid) = (libc::geteuid(), libc::getegid());
        if libc::setegid(libc::getgid()) != 0 {
            return Err(std::io::Error::last_os_error());
        }
        if libc::seteuid(libc::getuid()) != 0 {
            let err = std::io::Error::last_os_error();
            libc::setegid(egid);
            return Err(err);
        }
        let opened = File::open(path);
        if libc::seteuid(euid) != 0 || libc::setegid(egid) != 0 {
            return Err(std::io::Error::last_os_error());
        }
        opened
    }
}

/// A job in the spool, as `-l` and `-r` see it.
#[derive(Debug)]
struct JobInfo {
    id: u32,
    queue: char,
    file_name: String,
    /// The execution time, in the encoding of `LC_TIME`.
    formatted_time: Vec<u8>,
}

/// Write `job` as a line of the -l listing: POSIX "%s\t%s\n", at_job_id,
/// <date>. The date is in the encoding of `LC_TIME`, so the line is bytes.
fn print_job(job: &JobInfo) {
    let mut line = format!("{}\t", job.id).into_bytes();
    line.extend_from_slice(&job.formatted_time);
    line.push(b'\n');
    if let Err(e) = io::stdout().write_all(&line) {
        plib::diag::write_error(&e);
        std::process::exit(1);
    }
}

impl JobInfo {
    /// The job a spool file name describes, if it is one.
    fn from_file_name(file_name: &str) -> Option<Self> {
        let job = cron::spool::parse_at_job_name(file_name)?;
        let epoch_seconds = i64::try_from(job.exec_minute.checked_mul(60)?).ok()?;
        Some(JobInfo {
            id: job.job_id,
            queue: job.queue,
            file_name: file_name.to_string(),
            formatted_time: format_execution_time(epoch_seconds),
        })
    }
}

fn jobs_in_queue(queue_name: char, jobs: &BTreeMap<u32, JobInfo>) -> Vec<&JobInfo> {
    jobs.values()
        .filter(|job| job.queue == queue_name)
        .collect()
}

/// Remove the jobs `job_ids` name.
///
/// A job that cannot be removed is diagnosed and the rest are still tried:
/// "the utility shall issue a diagnostic message to standard error and
/// continue processing the next operand in sequence" (XCU 1.4, CONSEQUENCES
/// OF ERRORS).  The diagnostics decide the exit status.
fn remove_jobs(job_ids: &[u32]) -> Result<(), String> {
    let job_dir = get_job_dir()?;
    let dir = Path::new(&job_dir);
    let jobs = list_jobs(dir, real_uid());

    for &job_id in job_ids {
        if let Err(message) = remove_job(dir, &jobs, job_id) {
            plib::diag::error(&message);
        }
    }
    Ok(())
}

/// Remove the one job `job_id` from `jobs`, the jobs the user may see.
///
/// Those are the only jobs the user may remove, so another user's job is
/// "no such job" here, as it is to `-l`.
fn remove_job(dir: &Path, jobs: &BTreeMap<u32, JobInfo>, job_id: u32) -> Result<(), String> {
    let job = jobs
        .get(&job_id)
        .ok_or_else(|| format!("{}: {job_id}", gettext("no such job")))?;
    fs::remove_file(dir.join(&job.file_name))
        .map_err(|e| format!("{job_id}: {}", plib::diag::io_error_text(&e)))
}

/// Format the execution time in the user's timezone as `date +"%a %b %e %T %Y"`
/// e.g. `Thu Dec 12 10:44:00 2024`, in the encoding of `LC_TIME`.
fn format_execution_time(epoch_seconds: i64) -> Vec<u8> {
    plib::locale::strftime_bytes("%a %b %e %H:%M:%S %Y", epoch_seconds)
        .unwrap_or_else(|_| b"Invalid time".to_vec())
}

/// The invoking user's real uid: the identity `-l` and `-r` act for, even in
/// an `at` installed set-uid.
fn real_uid() -> u32 {
    // SAFETY: getuid() never fails.
    unsafe { libc::getuid() }
}

/// Whether the user `viewer` may list and remove a job owned by `owner`.
///
/// `-l` reports "all jobs scheduled for the invoking user"; a privileged
/// user sees every job, as historic implementations allow.
fn may_see(owner: u32, viewer: u32) -> bool {
    viewer == 0 || owner == viewer
}

/// The jobs in the spool directory `dir` that the user `viewer` may see.
fn list_jobs<P>(dir: P, viewer: u32) -> BTreeMap<u32, JobInfo>
where
    P: AsRef<Path>,
{
    let mut queues: BTreeMap<u32, JobInfo> = BTreeMap::new();

    if let Ok(entries) = fs::read_dir(dir) {
        for entry in entries.flatten() {
            // DirEntry::metadata does not follow a symbolic link.
            let (Ok(file_name), Ok(meta)) = (entry.file_name().into_string(), entry.metadata())
            else {
                continue;
            };
            if !may_see(meta.uid(), viewer) {
                continue;
            }
            if let Some(job) = JobInfo::from_file_name(&file_name) {
                queues.insert(job.id, job);
            }
        }
    }

    queues
}

/// The `timespec` operand: a parser for the grammar on the POSIX `at` page,
/// and the evaluation of the parsed form to an absolute instant.
///
/// The grammar's tokens may run together (`8 :15amjan24` is one of the
/// standard's own examples), so there is no separate lexer: the parser reads
/// the input left to right and, at each point, takes the longest token the
/// grammar allows there.  White space only separates tokens, and every
/// keyword is matched without regard to case.
mod timespec {
    use std::fmt;

    use chrono::{
        DateTime, Datelike, Days, Local, Month, NaiveDate, NaiveDateTime, NaiveTime, TimeZone, Utc,
        Weekday,
    };
    use chrono_tz::Tz;
    use gettextrs::gettext;

    /// A parsed timespec.
    #[derive(Debug, PartialEq)]
    pub enum Timespec {
        /// `now`, optionally followed by an increment -- or by a date and
        /// then an optional increment, which the grammar lacks but the
        /// standard's own EXAMPLES use (`at now tomorrow`).
        Now {
            date: Option<Date>,
            increment: Option<Increment>,
        },
        /// `time [date] [increment]`.
        At {
            time: Time,
            date: Option<Date>,
            increment: Option<Increment>,
        },
    }

    /// The `time` part: a wall-clock time, and the timezone it is in when the
    /// user named one.
    #[derive(Debug, PartialEq)]
    pub struct Time {
        pub clock: NaiveTime,
        pub zone: Option<Tz>,
    }

    /// The `date` part.
    #[derive(Debug, PartialEq)]
    pub enum Date {
        MonthDay {
            month: Month,
            day: u32,
            year: Option<i32>,
        },
        Weekday(Weekday),
        Today,
        Tomorrow,
    }

    /// `+ count period`, or `next period` (a count of one).
    #[derive(Debug, PartialEq, Clone, Copy)]
    pub struct Increment {
        pub count: u32,
        pub period: Period,
    }

    #[derive(Debug, PartialEq, Clone, Copy)]
    pub enum Period {
        Minute,
        Hour,
        Day,
        Week,
        Month,
        Year,
    }

    /// What went wrong, and the text that was left when it did.
    #[derive(Debug, PartialEq)]
    pub struct Error {
        kind: ErrorKind,
        rest: String,
    }

    #[derive(Debug, PartialEq, Clone, Copy)]
    pub enum ErrorKind {
        ExpectedTime,
        BadHour,
        BadMinute,
        BadDay,
        BadYear,
        BadIncrement,
        ExpectedPeriod,
        Trailing,
        OutOfRange,
        NoSuchDate,
        NonexistentTime,
        TooLate,
    }

    impl Error {
        /// An error about the timespec as a whole rather than some part of
        /// its text.
        fn bare(kind: ErrorKind) -> Self {
            Error {
                kind,
                rest: String::new(),
            }
        }

        #[cfg(test)]
        pub fn kind(&self) -> ErrorKind {
            self.kind
        }
    }

    impl fmt::Display for Error {
        fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
            let what = match self.kind {
                ErrorKind::ExpectedTime => gettext("not a time"),
                ErrorKind::BadHour => gettext("invalid hour"),
                ErrorKind::BadMinute => gettext("invalid minute"),
                ErrorKind::BadDay => gettext("invalid day of the month"),
                ErrorKind::BadYear => gettext("invalid year (four digits expected)"),
                ErrorKind::BadIncrement => gettext("invalid increment"),
                ErrorKind::ExpectedPeriod => gettext(
                    "not an increment period (minutes, hours, days, weeks, months or years)",
                ),
                ErrorKind::Trailing => gettext("unexpected text in timespec"),
                ErrorKind::OutOfRange => gettext("date out of range"),
                ErrorKind::NoSuchDate => gettext("no such date"),
                ErrorKind::NonexistentTime => {
                    gettext("no such local time (skipped by a daylight-saving change)")
                }
                ErrorKind::TooLate => gettext("too late: that time has already passed"),
            };
            if self.rest.is_empty() {
                write!(f, "{what}")
            } else {
                write!(f, "{what}: '{}'", self.rest)
            }
        }
    }

    impl std::error::Error for Error {}

    #[derive(Clone, Copy)]
    enum Lead {
        Now,
        Noon,
        Midnight,
    }

    #[derive(Clone, Copy)]
    enum Half {
        Am,
        Pm,
    }

    #[derive(Clone, Copy)]
    enum DateWord {
        Today,
        Tomorrow,
        Weekday(Weekday),
        Month(Month),
    }

    const LEAD_WORDS: &[(&str, Lead)] = &[
        ("now", Lead::Now),
        ("noon", Lead::Noon),
        ("midnight", Lead::Midnight),
    ];

    /// The `am_pm` values of the POSIX locale.
    const HALF_WORDS: &[(&str, Half)] = &[("am", Half::Am), ("pm", Half::Pm)];

    /// `today`, `tomorrow`, and the `day`, `abday`, `mon` and `abmon` values of
    /// the POSIX locale.
    const DATE_WORDS: &[(&str, DateWord)] = &[
        ("today", DateWord::Today),
        ("tomorrow", DateWord::Tomorrow),
        ("sunday", DateWord::Weekday(Weekday::Sun)),
        ("monday", DateWord::Weekday(Weekday::Mon)),
        ("tuesday", DateWord::Weekday(Weekday::Tue)),
        ("wednesday", DateWord::Weekday(Weekday::Wed)),
        ("thursday", DateWord::Weekday(Weekday::Thu)),
        ("friday", DateWord::Weekday(Weekday::Fri)),
        ("saturday", DateWord::Weekday(Weekday::Sat)),
        ("sun", DateWord::Weekday(Weekday::Sun)),
        ("mon", DateWord::Weekday(Weekday::Mon)),
        ("tue", DateWord::Weekday(Weekday::Tue)),
        ("wed", DateWord::Weekday(Weekday::Wed)),
        ("thu", DateWord::Weekday(Weekday::Thu)),
        ("fri", DateWord::Weekday(Weekday::Fri)),
        ("sat", DateWord::Weekday(Weekday::Sat)),
        ("january", DateWord::Month(Month::January)),
        ("february", DateWord::Month(Month::February)),
        ("march", DateWord::Month(Month::March)),
        ("april", DateWord::Month(Month::April)),
        ("may", DateWord::Month(Month::May)),
        ("june", DateWord::Month(Month::June)),
        ("july", DateWord::Month(Month::July)),
        ("august", DateWord::Month(Month::August)),
        ("september", DateWord::Month(Month::September)),
        ("october", DateWord::Month(Month::October)),
        ("november", DateWord::Month(Month::November)),
        ("december", DateWord::Month(Month::December)),
        ("jan", DateWord::Month(Month::January)),
        ("feb", DateWord::Month(Month::February)),
        ("mar", DateWord::Month(Month::March)),
        ("apr", DateWord::Month(Month::April)),
        ("jun", DateWord::Month(Month::June)),
        ("jul", DateWord::Month(Month::July)),
        ("aug", DateWord::Month(Month::August)),
        ("sep", DateWord::Month(Month::September)),
        ("oct", DateWord::Month(Month::October)),
        ("nov", DateWord::Month(Month::November)),
        ("dec", DateWord::Month(Month::December)),
    ];

    /// `inc_period`, singular and plural.
    const PERIOD_WORDS: &[(&str, Period)] = &[
        ("minute", Period::Minute),
        ("minutes", Period::Minute),
        ("hour", Period::Hour),
        ("hours", Period::Hour),
        ("day", Period::Day),
        ("days", Period::Day),
        ("week", Period::Week),
        ("weeks", Period::Week),
        ("month", Period::Month),
        ("months", Period::Month),
        ("year", Period::Year),
        ("years", Period::Year),
    ];

    /// Whether `s` begins with the ASCII word `prefix`, ignoring case.  A match
    /// covers only ASCII bytes, so slicing `s` after it stays on a character
    /// boundary.
    fn starts_with_ignore_case(s: &str, prefix: &str) -> bool {
        s.len() >= prefix.len()
            && s.as_bytes()[..prefix.len()].eq_ignore_ascii_case(prefix.as_bytes())
    }

    /// The value of a string of ASCII digits short enough not to overflow.
    fn digits_value(digits: &str) -> u32 {
        digits.bytes().fold(0, |n, b| n * 10 + u32::from(b - b'0'))
    }

    /// Parse a whole timespec.  The operands are joined with spaces first, as
    /// the standard says they are "interpreted as if they were separated by
    /// <space> characters and concatenated".
    pub fn parse(input: &str) -> Result<Timespec, Error> {
        let mut parser = Parser { input, pos: 0 };
        let spec = parser.timespec()?;
        if !parser.at_end() {
            return Err(parser.error(ErrorKind::Trailing));
        }
        Ok(spec)
    }

    struct Parser<'a> {
        input: &'a str,
        pos: usize,
    }

    impl<'a> Parser<'a> {
        fn rest(&self) -> &'a str {
            &self.input[self.pos..]
        }

        fn error(&self, kind: ErrorKind) -> Error {
            self.error_from(self.pos, kind)
        }

        fn error_from(&self, start: usize, kind: ErrorKind) -> Error {
            Error {
                kind,
                rest: self.input[start..].trim().to_string(),
            }
        }

        fn skip_space(&mut self) {
            let rest = self.rest();
            self.pos += rest.len() - rest.trim_start().len();
        }

        fn at_end(&mut self) -> bool {
            self.skip_space();
            self.pos == self.input.len()
        }

        /// Consume the longest of `words` the input starts with.
        fn keyword<T: Copy>(&mut self, words: &[(&str, T)]) -> Option<T> {
            self.skip_space();
            let rest = self.rest();
            let (word, value) = words
                .iter()
                .filter(|(word, _)| starts_with_ignore_case(rest, word))
                .max_by_key(|(word, _)| word.len())?;
            self.pos += word.len();
            Some(*value)
        }

        /// Consume the punctuation character `c`, if it is next.
        fn punct(&mut self, c: char) -> bool {
            self.skip_space();
            if self.rest().starts_with(c) {
                self.pos += c.len_utf8();
                true
            } else {
                false
            }
        }

        /// Consume the longest run of ASCII digits, if one is next.
        fn digits(&mut self) -> Option<&'a str> {
            self.skip_space();
            let rest = self.rest();
            let len = rest.bytes().take_while(u8::is_ascii_digit).count();
            if len == 0 {
                return None;
            }
            self.pos += len;
            Some(&rest[..len])
        }

        /// timespec : time | time date | time increment
        ///          | time date increment | nowspec
        ///
        /// nowspec  : "now" | "now" increment, and also "now" date and
        ///            "now" date increment
        fn timespec(&mut self) -> Result<Timespec, Error> {
            let time = match self.keyword(LEAD_WORDS) {
                Some(Lead::Now) => {
                    let date = self.date()?;
                    let increment = self.increment()?;
                    return Ok(Timespec::Now { date, increment });
                }
                Some(Lead::Noon) => Time {
                    clock: NaiveTime::MIN + chrono::TimeDelta::hours(12),
                    zone: None,
                },
                Some(Lead::Midnight) => Time {
                    clock: NaiveTime::MIN,
                    zone: None,
                },
                None => self.time()?,
            };
            let date = self.date()?;
            let increment = self.increment()?;
            Ok(Timespec::At {
                time,
                date,
                increment,
            })
        }

        /// A clock time: one or two digits of hour with an optional `:minute`,
        /// or four digits of hour and minute; then an optional `am`/`pm` and an
        /// optional timezone name.
        fn time(&mut self) -> Result<Time, Error> {
            self.skip_space();
            let start = self.pos;
            let Some(digits) = self.digits() else {
                return Err(self.error(ErrorKind::ExpectedTime));
            };
            let (hour, minute) = match digits.len() {
                1 | 2 => {
                    let minute = if self.punct(':') { self.minute()? } else { 0 };
                    (digits_value(digits), minute)
                }
                4 => {
                    let minute = digits_value(&digits[2..]);
                    if minute > 59 {
                        return Err(self.error_from(start, ErrorKind::BadMinute));
                    }
                    (digits_value(&digits[..2]), minute)
                }
                _ => return Err(self.error_from(start, ErrorKind::ExpectedTime)),
            };

            // A wallclock hour is 1 to 12, and 12 is the first hour of its
            // half of the day: 12am is midnight, 12pm is noon.
            let hour = match self.keyword(HALF_WORDS) {
                Some(half) => {
                    if !(1..=12).contains(&hour) {
                        return Err(self.error_from(start, ErrorKind::BadHour));
                    }
                    let base = match half {
                        Half::Am => 0,
                        Half::Pm => 12,
                    };
                    hour % 12 + base
                }
                None if hour > 23 => return Err(self.error_from(start, ErrorKind::BadHour)),
                None => hour,
            };

            let clock = NaiveTime::from_hms_opt(hour, minute, 0)
                .ok_or_else(|| self.error_from(start, ErrorKind::BadHour))?;
            Ok(Time {
                clock,
                zone: self.zone(),
            })
        }

        /// minute : one or two digits, 0 to 59.
        fn minute(&mut self) -> Result<u32, Error> {
            self.skip_space();
            let start = self.pos;
            match self.digits() {
                Some(d) if d.len() <= 2 && digits_value(d) <= 59 => Ok(digits_value(d)),
                _ => Err(self.error_from(start, ErrorKind::BadMinute)),
            }
        }

        /// The longest timezone name the input starts with, ignoring case.
        /// The names are those of the IANA database, which include `UTC`.
        ///
        /// A name that ends in a digit -- `GMT+0`, `Etc/GMT+1` -- may not be
        /// followed by another digit: in `17 gmt+05 minutes` the `+0` is the
        /// start of an increment, not part of the zone.
        fn zone(&mut self) -> Option<Tz> {
            self.skip_space();
            let rest = self.rest();
            let splits_a_number = |name: &str| {
                name.ends_with(|c: char| c.is_ascii_digit())
                    && rest
                        .as_bytes()
                        .get(name.len())
                        .is_some_and(u8::is_ascii_digit)
            };
            let zone = chrono_tz::TZ_VARIANTS
                .iter()
                .filter(|tz| {
                    starts_with_ignore_case(rest, tz.name()) && !splits_a_number(tz.name())
                })
                .max_by_key(|tz| tz.name().len())?;
            self.pos += zone.name().len();
            Some(*zone)
        }

        /// date : month_name day_number | month_name day_number "," year_number
        ///      | day_of_week | "today" | "tomorrow"
        fn date(&mut self) -> Result<Option<Date>, Error> {
            let date = match self.keyword(DATE_WORDS) {
                None => return Ok(None),
                Some(DateWord::Today) => Date::Today,
                Some(DateWord::Tomorrow) => Date::Tomorrow,
                Some(DateWord::Weekday(day)) => Date::Weekday(day),
                Some(DateWord::Month(month)) => {
                    let day = self.day()?;
                    let year = if self.punct(',') {
                        Some(self.year()?)
                    } else {
                        None
                    };
                    Date::MonthDay { month, day, year }
                }
            };
            Ok(Some(date))
        }

        /// day_number : one or two digits, 1 to 31.  Whether the day exists in
        /// its month is checked once the year is known.
        fn day(&mut self) -> Result<u32, Error> {
            self.skip_space();
            let start = self.pos;
            match self.digits() {
                Some(d) if d.len() <= 2 && (1..=31).contains(&digits_value(d)) => {
                    Ok(digits_value(d))
                }
                _ => Err(self.error_from(start, ErrorKind::BadDay)),
            }
        }

        /// year_number : four digits.
        fn year(&mut self) -> Result<i32, Error> {
            self.skip_space();
            let start = self.pos;
            match self.digits() {
                Some(d) if d.len() == 4 => Ok(digits_value(d) as i32),
                _ => Err(self.error_from(start, ErrorKind::BadYear)),
            }
        }

        /// increment : "+" inc_number inc_period | "next" inc_period
        fn increment(&mut self) -> Result<Option<Increment>, Error> {
            self.skip_space();
            let start = self.pos;
            let count = if self.punct('+') {
                match self.digits() {
                    Some(d) => d
                        .parse::<u32>()
                        .map_err(|_| self.error_from(start, ErrorKind::BadIncrement))?,
                    None => return Err(self.error_from(start, ErrorKind::BadIncrement)),
                }
            } else if self.keyword(&[("next", ())]).is_some() {
                1
            } else {
                return Ok(None);
            };
            let period = self
                .keyword(PERIOD_WORDS)
                .ok_or_else(|| self.error(ErrorKind::ExpectedPeriod))?;
            Ok(Some(Increment { count, period }))
        }
    }

    /// The timezone a timespec is evaluated in: the user's (TZ), or the one
    /// the timespec named.
    #[derive(Debug, Clone, Copy, PartialEq)]
    pub enum Zone {
        Local,
        Named(Tz),
    }

    impl Zone {
        /// The wall-clock reading of `instant` in this zone.
        fn wall_clock(self, instant: DateTime<Utc>) -> NaiveDateTime {
            match self {
                Zone::Local => instant.with_timezone(&Local).naive_local(),
                Zone::Named(tz) => instant.with_timezone(&tz).naive_local(),
            }
        }

        /// The instant a wall-clock reading in this zone names.  A reading
        /// that occurs twice, when clocks go back, is the earlier of the two;
        /// one that never occurs, when clocks go forward, is an error.
        fn resolve(self, naive: NaiveDateTime) -> Result<DateTime<Utc>, Error> {
            let instant = match self {
                Zone::Local => Local
                    .from_local_datetime(&naive)
                    .earliest()
                    .map(|dt| dt.with_timezone(&Utc)),
                Zone::Named(tz) => tz
                    .from_local_datetime(&naive)
                    .earliest()
                    .map(|dt| dt.with_timezone(&Utc)),
            };
            instant.ok_or_else(|| Error::bare(ErrorKind::NonexistentTime))
        }
    }

    /// `instant` with its seconds dropped.  Jobs are scheduled to the minute,
    /// so a time in the current minute is not in the past.
    fn start_of_minute(instant: DateTime<Utc>) -> DateTime<Utc> {
        let seconds = instant.timestamp().div_euclid(60) * 60;
        DateTime::from_timestamp(seconds, 0).unwrap_or(instant)
    }

    impl Timespec {
        /// The absolute instant the timespec names, given the current instant
        /// and the zone to use when the timespec names none.
        ///
        /// A time with no date is today if it is still to come, else tomorrow.
        /// A month and day with no year is this year, or next year if it has
        /// passed in an earlier month.  Any other time that has already passed
        /// is refused as too late.
        pub fn to_date_time(
            &self,
            now: DateTime<Utc>,
            default_zone: Zone,
        ) -> Result<DateTime<Utc>, Error> {
            let when = match self {
                Timespec::Now {
                    date: None,
                    increment,
                } => {
                    let wall = default_zone.wall_clock(now);
                    add_increment(Start::Instant(now, wall), default_zone, *increment)?
                }
                Timespec::Now {
                    date: Some(date),
                    increment,
                } => {
                    // The current time of day, on the day the date names.
                    let wall = default_zone.wall_clock(now);
                    let day = resolve_date(Some(date), wall.time(), wall)?;
                    let start = Start::Wall(NaiveDateTime::new(day, wall.time()));
                    add_increment(start, default_zone, *increment)?
                }
                Timespec::At {
                    time,
                    date,
                    increment,
                } => {
                    let zone = time.zone.map_or(default_zone, Zone::Named);
                    let now_wall = zone.wall_clock(start_of_minute(now));
                    let day = resolve_date(date.as_ref(), time.clock, now_wall)?;
                    let wall = NaiveDateTime::new(day, time.clock);
                    add_increment(Start::Wall(wall), zone, *increment)?
                }
            };
            not_in_the_past(when, now)
        }
    }

    /// `when`, unless it is before the current minute.
    pub fn not_in_the_past(
        when: DateTime<Utc>,
        now: DateTime<Utc>,
    ) -> Result<DateTime<Utc>, Error> {
        if when < start_of_minute(now) {
            Err(Error::bare(ErrorKind::TooLate))
        } else {
            Ok(when)
        }
    }

    fn out_of_range() -> Error {
        Error::bare(ErrorKind::OutOfRange)
    }

    /// Where an increment is counted from.
    #[derive(Clone, Copy)]
    enum Start {
        /// A known instant, and the wall clock in the job's zone at it.
        Instant(DateTime<Utc>, NaiveDateTime),
        /// A wall-clock time in the job's zone, not yet resolved.
        Wall(NaiveDateTime),
    }

    /// The instant `increment` names, counted from `start` in `zone`.
    ///
    /// Minutes and hours are lengths of time and are added to the instant.
    /// Days, weeks, months and years are calendar steps and are added to the
    /// wall clock, so `noon + 1 year` is noon, and `0900 + 1 day` is 09:00
    /// across a daylight-saving change.  A month step that lands past the
    /// end of a month stops at its last day.
    fn add_increment(
        start: Start,
        zone: Zone,
        increment: Option<Increment>,
    ) -> Result<DateTime<Utc>, Error> {
        let wall = match start {
            Start::Instant(_, wall) | Start::Wall(wall) => wall,
        };
        let instant = || match start {
            Start::Instant(instant, _) => Ok(instant),
            Start::Wall(wall) => zone.resolve(wall),
        };
        let Some(Increment { count, period }) = increment else {
            return instant();
        };
        let count = u64::from(count);
        let add_minutes = |minutes: Option<u64>| {
            let minutes =
                i64::try_from(minutes.ok_or_else(out_of_range)?).map_err(|_| out_of_range())?;
            let delta = chrono::TimeDelta::try_minutes(minutes).ok_or_else(out_of_range)?;
            instant()?
                .checked_add_signed(delta)
                .ok_or_else(out_of_range)
        };
        let add_days = |days: Option<u64>| {
            let days = Days::new(days.ok_or_else(out_of_range)?);
            zone.resolve(wall.checked_add_days(days).ok_or_else(out_of_range)?)
        };
        let add_months = |months: Option<u64>| {
            let months =
                u32::try_from(months.ok_or_else(out_of_range)?).map_err(|_| out_of_range())?;
            let wall = wall
                .checked_add_months(chrono::Months::new(months))
                .ok_or_else(out_of_range)?;
            zone.resolve(wall)
        };
        match period {
            Period::Minute => add_minutes(Some(count)),
            Period::Hour => add_minutes(count.checked_mul(60)),
            Period::Day => add_days(Some(count)),
            Period::Week => add_days(count.checked_mul(7)),
            Period::Month => add_months(Some(count)),
            Period::Year => add_months(count.checked_mul(12)),
        }
    }

    /// The calendar day `date` names, for a job at `clock`, when the wall
    /// clock in the job's zone reads `now`.
    fn resolve_date(
        date: Option<&Date>,
        clock: NaiveTime,
        now: NaiveDateTime,
    ) -> Result<NaiveDate, Error> {
        let today = now.date();
        let still_today = clock >= now.time();
        let after = |days: u64| {
            today
                .checked_add_days(Days::new(days))
                .ok_or_else(out_of_range)
        };
        match date {
            None if still_today => Ok(today),
            None | Some(Date::Tomorrow) => after(1),
            Some(Date::Today) => Ok(today),
            Some(Date::Weekday(day)) => {
                let ahead =
                    (7 + day.num_days_from_monday() - today.weekday().num_days_from_monday()) % 7;
                if ahead == 0 && !still_today {
                    after(7)
                } else {
                    after(u64::from(ahead))
                }
            }
            Some(Date::MonthDay {
                month,
                day,
                year: Some(year),
            }) => calendar_day(*year, *month, *day),
            Some(Date::MonthDay {
                month,
                day,
                year: None,
            }) => {
                // A month earlier in the year than this one has passed, so it
                // means next year -- decided before the day is looked up, so
                // `feb 29` after February of a common year is the leap day
                // of the next year.  The current month or a later one is
                // this year; a day of this month already gone is too late.
                let year = if month.number_from_month() < today.month() {
                    today.year() + 1
                } else {
                    today.year()
                };
                calendar_day(year, *month, *day)
            }
        }
    }

    fn calendar_day(year: i32, month: Month, day: u32) -> Result<NaiveDate, Error> {
        NaiveDate::from_ymd_opt(year, month.number_from_month(), day)
            .ok_or_else(|| Error::bare(ErrorKind::NoSuchDate))
    }

    #[cfg(test)]
    mod tests {
        use super::*;

        fn at(hour: u32, minute: u32) -> Time {
            Time {
                clock: NaiveTime::from_hms_opt(hour, minute, 0).unwrap(),
                zone: None,
            }
        }

        fn time_only(input: &str) -> Time {
            match parse(input) {
                Ok(Timespec::At {
                    time,
                    date: None,
                    increment: None,
                }) => time,
                other => panic!("{input:?}: expected a bare time, got {other:?}"),
            }
        }

        fn kind_of(input: &str) -> ErrorKind {
            parse(input)
                .expect_err(&format!("{input:?} must be rejected"))
                .kind()
        }

        #[test]
        fn hr24_clock_forms() {
            assert_eq!(time_only("1"), at(1, 0));
            assert_eq!(time_only("0"), at(0, 0));
            assert_eq!(time_only("23"), at(23, 0));
            assert_eq!(time_only("1453"), at(14, 53));
            assert_eq!(time_only("0000"), at(0, 0));
            assert_eq!(time_only("14:53"), at(14, 53));
            assert_eq!(time_only("8 :15"), at(8, 15));
            assert_eq!(time_only("8:5"), at(8, 5));
        }

        #[test]
        fn hr24_clock_ranges() {
            assert_eq!(kind_of("24"), ErrorKind::BadHour);
            assert_eq!(kind_of("2400"), ErrorKind::BadHour);
            assert_eq!(kind_of("2360"), ErrorKind::BadMinute);
            assert_eq!(kind_of("12:60"), ErrorKind::BadMinute);
            assert_eq!(kind_of("12:123"), ErrorKind::BadMinute);
            assert_eq!(kind_of("123"), ErrorKind::ExpectedTime);
            assert_eq!(kind_of("12345"), ErrorKind::ExpectedTime);
        }

        #[test]
        fn wallclock_twelve_is_the_first_hour_of_its_half() {
            assert_eq!(time_only("12am"), at(0, 0));
            assert_eq!(time_only("12pm"), at(12, 0));
            assert_eq!(time_only("12:30am"), at(0, 30));
            assert_eq!(time_only("1230pm"), at(12, 30));
            assert_eq!(time_only("1am"), at(1, 0));
            assert_eq!(time_only("11pm"), at(23, 0));
            assert_eq!(time_only("0815am"), at(8, 15));
            assert_eq!(time_only("5 PM"), at(17, 0));
        }

        #[test]
        fn wallclock_hour_is_one_to_twelve() {
            assert_eq!(kind_of("13am"), ErrorKind::BadHour);
            assert_eq!(kind_of("0am"), ErrorKind::BadHour);
            assert_eq!(kind_of("00:30pm"), ErrorKind::BadHour);
            assert_eq!(kind_of("2300pm"), ErrorKind::BadHour);
        }

        #[test]
        fn keywords_ignore_case() {
            assert_eq!(time_only("NOON"), at(12, 0));
            assert_eq!(time_only("Midnight"), at(0, 0));
            assert_eq!(
                parse("NOW"),
                Ok(Timespec::Now {
                    date: None,
                    increment: None
                })
            );
        }

        #[test]
        fn timezone_suffix() {
            let utc = Some(chrono_tz::UTC);
            assert_eq!(time_only("1453utc").zone, utc);
            assert_eq!(time_only("14:53 UTC").zone, utc);
            assert_eq!(time_only("5pmUtC").zone, utc);
            assert_eq!(
                time_only("9am America/New_York").zone,
                Some(chrono_tz::America::New_York)
            );
            assert_eq!(kind_of("14 Not/AZone"), ErrorKind::Trailing);
            assert_eq!(
                time_only("9am Etc/GMT+10").zone,
                Some(chrono_tz::Etc::GMTPlus10)
            );
        }

        /// A zone name ending in a digit does not take the first digit of a
        /// following increment.
        #[test]
        fn timezone_does_not_split_an_increment() {
            for (input, count) in [("1700gmt+05minutes", 5), ("17 GMT+01 hours", 1)] {
                match parse(input) {
                    Ok(Timespec::At {
                        time,
                        increment: Some(inc),
                        ..
                    }) => {
                        assert_eq!(time.zone, Some(chrono_tz::GMT), "{input}");
                        assert_eq!(inc.count, count, "{input}");
                    }
                    other => panic!("{input:?}: {other:?}"),
                }
            }
        }

        #[test]
        fn dates() {
            let date = |input: &str| match parse(input) {
                Ok(Timespec::At { date, .. }) => date,
                other => panic!("{input:?}: {other:?}"),
            };
            let month_day = |month, day, year| Some(Date::MonthDay { month, day, year });
            assert_eq!(date("noon jan 24"), month_day(Month::January, 24, None));
            assert_eq!(date("noon January 24"), month_day(Month::January, 24, None));
            assert_eq!(
                date("noon NOV4,2100"),
                month_day(Month::November, 4, Some(2100))
            );
            assert_eq!(
                date("noon nov 4 , 2100"),
                month_day(Month::November, 4, Some(2100))
            );
            assert_eq!(date("noon MAY 1"), month_day(Month::May, 1, None));
            assert_eq!(date("noon friday"), Some(Date::Weekday(Weekday::Fri)));
            assert_eq!(date("noon FRI"), Some(Date::Weekday(Weekday::Fri)));
            assert_eq!(date("noon Today"), Some(Date::Today));
            assert_eq!(date("noon tomorrow"), Some(Date::Tomorrow));
            assert_eq!(date("noon"), None);
        }

        #[test]
        fn bad_dates() {
            assert_eq!(kind_of("noon jan"), ErrorKind::BadDay);
            assert_eq!(kind_of("noon jan 0"), ErrorKind::BadDay);
            assert_eq!(kind_of("noon jan 32"), ErrorKind::BadDay);
            assert_eq!(kind_of("noon jan 1,21"), ErrorKind::BadYear);
            assert_eq!(kind_of("noon jan 1,"), ErrorKind::BadYear);
            assert_eq!(kind_of("noon thursdays"), ErrorKind::Trailing);
        }

        #[test]
        fn increments() {
            let inc = |input: &str| match parse(input) {
                Ok(Timespec::At { increment, .. }) | Ok(Timespec::Now { increment, .. }) => {
                    increment
                }
                other => panic!("{input:?}: {other:?}"),
            };
            let plus = |count, period| Some(Increment { count, period });
            assert_eq!(inc("now + 1 day"), plus(1, Period::Day));
            assert_eq!(inc("now+12DAYS"), plus(12, Period::Day));
            assert_eq!(inc("now next week"), plus(1, Period::Week));
            assert_eq!(inc("noon + 1 minute"), plus(1, Period::Minute));
            assert_eq!(inc("noon tomorrow + 2 hours"), plus(2, Period::Hour));
            assert_eq!(inc("noon next month"), plus(1, Period::Month));
            assert_eq!(inc("noon +1years"), plus(1, Period::Year));
        }

        #[test]
        fn bad_increments() {
            assert_eq!(kind_of("now + day"), ErrorKind::BadIncrement);
            assert_eq!(kind_of("now + 3 fortnights"), ErrorKind::ExpectedPeriod);
            assert_eq!(kind_of("now next"), ErrorKind::ExpectedPeriod);
            assert_eq!(kind_of("now + 99999999999 days"), ErrorKind::BadIncrement);
        }

        /// Every spelling in EXAMPLES item 5 of the POSIX `at` page, plus
        /// item 1's, parse to what they say.
        #[test]
        fn posix_examples() {
            let spec = |input: &str| parse(input).unwrap_or_else(|e| panic!("{input:?}: {e}"));

            let jan24 = Some(Date::MonthDay {
                month: Month::January,
                day: 24,
                year: None,
            });
            assert_eq!(
                spec("0815am Jan 24"),
                Timespec::At {
                    time: at(8, 15),
                    date: jan24,
                    increment: None
                }
            );
            let jan24 = Some(Date::MonthDay {
                month: Month::January,
                day: 24,
                year: None,
            });
            assert_eq!(
                spec("8 :15amjan24"),
                Timespec::At {
                    time: at(8, 15),
                    date: jan24,
                    increment: None
                }
            );
            assert_eq!(
                spec("now + 1day"),
                Timespec::Now {
                    date: None,
                    increment: Some(Increment {
                        count: 1,
                        period: Period::Day
                    })
                }
            );
            // EXAMPLES item 4.
            assert_eq!(
                spec("now tomorrow"),
                Timespec::Now {
                    date: Some(Date::Tomorrow),
                    increment: None
                }
            );
            assert_eq!(
                spec("5 pm FRIday"),
                Timespec::At {
                    time: at(17, 0),
                    date: Some(Date::Weekday(Weekday::Fri)),
                    increment: None
                }
            );
            assert_eq!(
                spec("17\n    utc+\n    30minutes"),
                Timespec::At {
                    time: Time {
                        clock: NaiveTime::from_hms_opt(17, 0, 0).unwrap(),
                        zone: Some(chrono_tz::UTC)
                    },
                    date: None,
                    increment: Some(Increment {
                        count: 30,
                        period: Period::Minute
                    })
                }
            );
            assert_eq!(
                spec("0730 tomorrow"),
                Timespec::At {
                    time: at(7, 30),
                    date: Some(Date::Tomorrow),
                    increment: None
                }
            );
            assert_eq!(spec("2pm + 1 week"), spec("2pm next week"));
        }

        /// The date and increment after a time are never dropped.
        #[test]
        fn nothing_after_the_time_is_ignored() {
            for input in [
                "5pm tomorrow",
                "5pm + 1 day",
                "12am JAN1,2100",
                "9 tomorrow",
            ] {
                match parse(input) {
                    Ok(Timespec::At {
                        date: None,
                        increment: None,
                        ..
                    }) => panic!("{input:?}: date and increment were dropped"),
                    Ok(_) => {}
                    Err(e) => panic!("{input:?}: {e}"),
                }
            }
        }

        /// Inputs that used to slice a string out of bounds or inside a
        /// character are diagnosed instead.
        #[test]
        fn malformed_input_is_an_error_not_a_panic() {
            for input in [
                "",
                "5x",
                "5:30x",
                "é",
                "noon€",
                "1453 tomorrow é",
                "+",
                ":",
                ",",
                "12:",
                "now +",
            ] {
                assert!(parse(input).is_err(), "{input:?} must be rejected");
            }
        }

        /// No timezone name begins with a word that can follow a time, or the
        /// longest-token rule would read the word as a zone.
        #[test]
        fn no_timezone_name_shadows_a_keyword() {
            let words = DATE_WORDS
                .iter()
                .map(|(w, _)| *w)
                .chain(PERIOD_WORDS.iter().map(|(w, _)| *w))
                .chain(["next"]);
            for word in words {
                for tz in chrono_tz::TZ_VARIANTS.iter() {
                    assert!(
                        !starts_with_ignore_case(word, tz.name()),
                        "timezone {} would shadow {word:?}",
                        tz.name()
                    );
                }
            }
        }

        /// Sunday, 6 December 2026, 05:25:39 UTC.
        const NOW: &str = "2026-12-06T05:25:39Z";

        /// Evaluate `input` at the instant `now` (RFC 3339), in `zone` when
        /// the timespec names none; the result is RFC 3339 in UTC.
        fn eval_in(now: &str, zone: Zone, input: &str) -> Result<String, ErrorKind> {
            let now = DateTime::parse_from_rfc3339(now).unwrap().to_utc();
            let spec = parse(input).unwrap_or_else(|e| panic!("{input:?}: {e}"));
            spec.to_date_time(now, zone)
                .map(|when| when.format("%Y-%m-%dT%H:%M:%S").to_string())
                .map_err(|e| e.kind())
        }

        fn eval_at(now: &str, input: &str) -> Result<String, ErrorKind> {
            eval_in(now, Zone::Named(chrono_tz::UTC), input)
        }

        fn eval(input: &str) -> Result<String, ErrorKind> {
            eval_at(NOW, input)
        }

        fn ok(when: &str) -> Result<String, ErrorKind> {
            Ok(when.to_string())
        }

        #[test]
        fn bare_time_is_today_if_still_to_come_else_tomorrow() {
            assert_eq!(eval("noon"), ok("2026-12-06T12:00:00"));
            assert_eq!(eval("0500"), ok("2026-12-07T05:00:00"));
            // The current minute has not passed: the job runs at once.
            assert_eq!(eval("0525"), ok("2026-12-06T05:25:00"));
            assert_eq!(eval("0524"), ok("2026-12-07T05:24:00"));
        }

        #[test]
        fn today_and_tomorrow() {
            assert_eq!(eval("noon today"), ok("2026-12-06T12:00:00"));
            assert_eq!(eval("0000 today"), Err(ErrorKind::TooLate));
            assert_eq!(eval("0000 tomorrow"), ok("2026-12-07T00:00:00"));
        }

        #[test]
        fn weekday_is_the_next_one() {
            // NOW is a Sunday.
            assert_eq!(eval("noon mon"), ok("2026-12-07T12:00:00"));
            assert_eq!(eval("noon tue"), ok("2026-12-08T12:00:00"));
            assert_eq!(eval("noon friday"), ok("2026-12-11T12:00:00"));
            assert_eq!(eval("noon sat"), ok("2026-12-12T12:00:00"));
            // Today's own weekday: today if the time is still to come, else a
            // week on.
            assert_eq!(eval("noon sun"), ok("2026-12-06T12:00:00"));
            assert_eq!(eval("0500 sun"), ok("2026-12-13T05:00:00"));
        }

        #[test]
        fn month_and_day_without_a_year() {
            assert_eq!(eval("noon dec 25"), ok("2026-12-25T12:00:00"));
            // Passed, in an earlier month: next year.
            assert_eq!(eval("noon jan 1"), ok("2027-01-01T12:00:00"));
            assert_eq!(eval("noon nov 30"), ok("2027-11-30T12:00:00"));
            // Passed, in the current month: too late, not a year from now.
            assert_eq!(eval("noon dec 1"), Err(ErrorKind::TooLate));
            assert_eq!(eval("0500 dec 6"), Err(ErrorKind::TooLate));
            assert_eq!(eval("0525 dec 6"), ok("2026-12-06T05:25:00"));
        }

        #[test]
        fn month_day_and_year() {
            assert_eq!(eval("noon jan 1, 2027"), ok("2027-01-01T12:00:00"));
            assert_eq!(eval("noon jan 1, 2020"), Err(ErrorKind::TooLate));
            assert_eq!(eval("noon feb 29, 2028"), ok("2028-02-29T12:00:00"));
            assert_eq!(eval("noon feb 29, 2027"), Err(ErrorKind::NoSuchDate));
            // Without a year, a passed February 29 is next year's, even when
            // this year has none.
            assert_eq!(
                eval_at("2027-03-10T00:00:00Z", "noon feb 29"),
                ok("2028-02-29T12:00:00")
            );
            assert_eq!(
                eval_at("2027-01-10T00:00:00Z", "noon feb 29"),
                Err(ErrorKind::NoSuchDate)
            );
            assert_eq!(eval("noon apr 31, 2100"), Err(ErrorKind::NoSuchDate));
        }

        #[test]
        fn increment_may_carry_a_past_date_into_the_future() {
            assert_eq!(eval("noon dec 1 + 1 week"), ok("2026-12-08T12:00:00"));
            assert_eq!(eval("noon dec 1 + 1 day"), Err(ErrorKind::TooLate));
        }

        #[test]
        fn now_is_the_current_instant() {
            assert_eq!(eval("now"), ok("2026-12-06T05:25:39"));
            assert_eq!(eval("now + 2 hours"), ok("2026-12-06T07:25:39"));
        }

        /// `now date`: the current time of day on the day the date names.
        #[test]
        fn now_with_a_date_keeps_the_time_of_day() {
            assert_eq!(eval("now tomorrow"), ok("2026-12-07T05:25:39"));
            assert_eq!(eval("now today"), ok("2026-12-06T05:25:39"));
            assert_eq!(eval("now tue"), ok("2026-12-08T05:25:39"));
            assert_eq!(eval("now sun"), ok("2026-12-06T05:25:39"));
            assert_eq!(eval("now tomorrow + 1 hour"), ok("2026-12-07T06:25:39"));
            assert_eq!(eval("now jan 2, 2027"), ok("2027-01-02T05:25:39"));
            assert_eq!(eval("now dec 1"), Err(ErrorKind::TooLate));
        }

        /// Dates are days in the job's timezone, not in UTC.
        #[test]
        fn dates_are_local_to_the_zone() {
            // 20:00 UTC on the 6th is 05:00 on the 7th in Tokyo.
            let tokyo = Zone::Named(chrono_tz::Asia::Tokyo);
            let now = "2026-12-06T20:00:00Z";
            assert_eq!(eval_in(now, tokyo, "noon today"), ok("2026-12-07T03:00:00"));
            assert_eq!(eval_in(now, tokyo, "noon"), ok("2026-12-07T03:00:00"));
            assert_eq!(eval_in(now, tokyo, "noon mon"), ok("2026-12-07T03:00:00"));
            assert_eq!(
                eval_in(now, tokyo, "noon tomorrow"),
                ok("2026-12-08T03:00:00")
            );
            // A zone named in the timespec overrides the default.
            assert_eq!(
                eval_in(now, tokyo, "1200 utc today"),
                Err(ErrorKind::TooLate)
            );
        }

        #[test]
        fn daylight_saving_changes() {
            let ny = Zone::Named(chrono_tz::America::New_York);
            // Clocks go forward at 02:00 on 14 March 2027: 02:30 never occurs.
            assert_eq!(
                eval_in(NOW, ny, "0230 mar 14, 2027"),
                Err(ErrorKind::NonexistentTime)
            );
            // Clocks go back at 02:00 on 7 November 2027: 01:30 occurs twice,
            // and the first (EDT, UTC-4) is taken.
            assert_eq!(
                eval_in(NOW, ny, "0130 nov 7, 2027"),
                ok("2027-11-07T05:30:00")
            );
        }

        #[test]
        fn calendar_increments_keep_the_time_of_day() {
            assert_eq!(
                eval("noon jan 1, 2100 + 1 month"),
                ok("2100-02-01T12:00:00")
            );
            assert_eq!(eval("noon jan 1, 2100 + 1 year"), ok("2101-01-01T12:00:00"));
            assert_eq!(
                eval("noon jan 1, 2100 + 2 weeks"),
                ok("2100-01-15T12:00:00")
            );
            assert_eq!(eval("noon jan 1, 2100 next day"), ok("2100-01-02T12:00:00"));
            assert_eq!(eval("now + 1 month"), ok("2027-01-06T05:25:39"));
            assert_eq!(eval("now next year"), ok("2027-12-06T05:25:39"));
            // A month step past the end of a month stops at its last day.
            assert_eq!(
                eval("noon jan 31, 2027 + 1 month"),
                ok("2027-02-28T12:00:00")
            );
        }

        #[test]
        fn length_increments_add_time() {
            assert_eq!(
                eval("noon jan 1, 2100 + 90 minutes"),
                ok("2100-01-01T13:30:00")
            );
            assert_eq!(
                eval("noon jan 1, 2100 + 36 hours"),
                ok("2100-01-03T00:00:00")
            );
        }

        #[test]
        fn increments_across_a_daylight_saving_change() {
            let ny = Zone::Named(chrono_tz::America::New_York);
            // 09:00 EST on the 13th; 09:00 EDT on the 14th; 24 hours later
            // is 10:00 EDT.
            assert_eq!(
                eval_in(NOW, ny, "0900 mar 13, 2027 + 1 day"),
                ok("2027-03-14T13:00:00")
            );
            assert_eq!(
                eval_in(NOW, ny, "0900 mar 13, 2027 + 24 hours"),
                ok("2027-03-14T14:00:00")
            );
            // A calendar step out of the skipped hour lands on a real time;
            // a length of time cannot start from it.
            assert_eq!(
                eval_in(NOW, ny, "0230 mar 14, 2027 + 1 day"),
                ok("2027-03-15T06:30:00")
            );
            assert_eq!(
                eval_in(NOW, ny, "0230 mar 14, 2027 + 30 minutes"),
                Err(ErrorKind::NonexistentTime)
            );
        }

        #[test]
        fn huge_increments_are_out_of_range() {
            for input in [
                "now + 4294967295 years",
                "now + 4294967295 weeks",
                "now + 4294967295 hours",
            ] {
                assert_eq!(eval(input), Err(ErrorKind::OutOfRange), "{input}");
            }
        }

        #[test]
        fn explicit_date_evaluates_in_the_named_zone() {
            assert_eq!(eval("1800utc NOV4,3000"), ok("3000-11-04T18:00:00"));
            assert_eq!(
                eval("5:53am utc nov 4, 3000 + 1 day"),
                ok("3000-11-05T05:53:00")
            );
        }
    }
}

#[cfg(test)]
mod tests {
    use super::may_see;

    #[test]
    fn a_user_sees_only_their_own_jobs() {
        assert!(may_see(1000, 1000));
        assert!(!may_see(1001, 1000));
        assert!(!may_see(0, 1000));
    }

    #[test]
    fn a_privileged_user_sees_every_job() {
        assert!(may_see(1000, 0));
        assert!(may_see(0, 0));
    }
}
