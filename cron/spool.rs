//
// Copyright (c) 2024-2026 Hemi Labs, Inc.
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//

//! Shared at/batch spool machinery: job-directory discovery, job-id
//! sequencing, the at-job script representation, the allow/deny gate, and the
//! invoking-user lookup. Both the `at` and `batch` binaries build on this so
//! the two stay in lock-step (audit #B7).

use chrono::{DateTime, Utc};
use gettextrs::gettext;
use libc::getuid;

use std::{
    collections::HashSet,
    env, fs,
    io::{self, ErrorKind, Read, Seek, Write},
    os::unix::ffi::OsStrExt,
    os::unix::io::AsRawFd,
    path::{Path, PathBuf},
    process,
};

#[cfg(target_os = "linux")]
pub const SPOOL_DIRECTORIES: &[&str] = &[
    "/var/spool/cron/atjobs/",
    "/var/spool/at/",
    "/var/spool/atjobs/",
];

#[cfg(target_os = "macos")]
pub const MACOS_DIRECTORY: &str = "/var/at/jobs/";

#[cfg(target_os = "linux")]
pub const DEFAULT_DIRECTORY: &str = "/var/spool/atjobs/";

/// Returns the path to the jobs directory, adjusted for the operating system.
/// On Linux: checks the `AT_JOB_DIR` environment variable, then predefined directories.
/// On macOS: checks or creates the `/var/at/jobs` directory.
pub fn get_job_dir() -> Result<PathBuf, String> {
    // Check `AT_JOB_DIR` environment variable, under the same guard as the
    // allow/deny overrides: this one redirects where jobs are *written*, so an
    // `at` running with elevated privilege must ignore it entirely.
    if let Some(env_dir) = job_dir_override() {
        return Ok(env_dir);
    }
    #[cfg(target_os = "linux")]
    {
        // Check the predefined spool directories
        for dir in SPOOL_DIRECTORIES {
            let p = Path::new(dir);
            if p.exists() {
                return Ok(p.to_path_buf());
            }
        }

        // Create the default directory if none exist
        let default_path = Path::new(DEFAULT_DIRECTORY);
        if !default_path.exists() {
            if let Err(err) = fs::create_dir_all(default_path) {
                return Err(format!(
                    "Failed to create directory {}: {}",
                    DEFAULT_DIRECTORY,
                    plib::diag::io_error_text(&err)
                ));
            }
        }

        Ok(default_path.to_path_buf())
    }
    #[cfg(target_os = "macos")]
    {
        let macos_path = Path::new(MACOS_DIRECTORY);

        if !macos_path.exists() {
            if let Err(err) = fs::create_dir_all(macos_path) {
                return Err(format!(
                    "Failed to create directory {}: {}",
                    MACOS_DIRECTORY,
                    plib::diag::io_error_text(&err)
                ));
            }
        }

        Ok(macos_path.to_path_buf())
    }
}

/// Report `err` as `<util>: <message>` and exit.
///
/// Was a bare `eprintln!`, so the one diagnostic `at` and `batch` emit on a
/// failed submission carried no utility name at all.
pub fn print_err_and_exit(exit_code: i32, err: impl std::fmt::Display) -> ! {
    plib::diag::error(&err.to_string());
    process::exit(exit_code)
}

/// Resolve the invoking user and check `at.allow` / `at.deny` authorization.
pub fn check_user_access() -> Result<User, String> {
    let user = User::current().ok_or_else(|| gettext("Failed to get current user"))?;
    if !is_user_allowed(&user.name) {
        return Err(format!(
            "{}: {}",
            gettext("Access denied for user"),
            user.name
        ));
    }
    Ok(user)
}

/// Submit `cmd` to the at spool for execution at `execution_time` in `queue`.
pub fn at(
    queue: Option<char>,
    execution_time: &DateTime<Utc>,
    cmd: impl Into<Vec<u8>>,
    mail: bool,
) -> Result<(), Box<dyn std::error::Error>> {
    // Check access before anything touches the spool: a denied user must
    // not even advance the job-number sequence.
    let user = check_user_access()?;

    // Check that the time can be written into a spool name before a job
    // number is taken for it.
    if exec_minute(execution_time).is_none() {
        return Err(gettext("date out of range").into());
    }
    let jobno = next_job_id()?;
    let job_filename =
        job_file_name(jobno, queue, execution_time).ok_or_else(|| gettext("date out of range"))?;

    let job = Job::new(
        &user,
        std::env::current_dir()?,
        std::env::vars_os(),
        cmd,
        mail,
    )
    .into_script();

    let dir = get_job_dir()?;
    publish_job(&dir, &job_filename, &job).map_err(|e| {
        format!(
            "{}: {}",
            dir.join(&job_filename).display(),
            plib::diag::io_error_text(&e)
        )
    })?;

    // POSIX: the submission notice "job %s at %s\n" is written to standard error,
    // with the date as `date +"%a %b %e %T %Y"` adjusted to the user's timezone
    // and honoring LC_TIME, in that locale's encoding.
    let formatted_date =
        plib::locale::strftime_bytes("%a %b %e %H:%M:%S %Y", execution_time.timestamp())
            .unwrap_or_else(|_| {
                execution_time
                    .with_timezone(&chrono::Local)
                    .format("%a %b %e %H:%M:%S %Y")
                    .to_string()
                    .into_bytes()
            });
    let mut notice = format!("job {jobno} at ").into_bytes();
    notice.extend_from_slice(&formatted_date);
    notice.push(b'\n');
    // The job is queued whether or not the notice can be written.
    let _ = std::io::stderr().write_all(&notice);

    Ok(())
}

/// Put `script` into the spool directory `dir` as the job file `name`, all
/// or nothing.
///
/// crond runs any correctly named job file whose minute has come, so a job
/// must never be visible half-written, and a failed write must leave nothing
/// behind: "If neither the -l nor the -r option was specified, the job shall
/// not be scheduled" (CONSEQUENCES OF ERRORS).  The script is written to a
/// temporary whose name begins with '.', which is never a job name; it is
/// given to the submitting user, flushed to disk, and only then linked under
/// its job name.  `link` refuses to replace an existing file, so a clash
/// with a queued job is an error rather than an overwrite.
///
/// The temporary is created mode 0600, so the user's environment, which the
/// script carries, is never readable by anyone else.
fn publish_job(dir: &Path, name: &str, script: &[u8]) -> io::Result<()> {
    let mut temp = plib::tmp::Builder::new().prefix(".at").tempfile_in(dir)?;

    // Own the job to the submitting (real) user. crond takes an at-job's
    // run-as identity from the file's owner, so a set-uid-root `at` must not
    // leave root-owned jobs that would then be executed as root.
    // SAFETY: fchown on an open descriptor; getuid/getgid never fail.
    if unsafe { libc::fchown(temp.as_file().as_raw_fd(), getuid(), libc::getgid()) } != 0 {
        return Err(io::Error::last_os_error());
    }

    temp.write_all(script)?;
    temp.as_file().sync_all()?;

    let path = dir.join(name);
    publish_name(temp, &path)?;
    // Make the new name itself durable.  Not every filesystem can sync a
    // directory, and the job is already in place, so a failure here is not
    // worth failing the submission for.
    if let Ok(d) = fs::File::open(dir) {
        let _ = d.sync_all();
    }
    Ok(())
}

/// Give the finished temporary file `temp` its job name, `path`, never
/// replacing a file already there.
///
/// Where the system has an exclusive rename this is one step, so a job is
/// either not in the spool or complete in it, whenever `at` is stopped.
/// Elsewhere it is a hard link and an unlink of the temporary name: while
/// both names exist the file has two links and crond's trust check passes it
/// over, and an `at` killed in that window leaves it so.
fn publish_name(temp: plib::tmp::NamedTempFile, path: &Path) -> io::Result<()> {
    let c_path = |p: &Path| {
        std::ffi::CString::new(p.as_os_str().as_bytes())
            .map_err(|_| io::Error::from(io::ErrorKind::InvalidInput))
    };
    let (from, to) = (c_path(temp.path())?, c_path(path)?);
    if let Some(renamed) = plib::io::rename_exclusive_at(libc::AT_FDCWD, &from, libc::AT_FDCWD, &to)
    {
        renamed?;
        // The temporary name is gone; dropping `temp` must not remove the job.
        temp.keep();
        return Ok(());
    }
    fs::hard_link(temp.path(), path)?;
    if let Err(e) = temp.close() {
        let _ = fs::remove_file(path);
        return Err(e);
    }
    Ok(())
}

/// An at-job, to be written to the spool as a script.
///
/// The script is run by `sh`; `crond` feeds it to `/bin/sh` on standard
/// input.  The SHELL variable does not choose another interpreter: the
/// standard allows "use sh" for a SHELL that names some other shell, and the
/// script's own lines that restore the environment are `sh` syntax that
/// `csh` or `fish` could not run.  SHELL is still carried into the job's
/// environment with every other variable, and a job that wants another
/// interpreter runs it itself, as the standard's APPLICATION USAGE shows.
pub struct Job {
    user_uid: u32,
    user_gid: u32,
    user_name: String,
    env: std::env::VarsOs,
    call_place: PathBuf,
    /// The user's commands, as bytes: a shell script need not be UTF-8.
    cmd: Vec<u8>,
    mail: bool,
}

impl Job {
    pub fn new(
        User { uid, gid, name }: &User,
        call_place: PathBuf,
        env: std::env::VarsOs,
        cmd: impl Into<Vec<u8>>,
        mail: bool,
    ) -> Self {
        Self {
            user_uid: *uid,
            user_gid: *gid,
            user_name: name.to_owned(),
            env,
            call_place,
            cmd: cmd.into(),
            mail,
        }
    }

    /// The job script, as bytes: an environment value or the working
    /// directory need not be valid UTF-8.
    pub fn into_script(self) -> Vec<u8> {
        let Self {
            user_uid,
            user_gid,
            user_name,
            env,
            call_place,
            cmd,
            mail,
        } = self;

        let mut script = format!(
            "# atrun uid={user_uid} gid={user_gid}\n# mail {user_name} {}\numask {:03o}\n",
            if mail { 1 } else { 0 },
            current_umask(),
        )
        .into_bytes();

        // Environment values and the working directory are single-quoted so
        // spaces and shell metacharacters survive intact.  A name
        // the shell cannot assign is left out: written out, it would be a
        // command instead.
        for (key, value) in env {
            let key = key.as_bytes();
            if !is_shell_name(key) {
                continue;
            }
            script.extend_from_slice(key);
            script.push(b'=');
            script.extend_from_slice(&sh_single_quote(value.as_bytes()));
            script.extend_from_slice(b"; export ");
            script.extend_from_slice(key);
            script.push(b'\n');
        }

        script.extend_from_slice(b"cd ");
        script.extend_from_slice(&sh_single_quote(call_place.as_os_str().as_bytes()));
        script.extend_from_slice(
            b" || {\n\techo 'Execution directory inaccessible' >&2\n\texit 1 \n}\n",
        );
        script.extend_from_slice(&cmd);
        script
    }
}

/// Whether an at-job script asks for mail when the job has run: `at -m`,
/// and every `batch` job.
///
/// This reads the `# mail <user> <0|1>` header line [`Job::into_script`]
/// writes, and only its flag: the mail goes to the job file's owner, never
/// to a name the script carries.
///
/// Jobs queued by an earlier `at` begin with a `#!` line before the header;
/// it is skipped, so their request is still honored.
pub fn script_requests_mail(script: &[u8]) -> bool {
    let mut lines = script.split(|&b| b == b'\n').peekable();
    let _legacy_interpreter_line = lines.next_if(|line| line.starts_with(b"#!"));
    lines
        .take(2)
        .filter_map(|line| line.strip_prefix(b"# mail "))
        .any(|rest| rest.ends_with(b" 1"))
}

/// Whether `name` is a shell variable name: a letter or underscore, then
/// letters, digits and underscores (XBD 3.216).
fn is_shell_name(name: &[u8]) -> bool {
    match name.split_first() {
        Some((&first, rest)) if first == b'_' || first.is_ascii_alphabetic() => {
            rest.iter().all(|&c| c == b'_' || c.is_ascii_alphanumeric())
        }
        _ => false,
    }
}

/// Single-quote bytes for safe inclusion in a POSIX shell script.
fn sh_single_quote(s: &[u8]) -> Vec<u8> {
    let mut out = Vec::with_capacity(s.len() + 2);
    out.push(b'\'');
    for &c in s {
        if c == b'\'' {
            out.extend_from_slice(b"'\\''");
        } else {
            out.push(c);
        }
    }
    out.push(b'\'');
    out
}

/// Read the invoking process's file-creation mask without changing it. The
/// at-job retains this umask per spec (audit #A8).
fn current_umask() -> libc::mode_t {
    // SAFETY: umask() never fails; we set it to read the old value, then restore.
    unsafe {
        let m = libc::umask(0);
        libc::umask(m);
        m & 0o777
    }
}

/// Locate the at spool directory without creating it (used by the daemon, which
/// must not fabricate the spool). Mirrors [`get_job_dir`]'s search order.
pub fn at_spool_dir_readonly() -> Option<PathBuf> {
    if let Some(env_dir) = job_dir_override() {
        return Some(env_dir);
    }

    #[cfg(target_os = "linux")]
    {
        for dir in SPOOL_DIRECTORIES {
            let p = PathBuf::from(dir);
            if p.exists() {
                return Some(p);
            }
        }
        let p = PathBuf::from(DEFAULT_DIRECTORY);
        p.exists().then_some(p)
    }
    #[cfg(target_os = "macos")]
    {
        let p = PathBuf::from(MACOS_DIRECTORY);
        p.exists().then_some(p)
    }
}

/// A parsed at-spool job filename, the inverse of [`job_file_name`].
pub struct AtJobName {
    pub queue: char,
    pub job_id: u32,
    /// Scheduled execution time in epoch-minutes.
    pub exec_minute: u64,
}

/// Parse an at-spool filename (`<queue><jobid:05x><minutes:08x>`), rejecting the
/// `.SEQ` sequence file, temporary files, and anything malformed.
///
/// A spool is a directory others may be able to write to, so a name is
/// checked byte by byte before it is sliced: a multibyte character across a
/// field boundary used to panic `at -l` and crond.
pub fn parse_at_job_name(name: &str) -> Option<AtJobName> {
    let (&queue, digits) = name.as_bytes().split_first()?;
    if name.len() != 14 || !queue.is_ascii_alphabetic() || !digits.iter().all(u8::is_ascii_hexdigit)
    {
        return None;
    }
    let queue = char::from(queue);
    let job_id = u32::from_str_radix(&name[1..6], 16).ok()?;
    let exec_minute = u64::from_str_radix(&name[6..14], 16).ok()?;
    Some(AtJobName {
        queue,
        job_id,
        exec_minute,
    })
}

/// The minute `time` falls in, counted from the epoch: the last eight hex
/// digits of a spool file name.  `None` before the epoch or past the year
/// 10000, which eight hex digits of minutes cannot reach.
fn exec_minute(time: &DateTime<Utc>) -> Option<u32> {
    u32::try_from(time.timestamp().div_euclid(60)).ok()
}

/// The spool file name of job `next_job` in `queue`, to run at `time`.
///
/// `None` when `time` has no [`exec_minute`].
pub fn job_file_name(next_job: u32, queue: Option<char>, time: &DateTime<Utc>) -> Option<String> {
    let minute = exec_minute(time)?;
    let queue = queue.unwrap_or('a');
    Some(format!("{queue}{next_job:05x}{minute:08x}"))
}

#[derive(Debug)]
pub enum NextJobError {
    /// The sequence file and what went wrong with it. The path is carried
    /// because the caller is `main`, which has no idea which file this was.
    Io { path: String, err: std::io::Error },
    FromStr {
        path: String,
        err: std::num::ParseIntError,
    },
    /// Every job number is held by a job still in the spool.
    Exhausted { path: String },
}

impl std::fmt::Display for NextJobError {
    /// `write!`, not `writeln!`: a `Display` that ends the line makes every
    /// caller adding its own newline emit a blank one. `io_error_text` rather
    /// than `{err}`, because `io::Error`'s Display appends " (os error 13)",
    /// which no other utility on the system says.
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            NextJobError::Io { path, err } => {
                write!(f, "{path}: {}", plib::diag::io_error_text(err))
            }
            NextJobError::FromStr { path, err } => {
                write!(f, "{path}: {}: {err}", gettext("invalid job number"))
            }
            NextJobError::Exhausted { path } => {
                write!(f, "{path}: {}", gettext("every job number is in use"))
            }
        }
    }
}

impl std::error::Error for NextJobError {}

/// The largest job number: a spool file name has five hex digits for it.
const MAX_JOB_ID: u32 = 0xfffff;

/// The job number to hand out after `prev`: the next one, counting from 1 to
/// [`MAX_JOB_ID`] and then from 1 again, that no job in `taken` holds.
///
/// "The at_job_id shall be assigned by the system when the job is scheduled
/// such that it uniquely identifies a particular job" -- so a number still
/// held by a queued job is skipped, however long ago it was handed out.
fn next_free_job_id(prev: u32, taken: &HashSet<u32>) -> Option<u32> {
    let mut id = prev;
    for _ in 0..MAX_JOB_ID {
        id = id % MAX_JOB_ID + 1;
        if !taken.contains(&id) {
            return Some(id);
        }
    }
    None
}

/// The job numbers of the jobs in the spool directory `dir`.
fn job_ids_in(dir: &Path) -> io::Result<HashSet<u32>> {
    let mut ids = HashSet::new();
    for entry in fs::read_dir(dir)? {
        let name = entry?.file_name();
        if let Some(job) = name.to_str().and_then(parse_at_job_name) {
            ids.insert(job.job_id);
        }
    }
    Ok(ids)
}

pub fn next_job_id() -> Result<u32, Box<dyn std::error::Error>> {
    let dir = get_job_dir()?;
    // A path join, not string concatenation: an `AT_JOB_DIR` given without a
    // trailing slash used to put the sequence file beside the spool, as
    // `<dir>.SEQ`, rather than in it. Keep as PathBuf so non-UTF-8 spool paths
    // open verbatim.
    let seq_path = dir.join(".SEQ");
    let seq_display = seq_path.display().to_string();
    // Every failure below is about this one file, and the caller is `main`,
    // which cannot name it. Bind the constructor once rather than repeating
    // the path at eight sites.
    let io_err = |err| NextJobError::Io {
        path: seq_display.clone(),
        err,
    };

    let mut file = std::fs::OpenOptions::new()
        .read(true)
        .write(true)
        .create(true)
        .truncate(false)
        .open(&seq_path)
        .map_err(io_err)?;

    // Hold an exclusive lock across the read-modify-write so concurrent `at`
    // invocations cannot hand out the same job id. The lock is released when
    // `file` is dropped.
    // SAFETY: the fd is valid for the lifetime of `file`; flock with LOCK_EX is
    // a blocking exclusive lock and we check the return value.
    if unsafe { libc::flock(file.as_raw_fd(), libc::LOCK_EX) } != 0 {
        return Err(io_err(io::Error::last_os_error()).into());
    }

    let mut buf = String::new();
    file.read_to_string(&mut buf).map_err(io_err)?;

    let prev = match buf.trim() {
        "" => 0,
        s => u32::from_str_radix(s, 16).map_err(|err| NextJobError::FromStr {
            path: seq_display.clone(),
            err,
        })?,
    };

    let taken = job_ids_in(&dir).map_err(|err| NextJobError::Io {
        path: dir.display().to_string(),
        err,
    })?;
    let next_job_id = next_free_job_id(prev, &taken).ok_or_else(|| NextJobError::Exhausted {
        path: dir.display().to_string(),
    })?;

    file.rewind().map_err(io_err)?;
    file.set_len(0).map_err(io_err)?;
    file.write_all(format!("{next_job_id:05x}").as_bytes())
        .map_err(io_err)?;

    Ok(next_job_id)
}

fn read_user_file(file_path: &str) -> std::io::Result<HashSet<String>> {
    let content = std::fs::read_to_string(file_path)?;
    Ok(content
        .lines()
        .map(|line| line.trim().to_string())
        .collect())
}

/// The `AT_JOB_DIR` spool override, if it is set, exists, and may be honored.
///
/// Guarded exactly like the allow/deny overrides (see
/// [`crate::allow_deny_paths`]): honored only when the process carries no
/// elevated privilege. It was previously read with no check at all, which is
/// the wider hole of the two — the allow/deny pair only decides whether the
/// invoking user may submit, whereas this decides which directory a set-uid or
/// set-gid `at` writes jobs into.
fn job_dir_override() -> Option<PathBuf> {
    if !plib::curuser::real_and_effective_ids_match() {
        return None;
    }
    let dir = PathBuf::from(env::var_os("AT_JOB_DIR")?);
    dir.exists().then_some(dir)
}

/// Locations of the at.allow / at.deny files. The implementation-defined
/// location is `/etc`; see [`crate::allow_deny_paths`] for how the `AT_ALLOW` /
/// `AT_DENY` overrides are guarded.
fn allow_deny_paths() -> (String, String) {
    crate::allow_deny_paths("AT_ALLOW", "/etc/at.allow", "AT_DENY", "/etc/at.deny")
}

pub fn is_user_allowed(user: &str) -> bool {
    let (allow_file, deny_file) = allow_deny_paths();

    // If at.allow exists, only the users listed in it have access.
    match read_user_file(&allow_file) {
        Ok(allowed) => return allowed.contains(user),
        Err(e) if e.kind() != ErrorKind::NotFound => return false,
        Err(_) => {}
    }

    // Otherwise, if at.deny exists, everyone not listed has access (an empty
    // at.deny therefore permits all users).
    match read_user_file(&deny_file) {
        Ok(denied) => return !denied.contains(user),
        Err(e) if e.kind() != ErrorKind::NotFound => return false,
        Err(_) => {}
    }

    // Neither file exists: only a privileged process may submit (POSIX XSI).
    unsafe { getuid() == 0 }
}

/// The invoking user, resolved from the real uid via `getpwuid(getuid())`.
///
/// Identity is taken from the kernel-reported real uid, never from the
/// spoofable `$LOGNAME`/`getlogin()`.
pub struct User {
    pub name: String,
    pub uid: u32,
    pub gid: u32,
}

impl User {
    pub fn current() -> Option<Self> {
        // SAFETY: getuid never fails.
        let pw = plib::user::get_by_uid(unsafe { getuid() })?;
        let name = pw.name.into_string().ok()?;

        Some(Self {
            uid: pw.uid,
            gid: pw.gid,
            name,
        })
    }
}

/// Read at-job commands from standard input.
///
/// Prompts are written only when standard input is a terminal:
/// in a pipeline the banner, the `at> ` prompts and `<EOT>` would otherwise be
/// interleaved into stdout, which POSIX reserves for the `-l` listing.
///
/// `prog` names the invoking utility so `batch` does not announce itself as
/// `at`.
///
/// Shared by `at` and `batch`. `batch` used to carry its own copy that never
/// cleared the line buffer between `read_line` calls, so every line was
/// re-appended to the accumulated command and earlier lines executed more than
/// once.
///
/// The commands are read as bytes: "a text file consisting of commands
/// acceptable to the shell" is text in the user's locale, which need not be
/// UTF-8.
pub fn read_commands_from_stdin(
    prog: &str,
    time: &chrono::DateTime<chrono::Utc>,
) -> std::io::Result<Vec<u8>> {
    use std::io::{BufRead, IsTerminal, Read, Write};

    let stdin = std::io::stdin();
    let mut cmd = Vec::new();

    if stdin.is_terminal() {
        let mut out = std::io::stdout().lock();
        writeln!(out, "{} {}", prog, time.to_rfc2822())?;
        loop {
            write!(out, "{}> ", prog)?;
            out.flush()?;
            if stdin.lock().read_until(b'\n', &mut cmd)? == 0 {
                break;
            }
        }
        writeln!(out, "<EOT>")?;
        out.flush()?;
    } else {
        stdin.lock().read_to_end(&mut cmd)?;
    }

    Ok(cmd)
}

#[cfg(test)]
mod tests {
    use super::sh_single_quote;

    #[test]
    fn sh_quote_wraps_plain_and_spaces() {
        assert_eq!(sh_single_quote(b"abc"), b"'abc'");
        assert_eq!(sh_single_quote(b"a b c"), b"'a b c'");
    }

    #[test]
    fn sh_quote_neutralizes_metacharacters() {
        // Shell metacharacters are inert inside single quotes.
        assert_eq!(sh_single_quote(b"rm -rf /; echo x"), b"'rm -rf /; echo x'");
        assert_eq!(sh_single_quote(b"$(id)`id`"), b"'$(id)`id`'");
    }

    #[test]
    fn sh_quote_escapes_embedded_single_quote() {
        assert_eq!(sh_single_quote(b"a'b"), b"'a'\\''b'");
    }

    #[test]
    fn sh_quote_keeps_non_utf8_bytes() {
        assert_eq!(sh_single_quote(b"a\xa0b"), b"'a\xa0b'");
    }

    #[test]
    fn shell_names() {
        use super::is_shell_name;
        assert!(is_shell_name(b"_a1"));
        assert!(!is_shell_name(b"1a"));
        assert!(!is_shell_name(b""));
        assert!(!is_shell_name(b"a-b"));
        assert!(!is_shell_name(b"a\xff"));
    }

    #[test]
    fn mail_request_round_trips_through_the_script() {
        use super::{script_requests_mail, Job, User};

        for mail in [false, true] {
            let user = User {
                name: "someone".to_string(),
                uid: 1000,
                gid: 1000,
            };
            let script =
                Job::new(&user, "/".into(), std::env::vars_os(), "true\n", mail).into_script();
            assert_eq!(script_requests_mail(&script), mail);
        }
        // A job queued by an earlier `at`, whose header follows a `#!` line.
        assert!(script_requests_mail(
            b"#!/bin/sh\n# atrun uid=1 gid=1\n# mail u 1\numask 022\n"
        ));
        assert!(!script_requests_mail(
            b"#!/bin/sh\n# atrun uid=1 gid=1\n# mail u 0\numask 022\n"
        ));
        // Only the header counts, not a command that looks like it.
        assert!(!script_requests_mail(
            b"# atrun uid=1 gid=1\n# mail u 0\numask 022\n# mail u 1\n"
        ));
    }

    #[test]
    fn job_ids_count_from_one_and_wrap() {
        use super::{next_free_job_id, MAX_JOB_ID};
        use std::collections::HashSet;

        let none = HashSet::new();
        assert_eq!(next_free_job_id(0, &none), Some(1));
        assert_eq!(next_free_job_id(41, &none), Some(42));
        assert_eq!(next_free_job_id(MAX_JOB_ID - 1, &none), Some(MAX_JOB_ID));
        assert_eq!(next_free_job_id(MAX_JOB_ID, &none), Some(1));
        // A corrupt sequence file beyond the range still lands in it.
        assert_eq!(
            next_free_job_id(u32::MAX, &none),
            Some(u32::MAX % MAX_JOB_ID + 1)
        );
    }

    #[test]
    fn job_ids_still_queued_are_skipped() {
        use super::{next_free_job_id, MAX_JOB_ID};
        use std::collections::HashSet;

        let taken: HashSet<u32> = [1, 2, 4].into_iter().collect();
        assert_eq!(next_free_job_id(MAX_JOB_ID, &taken), Some(3));
        assert_eq!(next_free_job_id(0, &taken), Some(3));
        assert_eq!(next_free_job_id(3, &taken), Some(5));

        let all: HashSet<u32> = (1..=MAX_JOB_ID).collect();
        assert_eq!(next_free_job_id(7, &all), None);
    }

    #[test]
    fn at_job_name_roundtrips() {
        use super::{job_file_name, parse_at_job_name};
        use chrono::{DateTime, Utc};

        let t = DateTime::<Utc>::from_timestamp(1_700_000_040, 0).unwrap();
        let name = job_file_name(0x1a, Some('b'), &t).unwrap();
        let parsed = parse_at_job_name(&name).expect("valid name");
        assert_eq!(parsed.queue, 'b');
        assert_eq!(parsed.job_id, 0x1a);
        assert_eq!(parsed.exec_minute, 1_700_000_040 / 60);
    }

    #[test]
    fn job_names_reach_past_2106() {
        use super::{job_file_name, parse_at_job_name};
        use chrono::{DateTime, TimeZone, Utc};

        // 2^32 seconds is early 2106; the name counts minutes.
        for (y, m, d) in [(2106, 3, 1), (2200, 1, 1), (9999, 12, 31)] {
            let t = Utc.with_ymd_and_hms(y, m, d, 12, 0, 0).unwrap();
            let name = job_file_name(1, None, &t).expect("a name");
            let parsed = parse_at_job_name(&name).expect("it parses back");
            assert_eq!(parsed.exec_minute as i64 * 60, t.timestamp());
        }
        assert!(
            job_file_name(1, None, &DateTime::<Utc>::from_timestamp(-60, 0).unwrap()).is_none()
        );
    }

    #[test]
    fn at_job_name_rejects_seq_and_garbage() {
        use super::parse_at_job_name;
        assert!(parse_at_job_name("a00001.SEQ").is_none());
        assert!(parse_at_job_name("too-short").is_none());
        assert!(parse_at_job_name("100001041a0e81").is_none()); // non-alpha queue
                                                                // A multibyte character straddling a field boundary.
        assert!(parse_at_job_name("a0000\u{e9}0000000").is_none());
        // from_str_radix would take a sign.
        assert!(parse_at_job_name("a+0001041a0e81").is_none());
        assert!(parse_at_job_name("a0000g041a0e81").is_none());
    }
}
