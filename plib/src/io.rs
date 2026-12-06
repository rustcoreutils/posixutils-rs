//
// Copyright (c) 2024-2026 Jeff Garzik
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//

#[cfg(unix)]
use std::ffi::CString;
use std::fs;
use std::io::{self, Read, Write};
#[cfg(unix)]
use std::os::fd::{AsFd, AsRawFd, BorrowedFd, FromRawFd, OwnedFd};
#[cfg(unix)]
use std::os::unix::ffi::OsStrExt;
use std::path::{Path, PathBuf};

/// open file, or stdin
pub fn input_stream(pathname: &Path, dashed_stdin: bool) -> io::Result<Box<dyn Read>> {
    let path_str = pathname.as_os_str();
    let file: Box<dyn Read> =
        if (dashed_stdin && path_str == "-") || (!dashed_stdin && path_str.is_empty()) {
            Box::new(io::stdin().lock())
        } else {
            Box::new(fs::File::open(pathname)?)
        };

    Ok(file)
}

pub fn input_stream_opt(pathname: &Option<PathBuf>) -> io::Result<Box<dyn Read>> {
    match pathname {
        Some(path) => input_stream(path, false),
        None => input_stream(&PathBuf::new(), false),
    }
}

/// Open `pathname` for reading, treating both an empty path and the literal `-`
/// as standard input.
///
/// POSIX utilities accept `-` as a stdin operand at *any* position in the file
/// list (XBD §12.2 Guideline 13), not only when it is the sole operand. Use
/// this at each per-operand open site so a `-` interleaved with real files
/// (e.g. `util a - b`) reads stdin at that position, while keeping an empty
/// path (the conventional "no file operands" sentinel) routed to stdin too.
///
/// Unlike [`input_stream`], the stdin case returns the unlocked [`io::Stdin`]
/// handle (which acquires the stdin lock per read) rather than a persistent
/// [`io::StdinLock`]. This lets a utility hold several stdin sources open at
/// once — e.g. `cut - -` or `sort - -` build a vector of readers — without
/// deadlocking on a second `StdinLock` acquisition. The first source drains
/// stdin; later stdin sources see EOF.
pub fn input_stream_dashed(pathname: &Path) -> io::Result<Box<dyn Read>> {
    let s = pathname.as_os_str();
    if s.is_empty() || s == "-" {
        Ok(Box::new(io::stdin()))
    } else {
        Ok(Box::new(fs::File::open(pathname)?))
    }
}

pub fn input_reader(
    pathname: &Path,
    dashed_stdin: bool,
) -> io::Result<io::BufReader<Box<dyn Read>>> {
    let file = input_stream(pathname, dashed_stdin)?;
    Ok(io::BufReader::new(file))
}

/// Atomically replace `path` with `bytes`.
///
/// Writes to a temp file in the same directory as `path`, syncs it, then
/// `rename(2)`s over the original — so a reader that has the old `path` open
/// keeps seeing the old bytes, and a crash mid-write leaves either the old
/// content intact or, on success, the new content fully visible.
///
/// If `path` already exists, the new file inherits its mode (`st_mode &
/// 0o7777`). If it does not, it gets what XCU 1.1.1.4 requires of a utility
/// that creates a file: what creating it with `0o666` gives it, which is
/// `0o666 & ~umask` -- or, in a directory with a default ACL, the access ACL
/// the kernel derives from that default. The temporary is created with
/// `0o666` for that, so the kernel applies the umask or the default ACL
/// itself and nothing is read or set afterwards. On Windows the mode is the
/// read-only attribute (see [`crate::perm`]).
///
/// Replacing a file, the temporary is created `O_EXCL|0600` — deliberately,
/// since it is visible in the target's directory before the rename — and
/// given the mode before it is renamed into place.
///
/// Used by utilities like `ar` that rewrite a binary in place
/// where a partial write would corrupt the artifact on disk.
pub fn write_atomic(path: &Path, bytes: &[u8]) -> io::Result<()> {
    match fs::metadata(path) {
        Ok(meta) => write_atomic_mode(path, bytes, crate::perm::mode_of(&meta.permissions())),
        // Only "there is no file here" means a file is being created. Every
        // other stat failure is reported rather than read as absence: an
        // `Err(_)` arm would take, say, EACCES on a path component or ENOTDIR
        // on a parent as "missing" and go on to pick a mode for a file it
        // could not have looked at.
        Err(e) if e.kind() == io::ErrorKind::NotFound => write_atomic_with(path, bytes, None),
        Err(e) => Err(e),
    }
}

/// `write_atomic`, with the resulting file's mode named outright.
///
/// For the callers whose spec, or whose security posture, fixes the mode
/// rather than deriving it — `crontab` writes the spool copy `0600` whether or
/// not one was already there.
pub fn write_atomic_mode(path: &Path, bytes: &[u8], mode: u32) -> io::Result<()> {
    write_atomic_with(path, bytes, Some(mode))
}

/// Give `file` the mode `mode` (`crate::perm::set_mode`).
fn set_file_mode(file: &fs::File, mode: u32) -> io::Result<()> {
    let mut perm = file.metadata()?.permissions();
    crate::perm::set_mode(&mut perm, mode);
    file.set_permissions(perm)
}

/// The directory `path` is in: `.` for a bare name.
fn parent_of(path: &Path) -> &Path {
    path.parent()
        .filter(|p| !p.as_os_str().is_empty())
        .unwrap_or_else(|| Path::new("."))
}

/// `write_atomic`, the file ending with the mode `mode`, or with `None` what
/// creating it with `0o666` gives it.
///
/// The directory is opened once, and the temporary is made in it, given its
/// mode and renamed over `path` all through that descriptor: every step acts
/// on the one directory, whatever happens to its path meanwhile.
#[cfg(unix)]
fn write_atomic_with(path: &Path, bytes: &[u8], mode: Option<u32>) -> io::Result<()> {
    let (dir, name) = open_parent(path)?;

    // Made in the same directory as `path` so the final rename stays within
    // one filesystem and is atomic. A file created takes what the kernel gives
    // `0o666` there; one replaced is held at 0600 until it has its mode.
    let tmp = TempAt::new(dir.as_fd(), if mode.is_some() { 0o600 } else { 0o666 })?;
    publish(tmp, &dir, &name, bytes, mode)
}

/// `write_atomic_mode`, the temporary having the fixed name `temp_name` in
/// `path`'s directory rather than a fresh one.
///
/// For a format that names its temporary, as SCCS names the x-file
/// `x.<name>` (admin, POSIX 83997-84002). Whatever is at that name is
/// removed first -- a temporary a crash left behind, or a symlink someone who
/// can write the directory planted there -- and the temporary is then created
/// with `O_EXCL|O_NOFOLLOW`, so it is always a new file and never the target
/// of a link. The caller must hold whatever lock makes the name its own; SCCS
/// holds the z-file.
#[cfg(unix)]
pub fn write_atomic_named(
    path: &Path,
    temp_name: &std::ffi::OsStr,
    bytes: &[u8],
    mode: u32,
) -> io::Result<()> {
    let (dir, name) = open_parent(path)?;
    let temp = c_string(temp_name.as_bytes())?;
    if unsafe { libc::unlinkat(dir.as_raw_fd(), temp.as_ptr(), 0) } != 0 {
        let e = io::Error::last_os_error();
        if e.kind() != io::ErrorKind::NotFound {
            return Err(e);
        }
    }
    let tmp = TempAt::named(dir.as_fd(), temp, 0o600)?;
    publish(tmp, &dir, &name, bytes, Some(mode))
}

/// `bytes` as a C string, or EINVAL for one holding a NUL.
#[cfg(unix)]
fn c_string(bytes: &[u8]) -> io::Result<CString> {
    CString::new(bytes).map_err(|_| io::Error::from_raw_os_error(libc::EINVAL))
}

/// The directory `path` is in, opened for the `*at` calls, and `path`'s name
/// within it.
#[cfg(unix)]
fn open_parent(path: &Path) -> io::Result<(OwnedFd, CString)> {
    let name = path
        .file_name()
        .ok_or_else(|| io::Error::from_raw_os_error(libc::EINVAL))?;
    let name = c_string(name.as_bytes())?;
    let parent = c_string(parent_of(path).as_os_str().as_bytes())?;
    let flags = crate::madefs::SEARCH_ONLY | libc::O_DIRECTORY | libc::O_CLOEXEC;
    let dirfd = unsafe { libc::open(parent.as_ptr(), flags) };
    if dirfd < 0 {
        return Err(io::Error::last_os_error());
    }
    Ok((unsafe { OwnedFd::from_raw_fd(dirfd) }, name))
}

/// The most bytes handed to one `write` call, which bounds how long a
/// caught signal waits for it: about a millisecond's copying.
#[cfg(unix)]
const WRITE_PIECE: usize = 1 << 20;

/// Fill the temporary `tmp` with `bytes`, sync it, give it `mode`, and rename
/// it over `name` in `dir`.
#[cfg(unix)]
fn publish(
    mut tmp: TempAt<'_>,
    dir: &OwnedFd,
    name: &CString,
    bytes: &[u8],
    mode: Option<u32>,
) -> io::Result<()> {
    #[cfg(test)]
    cleanup::test_hook::at(cleanup::test_hook::CREATED);
    // In pieces, not one `write` of the lot. A signal that has a handler is
    // delivered when the system call under way returns, and a `write` to a
    // file is not cut short for it as it is for a signal that kills
    // outright: one call for a large file would put the handler off -- and
    // with it the user's interrupt -- until all of it had been copied.
    for piece in bytes.chunks(WRITE_PIECE) {
        tmp.file.write_all(piece)?;
    }
    tmp.file.sync_all()?;
    #[cfg(test)]
    cleanup::test_hook::at(cleanup::test_hook::WRITTEN);

    // Before the rename, so the file is never visible at `path` under the
    // temporary's 0600.
    if let Some(mode) = mode {
        set_file_mode(&tmp.file, mode)?;
    }

    let (dirfd, from, to) = (dir.as_raw_fd(), tmp.name.as_ptr(), name.as_ptr());
    if unsafe { libc::renameat(dirfd, from, dirfd, to) } != 0 {
        return Err(io::Error::last_os_error());
    }
    tmp.renamed = true;
    #[cfg(test)]
    cleanup::test_hook::at(cleanup::test_hook::RENAMED);
    Ok(())
}

/// Removing the temporary when a signal ends the process.
///
/// A temporary is unlinked when its [`TempAt`] is dropped, which a process
/// killed by a signal never gets to: an interrupted `ar` left a partial
/// `.tmpXXXXXX` beside the archive. POSIX names what a utility may do about
/// that (XCU 1.4, ASYNCHRONOUS EVENTS): "catch the signal, perform some
/// additional processing (such as deleting temporary files), restore the
/// default signal action, and resignal itself." That is done here, for as
/// long as a temporary exists and no longer. The signal is not blocked or
/// put off: the process dies of it at once, by it, and its wait status says
/// so.
///
/// Only a signal whose action is the default is caught. One the process
/// was started ignoring (`nohup`) stays ignored, and one the utility has
/// its own handler for stays the utility's -- which can call
/// [`unlink_temporary_in_signal_handler`](super::unlink_temporary_in_signal_handler)
/// itself.
#[cfg(unix)]
mod cleanup {
    use std::os::fd::RawFd;
    use std::ptr;
    use std::sync::atomic::{AtomicI32, AtomicPtr, AtomicUsize, Ordering::SeqCst};
    use std::sync::{Mutex, MutexGuard};

    /// The signals that end a process and that a user or the system sends
    /// to do so.
    const SIGNALS: [libc::c_int; 4] = [libc::SIGINT, libc::SIGHUP, libc::SIGTERM, libc::SIGQUIT];

    /// Held from arming to disarming: there is one temporary to remove at
    /// a time, and one set of saved signal actions to put back. Never
    /// touched by the handler.
    static WRITER: Mutex<()> = Mutex::new(());

    // What the handler removes: the name NAME in the directory DIRFD, if it
    // is still the file open as TMPFD. NAME is null when there is nothing
    // to remove; it is set last and cleared first, so that a handler which
    // finds it set finds the other two in place.
    static DIRFD: AtomicI32 = AtomicI32::new(-1);
    static TMPFD: AtomicI32 = AtomicI32::new(-1);
    static NAME: AtomicPtr<libc::c_char> = AtomicPtr::new(ptr::null_mut());
    /// How many handlers are reading the three above this instant.
    static IN_HANDLER: AtomicUsize = AtomicUsize::new(0);

    /// The handler, installed for the signals that had the default action,
    /// from creation until dropped; the actions it replaced are then put
    /// back.
    pub(super) struct Armed {
        replaced: [Option<libc::sigaction>; SIGNALS.len()],
        _writer: MutexGuard<'static, ()>,
    }

    impl Armed {
        pub(super) fn new() -> Armed {
            let writer = WRITER
                .lock()
                .unwrap_or_else(|poisoned| poisoned.into_inner());
            let mut replaced = [None; SIGNALS.len()];
            for (slot, &signal) in replaced.iter_mut().zip(&SIGNALS) {
                // SAFETY: plain C structures, for which all-zero is valid;
                // `sigaction` reads `new` and writes `old`, both live.
                unsafe {
                    let mut old: libc::sigaction = std::mem::zeroed();
                    // Ask first and install only over the default: an
                    // ignored signal is not caught even for a moment.
                    if libc::sigaction(signal, ptr::null(), &mut old) != 0
                        || old.sa_sigaction != libc::SIG_DFL
                    {
                        continue;
                    }
                    let mut new: libc::sigaction = std::mem::zeroed();
                    let handler: extern "C" fn(libc::c_int) = on_signal;
                    new.sa_sigaction = handler as libc::sighandler_t;
                    libc::sigemptyset(&mut new.sa_mask);
                    if libc::sigaction(signal, &new, ptr::null_mut()) == 0 {
                        *slot = Some(old);
                    }
                }
            }
            Armed {
                replaced,
                _writer: writer,
            }
        }
    }

    impl Drop for Armed {
        fn drop(&mut self) {
            for (old, &signal) in self.replaced.iter().zip(&SIGNALS) {
                if let Some(old) = old {
                    // SAFETY: `old` is the action `sigaction` reported.
                    unsafe { libc::sigaction(signal, old, ptr::null_mut()) };
                }
            }
        }
    }

    /// Tell the handler about the temporary `name` in the directory
    /// `dirfd`, open as `tmpfd`. All three must stay as they are until
    /// [`forget`] returns.
    pub(super) fn watch(dirfd: RawFd, tmpfd: RawFd, name: *const libc::c_char) {
        DIRFD.store(dirfd, SeqCst);
        TMPFD.store(tmpfd, SeqCst);
        NAME.store(name.cast_mut(), SeqCst);
    }

    /// Have the handler forget the temporary. On return no handler is
    /// looking at the name or the descriptors, which may then be freed and
    /// closed: one that began before this cleared the name is waited for,
    /// and since it ends the process the wait does not return.
    pub(super) fn forget() {
        NAME.store(ptr::null_mut(), SeqCst);
        while IN_HANDLER.load(SeqCst) != 0 {
            std::thread::yield_now();
        }
    }

    /// Unlink the temporary, if there is one and its name still refers to
    /// the file that was created under it. After the rename the name is
    /// gone, or is some other file's, and is left alone.
    ///
    /// Async-signal-safe: atomic loads, `fstat`, `fstatat` and `unlinkat`.
    pub(super) fn unlink_in_handler() {
        IN_HANDLER.fetch_add(1, SeqCst);
        let name = NAME.load(SeqCst);
        if !name.is_null() {
            let (dirfd, tmpfd) = (DIRFD.load(SeqCst), TMPFD.load(SeqCst));
            // SAFETY: `watch`'s caller keeps the name and the descriptors
            // alive until `forget` has seen IN_HANDLER at zero; the stat
            // buffers are plain C structures written by the calls.
            unsafe {
                let mut created: libc::stat = std::mem::zeroed();
                let mut named: libc::stat = std::mem::zeroed();
                if libc::fstat(tmpfd, &mut created) == 0
                    && libc::fstatat(dirfd, name, &mut named, libc::AT_SYMLINK_NOFOLLOW) == 0
                    && created.st_dev == named.st_dev
                    && created.st_ino == named.st_ino
                {
                    libc::unlinkat(dirfd, name, 0);
                }
            }
        }
        IN_HANDLER.fetch_sub(1, SeqCst);
    }

    /// Remove the temporary, then die of `signal` as if it had never been
    /// caught.
    extern "C" fn on_signal(signal: libc::c_int) {
        unlink_in_handler();
        // SAFETY: all async-signal-safe. The signal is blocked while its
        // handler runs, so the one raised here is delivered when it is
        // unblocked, with the default action just restored.
        unsafe {
            libc::signal(signal, libc::SIG_DFL);
            libc::raise(signal);
            let mut this: libc::sigset_t = std::mem::zeroed();
            libc::sigemptyset(&mut this);
            libc::sigaddset(&mut this, signal);
            libc::pthread_sigmask(libc::SIG_UNBLOCK, &this, ptr::null_mut());
            // Not reached, unless the system discards the signal (as it
            // does a default-action one sent to a namespace's init).
            libc::_exit(128 + signal);
        }
    }

    /// For the tests: raise a signal at a chosen point of a write.
    #[cfg(test)]
    pub(super) mod test_hook {
        use std::sync::atomic::{AtomicI32, Ordering::SeqCst};

        /// The temporary exists and is empty.
        pub const CREATED: i32 = 1;
        /// The temporary is written and synced.
        pub const WRITTEN: i32 = 2;
        /// The temporary has been renamed over the target.
        pub const RENAMED: i32 = 3;

        pub static STAGE: AtomicI32 = AtomicI32::new(0);
        pub static SIGNAL: AtomicI32 = AtomicI32::new(0);

        /// Raise SIGNAL if `stage` is the one chosen.
        pub fn at(stage: i32) {
            if STAGE.load(SeqCst) == stage {
                // SAFETY: `raise` of a signal number the test chose.
                unsafe { libc::raise(SIGNAL.load(SeqCst)) };
            }
        }
    }
}

/// Unlink the temporary that [`write_atomic`] (or [`write_atomic_mode`], or
/// [`write_atomic_named`]) is writing at this moment, if there is one. For
/// the signal handler of a utility that catches a terminating signal
/// itself: `write_atomic` leaves that signal to the utility, which then has
/// the temporary to remove before it exits. Async-signal-safe.
#[cfg(unix)]
pub fn unlink_temporary_in_signal_handler() {
    cleanup::unlink_in_handler();
}

/// A temporary file made with `mode` and `O_EXCL` under a fresh name in the
/// directory `dir`, removed from it again when dropped unless it was renamed
/// -- and, while it exists, when a signal ends the process (see `cleanup`).
#[cfg(unix)]
struct TempAt<'a> {
    dir: BorrowedFd<'a>,
    name: CString,
    file: fs::File,
    renamed: bool,
    // Declared last, so dropped last: the handlers stay until the
    // temporary is gone and its descriptor closed.
    _armed: cleanup::Armed,
}

#[cfg(unix)]
impl<'a> TempAt<'a> {
    fn new(dir: BorrowedFd<'a>, mode: libc::c_uint) -> io::Result<Self> {
        for _ in 0..100 {
            match Self::named(dir, temp_name(), mode) {
                Err(e) if e.raw_os_error() == Some(libc::EEXIST) => continue,
                made => return made,
            }
        }
        Err(io::Error::from_raw_os_error(libc::EEXIST))
    }

    /// The temporary `name`, which must not exist yet.
    fn named(dir: BorrowedFd<'a>, name: CString, mode: libc::c_uint) -> io::Result<Self> {
        let flags = libc::O_WRONLY
            | libc::O_CREAT
            | libc::O_EXCL
            | libc::O_NOFOLLOW
            | libc::O_NOCTTY
            | libc::O_CLOEXEC;
        // The handlers go in before the file exists, so that there is no
        // moment at which the file is there and a signal would leave it. A
        // signal in the few instructions between the `openat` returning and
        // `watch` finds nothing to remove; signals are not put off to close
        // that, since a blocked signal is a process that cannot be stopped.
        let armed = cleanup::Armed::new();
        let fd = unsafe { libc::openat(dir.as_raw_fd(), name.as_ptr(), flags, mode) };
        if fd < 0 {
            return Err(io::Error::last_os_error());
        }
        let file = unsafe { fs::File::from_raw_fd(fd) };
        // The name's bytes are on the heap and stay where they are when the
        // `CString` moves into the `TempAt`.
        cleanup::watch(dir.as_raw_fd(), fd, name.as_ptr());
        Ok(TempAt {
            dir,
            name,
            file,
            renamed: false,
            _armed: armed,
        })
    }
}

/// A fresh name for a temporary beside the file `write_atomic` replaces,
/// drawn anew for every try (`tmp::random_name_part`).
#[cfg(unix)]
fn temp_name() -> CString {
    let name = format!(".tmp{}", crate::tmp::random_name_part());
    CString::new(name).expect("no NUL in a formatted name")
}

#[cfg(unix)]
impl Drop for TempAt<'_> {
    fn drop(&mut self) {
        if !self.renamed {
            unsafe { libc::unlinkat(self.dir.as_raw_fd(), self.name.as_ptr(), 0) };
        }
        // After the unlink, so that a signal between the two finds the name
        // gone rather than a file nobody will remove; and before the name
        // is freed and the descriptor closed, as fields, below.
        cleanup::forget();
    }
}

/// `write_atomic`, the file ending with the mode `mode`, or with `None` an
/// ordinary writable one (`perm::new_file_mode`): Windows has no umask and no
/// default ACL to inherit from.
#[cfg(windows)]
fn write_atomic_with(path: &Path, bytes: &[u8], mode: Option<u32>) -> io::Result<()> {
    let parent = parent_of(path);
    // Tempfile is created in the same directory as `path` so the final
    // `rename(2)` stays within one filesystem and is atomic.
    let mut tmp = crate::tmp::NamedTempFile::new_in(parent)?;
    tmp.as_file_mut().write_all(bytes)?;
    tmp.as_file_mut().sync_all()?;

    // Before the rename, so the file is never visible at `path` under the
    // temporary's 0600.
    set_file_mode(
        tmp.as_file(),
        mode.unwrap_or_else(crate::perm::new_file_mode),
    )?;

    replace_with(tmp, path)
}

/// Rename `tmp` over `path`, replacing whatever is there.
///
/// Windows will not replace a read-only file, so a read-only target has its
/// attribute cleared first and given back if the rename still fails. The new
/// file carries its own attribute, set before the rename. On a failure the
/// temporary is made writable again, so its cleanup can delete it wherever a
/// read-only file cannot be deleted (Wine, older Windows).
#[cfg(windows)]
fn replace_with(tmp: crate::tmp::NamedTempFile, path: &Path) -> io::Result<()> {
    let target = match fs::symlink_metadata(path) {
        Ok(meta) if meta.permissions().readonly() => Some(meta.permissions()),
        Ok(_) => None,
        Err(e) if e.kind() == io::ErrorKind::NotFound => None,
        Err(e) => return Err(e),
    };
    if let Some(original) = &target {
        fs::set_permissions(path, writable(original.clone()))?;
    }
    tmp.persist(path).map(drop).map_err(|e| {
        if let Some(original) = target {
            let _ = fs::set_permissions(path, original);
        }
        if let Ok(meta) = e.file.as_file().metadata() {
            let _ = e
                .file
                .as_file()
                .set_permissions(writable(meta.permissions()));
        }
        e.error
    })
}

/// `perm` without the read-only attribute.
#[cfg(windows)]
fn writable(mut perm: fs::Permissions) -> fs::Permissions {
    #[expect(
        clippy::permissions_set_readonly_false,
        reason = "Windows only: clears the read-only attribute, no Unix mode bits"
    )]
    perm.set_readonly(false);
    perm
}

/// Restore the default disposition for `SIGPIPE`, unless the process was
/// started with it ignored.
///
/// The Rust runtime sets `SIGPIPE` to `SIG_IGN` before `main`, so a write to a
/// closed pipe returns `EPIPE` instead of killing the process. For a filter
/// that is routinely piped into `head` or `less` that is the wrong shape: the
/// error surfaces as a panic ("failed printing to stdout: Broken pipe") and
/// exit 101, where the historical utilities die by the signal and the shell
/// reports 141.
///
/// An *inherited* `SIG_IGN` is a different matter. POSIX keeps an ignored
/// signal ignored across `exec`, and whoever started the utility that way
/// (`trap '' PIPE` in a shell) asked to see `EPIPE` as a write error instead
/// of dying. That disposition is left alone; a write to a closed pipe is then
/// reported like any other write error. The runtime has already overwritten
/// the disposition by the time `main` runs, so the inherited one is recorded
/// by a constructor that runs before it (see [`sigpipe_inherited_ignored`]).
///
/// [`crate::diag::init_locale`] calls this, so a utility gets it by starting up
/// the usual way; call it directly only before that, or instead of it.
///
/// It also settles what a child inherits, which is worth stating because the
/// rule is the opposite of the one for caught signals: POSIX keeps a `SIG_IGN`
/// disposition *across* `exec`, so leaving the runtime's `SIG_IGN` in place
/// would hand it to everything the process runs. Nothing in this tree does:
/// `std::process::Command` restores the default in the child, and `sh` -- the
/// one raw `libc::execve` -- resets every disposition itself in
/// `TrapManager::reset`. A default disposition is inherited unchanged, so with
/// this called there is nothing left for either of them to undo.
///
/// Windows has no `SIGPIPE`: a write to a closed pipe fails with an error,
/// and there is nothing to restore.
pub fn restore_sigpipe() {
    #[cfg(unix)]
    if !sigpipe_inherited_ignored() {
        // SAFETY: `signal` with SIG_DFL is async-signal-safe and this runs
        // before any other thread exists.
        unsafe {
            libc::signal(libc::SIGPIPE, libc::SIG_DFL);
        }
    }
}

/// Whether the process was started with `SIGPIPE` ignored.
///
/// The answer is recorded before `main`, before the Rust runtime replaces the
/// inherited disposition with its own `SIG_IGN`.
#[cfg(unix)]
pub fn sigpipe_inherited_ignored() -> bool {
    // Name the constructor's slot, so the object file holding it is linked
    // into every binary that asks; an unreferenced archive member, and the
    // constructor with it, would be left out and the answer always false.
    std::hint::black_box(&RECORD_INHERITED_SIGPIPE);
    SIGPIPE_INHERITED_IGNORED.load(std::sync::atomic::Ordering::Relaxed)
}

#[cfg(unix)]
static SIGPIPE_INHERITED_IGNORED: std::sync::atomic::AtomicBool =
    std::sync::atomic::AtomicBool::new(false);

/// Record the `SIGPIPE` disposition the process was started with. Runs from
/// the platform's constructor list, before the C `main` that starts the Rust
/// runtime.
#[cfg(unix)]
extern "C" fn record_inherited_sigpipe() {
    // SAFETY: a null new action makes `sigaction` only read the current one
    // into `old`, which is a plain C struct for which all-zero is valid.
    unsafe {
        let mut old: libc::sigaction = std::mem::zeroed();
        if libc::sigaction(libc::SIGPIPE, std::ptr::null(), &mut old) == 0 {
            let ignored = old.sa_sigaction == libc::SIG_IGN;
            SIGPIPE_INHERITED_IGNORED.store(ignored, std::sync::atomic::Ordering::Relaxed);
        }
    }
}

#[cfg(unix)]
#[used]
#[cfg_attr(target_vendor = "apple", link_section = "__DATA,__mod_init_func")]
#[cfg_attr(not(target_vendor = "apple"), link_section = ".init_array")]
static RECORD_INHERITED_SIGPIPE: extern "C" fn() = record_inherited_sigpipe;

/// Report a failed write to standard output as `UTILITY: write error: ...`
/// and exit 1, instead of the panic and exit 101 that `print!`/`println!`
/// turn it into.
///
/// With `SIGPIPE` ignored (see [`restore_sigpipe`]) a closed pipe is the
/// common case, but a full disk or an I/O error on standard output takes the
/// same path. Any other panic goes to the hook that was installed before.
pub fn report_stdout_write_errors(utility: &str) {
    let utility = utility.to_string();
    let previous = std::panic::take_hook();
    std::panic::set_hook(Box::new(move |info| {
        let payload = info.payload();
        let message = payload
            .downcast_ref::<String>()
            .map(String::as_str)
            .or_else(|| payload.downcast_ref::<&str>().copied());
        let failure = message.and_then(|m| m.strip_prefix("failed printing to stdout: "));
        let Some(failure) = failure else {
            return previous(info);
        };
        // libstd appends " (os error N)" to the system's message.
        let reason = failure.split(" (os error ").next().unwrap_or(failure);
        let _ = writeln!(io::stderr(), "{utility}: write error: {reason}");
        std::process::exit(1);
    }));
}

/// Ignores `SIGPIPE` for as long as the guard is held, then restores whatever
/// disposition was in force before.
///
/// A utility's own standard output wants the default disposition: a closed pipe
/// there means the reader is gone and the right answer is to die, which is what
/// [`restore_sigpipe`] arranges. But a utility that spawns a pager or a filter
/// and writes into *that* pipe owns its far end, and a close there is an event
/// to observe — the user pressed `q`, the filter read enough — not a reason to
/// abandon the operation. `w !head -1` in `ed` must report `?` and keep the
/// buffer, not take the signal and lose it.
///
/// One process-wide disposition cannot tell those two pipes apart, so hold this
/// across the write to the child and no longer:
///
/// ```ignore
/// let _sigpipe = SigPipeIgnored::new();
/// child_stdin.write_all(&data)?;   // EPIPE here, not death
/// ```
///
/// Bind it to a named local. `let _ = SigPipeIgnored::new();` drops the guard
/// at once and restores the default before the write, which is the one mistake
/// that silently does nothing.
///
/// When a thread does the writing, the guard has to outlive the join, not just
/// the spawn.
#[cfg(unix)]
#[must_use = "SIGPIPE is only ignored while the guard is alive"]
pub struct SigPipeIgnored(libc::sighandler_t);

#[cfg(unix)]
impl SigPipeIgnored {
    /// Ignore `SIGPIPE`, remembering the disposition being replaced.
    pub fn new() -> Self {
        // SAFETY: `signal` is async-signal-safe and returns the previous
        // handler, which is what Drop puts back.
        let previous = unsafe { libc::signal(libc::SIGPIPE, libc::SIG_IGN) };
        Self(previous)
    }
}

#[cfg(unix)]
impl Default for SigPipeIgnored {
    fn default() -> Self {
        Self::new()
    }
}

#[cfg(unix)]
impl Drop for SigPipeIgnored {
    fn drop(&mut self) {
        // SAFETY: as `new`; `self.0` came from `signal` and is a valid handler.
        unsafe {
            libc::signal(libc::SIGPIPE, self.0);
        }
    }
}

/// The terminal a prompt reads its answer from: the controlling terminal on
/// Unix, the console's input buffer on Windows.
#[cfg(unix)]
const TERMINAL_INPUT: &str = "/dev/tty";
#[cfg(windows)]
const TERMINAL_INPUT: &str = "CONIN$";

/// The terminal a prompt is written to: the controlling terminal on Unix, the
/// console's screen buffer on Windows.
#[cfg(unix)]
const TERMINAL_OUTPUT: &str = "/dev/tty";
#[cfg(windows)]
const TERMINAL_OUTPUT: &str = "CONOUT$";

/// Open the terminal for reading a prompt's answer, which POSIX takes from
/// `/dev/tty` rather than standard input (`pr -p`, `patch`'s questions).
///
/// Windows has no `/dev/tty`; the same thing there is the console, opened as
/// `CONIN$`. Either open fails when the process has no terminal, and a caller
/// then skips the prompt.
pub fn open_terminal_input() -> io::Result<fs::File> {
    fs::File::open(TERMINAL_INPUT)
}

/// Open the terminal for writing a prompt: `/dev/tty`, or the console's
/// `CONOUT$` on Windows. See [`open_terminal_input`].
pub fn open_terminal_output() -> io::Result<fs::File> {
    fs::OpenOptions::new().write(true).open(TERMINAL_OUTPUT)
}

/// Make sure standard input, output and error are open before anything else
/// runs.
///
/// A process can be started with one of them closed. The first file anything
/// opens then lands on that descriptor, and what the utility believes it is
/// writing to standard output goes silently into that file instead -- a
/// message catalog opened while installing the locale is enough to trigger it.
/// Taking the free slots with `/dev/null` first, as coreutils does, keeps
/// output out of an unrelated file.
///
/// Call this as the first statement of `main`, before opening anything.
///
/// Windows hands out handles rather than reusing the lowest free descriptor
/// number, so a closed standard handle is never filled by an unrelated open,
/// and there is nothing to do.
pub fn ensure_std_fds_open() {
    #[cfg(unix)]
    open_free_std_fds();
}

#[cfg(unix)]
fn open_free_std_fds() {
    use std::os::fd::{AsRawFd, IntoRawFd};
    while let Ok(file) = std::fs::OpenOptions::new()
        .read(true)
        .write(true)
        .open("/dev/null")
    {
        if file.as_raw_fd() > 2 {
            // 0, 1 and 2 were all taken already; this one closes on drop.
            break;
        }
        // Leak it deliberately: it is holding a standard descriptor open.
        let _ = file.into_raw_fd();
    }
}

/// Rename `from_name` in directory `from_dir` to `to_name` in `to_dir` (each
/// directory an open descriptor, or `libc::AT_FDCWD`), failing with EEXIST
/// rather than replace anything already at the target: Linux
/// `renameat2(RENAME_NOREPLACE)`, macOS `renameatx_np(RENAME_EXCL)`.
///
/// `None` when the system or filesystem has no such rename -- ENOSYS, or
/// EINVAL/ENOTSUP from a filesystem without it, or EPERM from a seccomp
/// filter that does not know the call.  The caller then falls back to
/// whatever it does elsewhere, which reports a genuine EINVAL or EPERM again.
#[cfg(target_os = "linux")]
pub fn rename_exclusive_at(
    from_dir: libc::c_int,
    from_name: &std::ffi::CStr,
    to_dir: libc::c_int,
    to_name: &std::ffi::CStr,
) -> Option<io::Result<()>> {
    // SAFETY: both names are NUL-terminated and outlive the call.
    let ret = unsafe {
        libc::syscall(
            libc::SYS_renameat2,
            from_dir,
            from_name.as_ptr(),
            to_dir,
            to_name.as_ptr(),
            libc::RENAME_NOREPLACE,
        )
    };
    if ret == 0 {
        return Some(Ok(()));
    }
    let e = io::Error::last_os_error();
    match e.raw_os_error() {
        Some(libc::ENOSYS) | Some(libc::EINVAL) | Some(libc::EPERM) => None,
        _ => Some(Err(e)),
    }
}

/// See the Linux version.
#[cfg(target_vendor = "apple")]
pub fn rename_exclusive_at(
    from_dir: libc::c_int,
    from_name: &std::ffi::CStr,
    to_dir: libc::c_int,
    to_name: &std::ffi::CStr,
) -> Option<io::Result<()>> {
    // SAFETY: both names are NUL-terminated and outlive the call.
    let ret = unsafe {
        libc::renameatx_np(
            from_dir,
            from_name.as_ptr(),
            to_dir,
            to_name.as_ptr(),
            libc::RENAME_EXCL,
        )
    };
    if ret == 0 {
        return Some(Ok(()));
    }
    let e = io::Error::last_os_error();
    match e.raw_os_error() {
        Some(libc::ENOTSUP) | Some(libc::EINVAL) | Some(libc::ENOSYS) => None,
        _ => Some(Err(e)),
    }
}

/// No exclusive rename on this system.
#[cfg(all(unix, not(any(target_os = "linux", target_vendor = "apple"))))]
pub fn rename_exclusive_at(
    _from_dir: libc::c_int,
    _from_name: &std::ffi::CStr,
    _to_dir: libc::c_int,
    _to_name: &std::ffi::CStr,
) -> Option<io::Result<()>> {
    None
}

#[cfg(test)]
mod tests {
    #[cfg(unix)]
    #[test]
    fn rename_exclusive_at_never_replaces() {
        use std::ffi::CString;
        use std::os::unix::ffi::OsStrExt;
        let dir = crate::tmp::Builder::new().tempdir().unwrap();
        let (a, b) = (dir.path().join("a"), dir.path().join("b"));
        let c = |p: &Path| CString::new(p.as_os_str().as_bytes()).unwrap();
        fs::write(&a, "new").unwrap();
        fs::write(&b, "old").unwrap();
        if let Some(result) =
            super::rename_exclusive_at(libc::AT_FDCWD, &c(&a), libc::AT_FDCWD, &c(&b))
        {
            assert_eq!(result.unwrap_err().raw_os_error(), Some(libc::EEXIST));
            assert_eq!(fs::read_to_string(&b).unwrap(), "old");
            fs::remove_file(&b).unwrap();
            super::rename_exclusive_at(libc::AT_FDCWD, &c(&a), libc::AT_FDCWD, &c(&b))
                .unwrap()
                .unwrap();
            assert!(!a.exists());
            assert_eq!(fs::read_to_string(&b).unwrap(), "new");
        }
    }

    use super::*;

    #[test]
    fn input_stream_dashed_opens_file() {
        let dir = crate::tmp::tempdir().unwrap();
        let path = dir.path().join("data.txt");
        fs::write(&path, b"hello\n").unwrap();

        let mut s = input_stream_dashed(&path).unwrap();
        let mut buf = String::new();
        s.read_to_string(&mut buf).unwrap();
        assert_eq!(buf, "hello\n");
    }

    #[test]
    fn input_stream_dashed_missing_file_errors() {
        let dir = crate::tmp::tempdir().unwrap();
        let path = dir.path().join("nope.txt");
        // A real (non-"-") path that does not exist must surface the open error,
        // not be silently treated as stdin.
        assert!(input_stream_dashed(&path).is_err());
    }

    /// The named temporary is always a new file: a stale one is replaced, a
    /// symlink at its name is removed rather than followed, and the result
    /// has the mode asked for.
    #[cfg(unix)]
    #[test]
    fn write_atomic_named_never_reuses_what_is_at_the_name() {
        use std::os::unix::fs::{symlink, PermissionsExt};
        let dir = crate::tmp::tempdir().unwrap();
        let path = dir.path().join("s.f");
        let temp = std::ffi::OsStr::new("x.f");
        let victim = dir.path().join("victim");
        fs::write(&victim, b"precious").unwrap();

        symlink(&victim, dir.path().join(temp)).unwrap();
        write_atomic_named(&path, temp, b"one", 0o444).unwrap();
        assert_eq!(fs::read(&victim).unwrap(), b"precious");
        assert_eq!(fs::read(&path).unwrap(), b"one");
        let mode = fs::metadata(&path).unwrap().permissions().mode() & 0o7777;
        assert_eq!(mode, 0o444);
        assert!(!dir.path().join(temp).exists(), "the temporary was renamed");

        fs::write(dir.path().join(temp), b"stale").unwrap();
        write_atomic_named(&path, temp, b"two", 0o640).unwrap();
        assert_eq!(fs::read(&path).unwrap(), b"two");
        let mode = fs::metadata(&path).unwrap().permissions().mode() & 0o7777;
        assert_eq!(mode, 0o640);
    }

    #[test]
    fn write_atomic_replaces_content() {
        let dir = crate::tmp::tempdir().unwrap();
        let path = dir.path().join("target.bin");
        fs::write(&path, b"original").unwrap();

        write_atomic(&path, b"replaced").unwrap();
        assert_eq!(fs::read(&path).unwrap(), b"replaced");
    }

    /// Content only. The created file's *mode* is a function of the umask, so
    /// it is asserted in `plib/tests/write_atomic_umask.rs`, which gets its own
    /// process — this test binary also runs `modestr::mutate`, which reads the
    /// umask by setting it to 0 and back.
    #[test]
    fn write_atomic_creates_when_missing() {
        let dir = crate::tmp::tempdir().unwrap();
        let path = dir.path().join("new.bin");
        assert!(!path.exists());

        write_atomic(&path, b"hello").unwrap();
        assert_eq!(fs::read(&path).unwrap(), b"hello");
    }

    // Modes are the subject; see the read-only test below for Windows.
    #[cfg(unix)]
    #[test]
    fn write_atomic_preserves_mode() {
        use std::os::unix::fs::PermissionsExt;
        let dir = crate::tmp::tempdir().unwrap();
        let path = dir.path().join("executable.bin");
        fs::write(&path, b"#!/bin/sh\necho hi\n").unwrap();
        fs::set_permissions(&path, fs::Permissions::from_mode(0o755)).unwrap();

        write_atomic(&path, b"replaced").unwrap();
        let mode = fs::metadata(&path).unwrap().permissions().mode() & 0o7777;
        assert_eq!(mode, 0o755);
    }

    #[test]
    fn write_atomic_no_leftover_temp() {
        let dir = crate::tmp::tempdir().unwrap();
        let path = dir.path().join("file.bin");
        write_atomic(&path, b"data").unwrap();

        // Only the target file should exist in the directory.
        let entries: Vec<_> = fs::read_dir(dir.path())
            .unwrap()
            .map(|e| e.unwrap().file_name())
            .collect();
        assert_eq!(entries.len(), 1);
        assert_eq!(entries[0], "file.bin");
    }

    /// A read-only target is replaced and stays read-only: the attribute is
    /// Windows's whole mode, so this is `write_atomic_preserves_mode` there.
    #[test]
    fn write_atomic_replaces_a_read_only_file() {
        let dir = crate::tmp::tempdir().unwrap();
        let path = dir.path().join("ro.bin");
        fs::write(&path, b"original").unwrap();
        let mut perm = fs::metadata(&path).unwrap().permissions();
        crate::perm::set_mode(&mut perm, 0o444);
        fs::set_permissions(&path, perm).unwrap();

        write_atomic(&path, b"replaced").unwrap();
        assert_eq!(fs::read(&path).unwrap(), b"replaced");
        let mut perm = fs::metadata(&path).unwrap().permissions();
        assert!(perm.readonly(), "the replacement must keep the mode");

        // Wine will not delete a read-only file; clear it for the TempDir.
        crate::perm::set_mode(&mut perm, 0o644);
        fs::set_permissions(&path, perm).unwrap();
    }

    /// A file created in a directory with a default ACL takes what `creat(2)` would give it
    /// there: the default masked by 0666, the umask playing no part -- not 0666 less the umask
    /// set over the ACL its temporary inherited, which let others read it.
    #[cfg(unix)]
    #[test]
    fn write_atomic_creates_a_file_under_the_default_acl() {
        let dir = crate::tmp::tempdir().unwrap();
        if !crate::testing::set_default_acl(dir.path()) {
            return;
        }
        let path = dir.path().join("new.bin");
        write_atomic(&path, b"new").unwrap();
        assert_eq!(
            crate::testing::mode_and_acl(&path),
            "660 user::rw- user:65534:rwx group::r-x mask::rw- other::---"
        );
    }

    /// Without `/proc` -- here, every attribute read by path refused as a `/proc/self/fd/N`
    /// that is not there would be -- a file is still created, and `0o666` less the umask:
    /// the kernel applies the umask or default ACL as it creates it, and nothing is read
    /// afterwards. Run in a child process of its own, which the seccomp filter is installed in.
    #[cfg(all(
        target_os = "linux",
        any(target_arch = "x86_64", target_arch = "aarch64")
    ))]
    #[test]
    fn write_atomic_creates_without_procfs() {
        use std::os::unix::fs::PermissionsExt;
        const CHILD: &str = "PLIB_WRITE_ATOMIC_NO_PROCFS_CHILD";
        if std::env::var_os(CHILD).is_none() {
            let mut command = std::process::Command::new(std::env::current_exe().unwrap());
            command
                .args([
                    "io::tests::write_atomic_creates_without_procfs",
                    "--exact",
                    "--nocapture",
                    "--test-threads=1",
                ])
                .env(CHILD, "1");
            crate::testing::seccomp::refuse_path_xattr_reads(&mut command);
            let out = command.output().unwrap();
            let stdout = String::from_utf8_lossy(&out.stdout);
            assert!(
                out.status.success() && stdout.contains("1 passed"),
                "child: {stdout}{}",
                String::from_utf8_lossy(&out.stderr)
            );
            return;
        }
        let umask = crate::modestr::umask();
        let dir = crate::tmp::tempdir().unwrap();
        let path = dir.path().join("new.bin");
        write_atomic(&path, b"new").unwrap();
        assert_eq!(fs::read(&path).unwrap(), b"new");
        let mode = fs::metadata(&path).unwrap().permissions().mode() & 0o7777;
        assert_eq!(mode, 0o666 & !umask);
    }

    /// A directory that may be searched but not read (0300) still takes a new file: it is
    /// held through a search-only descriptor, and nothing of it is read.
    #[cfg(unix)]
    #[test]
    fn write_atomic_creates_in_an_unreadable_directory() {
        use std::os::unix::fs::PermissionsExt;
        if unsafe { libc::geteuid() } == 0 {
            return;
        }
        let dir = crate::tmp::tempdir().unwrap();
        let sub = dir.path().join("sub");
        fs::create_dir(&sub).unwrap();
        fs::set_permissions(&sub, fs::Permissions::from_mode(0o300)).unwrap();
        let written = write_atomic(&sub.join("new.bin"), b"new");
        fs::set_permissions(&sub, fs::Permissions::from_mode(0o700)).unwrap();
        written.unwrap();
        assert_eq!(fs::read(sub.join("new.bin")).unwrap(), b"new");
    }

    /// A temporary's name is drawn fresh for every try, from nothing another
    /// user could know: not the process ID, not the clock. Another user who can
    /// create entries in the directory must not be able to make every name
    /// taken in advance.
    #[cfg(unix)]
    #[test]
    fn write_atomic_temp_names_are_unpredictable() {
        let pid = std::process::id().to_string();
        let names: Vec<_> = (0..64).map(|_| temp_name()).collect();
        for name in &names {
            let name = name.to_str().unwrap();
            assert!(name.starts_with(".tmp"), "{name}");
            assert!(!name.contains(&pid), "{name} holds the process ID");
        }
        let mut distinct = names.clone();
        distinct.sort();
        distinct.dedup();
        assert_eq!(distinct.len(), names.len(), "{names:?}");
    }

    /// The variable that tells a re-run of this test binary it is the child
    /// of one of the signal tests, and what to do.
    #[cfg(unix)]
    const SIGNAL_CHILD: &str = "PLIB_WRITE_ATOMIC_SIGNAL_CHILD";

    #[cfg(unix)]
    const SIGNALS: [libc::c_int; 4] = [libc::SIGINT, libc::SIGHUP, libc::SIGTERM, libc::SIGQUIT];

    /// The action in force for `signal`.
    #[cfg(unix)]
    fn signal_action(signal: libc::c_int) -> libc::sighandler_t {
        unsafe {
            let mut old: libc::sigaction = std::mem::zeroed();
            assert_eq!(libc::sigaction(signal, std::ptr::null(), &mut old), 0);
            old.sa_sigaction
        }
    }

    /// Run the test `test` of this binary again as a child, told `task`
    /// through [`SIGNAL_CHILD`]. Signal actions are per process, so each
    /// case has a process to itself. The child starts with the default
    /// action for the four signals -- whatever this process inherited --
    /// except `ignored`, which it starts ignoring, as under `nohup`.
    #[cfg(unix)]
    fn signal_child(test: &str, task: &str, ignored: Option<libc::c_int>) -> std::process::Output {
        use std::os::unix::process::CommandExt;
        let mut command = std::process::Command::new(std::env::current_exe().unwrap());
        command
            .args([test, "--exact", "--nocapture", "--test-threads=1"])
            .env(SIGNAL_CHILD, task);
        // SAFETY: `signal` is async-signal-safe, which is all that may run
        // between fork and exec.
        unsafe {
            command.pre_exec(move || {
                for signal in SIGNALS {
                    let action = if Some(signal) == ignored {
                        libc::SIG_IGN
                    } else {
                        libc::SIG_DFL
                    };
                    libc::signal(signal, action);
                }
                Ok(())
            });
        }
        command.output().unwrap()
    }

    /// The names in `dir`, sorted.
    #[cfg(unix)]
    fn names_in(dir: &Path) -> Vec<String> {
        let mut names: Vec<String> = fs::read_dir(dir)
            .unwrap()
            .map(|e| e.unwrap().file_name().into_string().unwrap())
            .collect();
        names.sort();
        names
    }

    /// XCU 1.4, ASYNCHRONOUS EVENTS: a utility "may catch the signal,
    /// perform some additional processing (such as deleting temporary
    /// files), restore the default signal action, and resignal itself."
    /// Killed while its temporary existed, `write_atomic` left the partial
    /// file beside the target. Now the process dies of the signal as
    /// before, at once, and leaves the target alone in its directory: with
    /// its old contents if the signal came before the rename, and the new
    /// ones after it.
    #[cfg(unix)]
    #[test]
    fn write_atomic_removes_its_temporary_when_a_signal_ends_the_process() {
        use cleanup::test_hook::{CREATED, RENAMED, SIGNAL, STAGE, WRITTEN};
        use std::os::unix::process::ExitStatusExt;
        use std::sync::atomic::Ordering::SeqCst;
        const TEST: &str =
            "io::tests::write_atomic_removes_its_temporary_when_a_signal_ends_the_process";

        if let Some(task) = std::env::var_os(SIGNAL_CHILD) {
            // The child: "<stage> <signal> <named|plain> <dir>".
            let task = task.into_string().unwrap();
            let mut words = task.splitn(4, ' ');
            let stage: i32 = words.next().unwrap().parse().unwrap();
            let signal: i32 = words.next().unwrap().parse().unwrap();
            let named = words.next().unwrap() == "named";
            let target = Path::new(words.next().unwrap()).join("target");
            // SIGQUIT's default action dumps core: not here.
            let no_core = libc::rlimit {
                rlim_cur: 0,
                rlim_max: 0,
            };
            unsafe { libc::setrlimit(libc::RLIMIT_CORE, &no_core) };
            SIGNAL.store(signal, SeqCst);
            STAGE.store(stage, SeqCst);
            let written = if named {
                write_atomic_named(&target, std::ffi::OsStr::new("named.tmp"), b"new", 0o644)
            } else {
                write_atomic(&target, b"new")
            };
            // Reached only if the signal did not end the process.
            written.unwrap();
            return;
        }

        for named in ["plain", "named"] {
            for signal in SIGNALS {
                for stage in [CREATED, WRITTEN, RENAMED] {
                    let dir = crate::tmp::tempdir().unwrap();
                    let target = dir.path().join("target");
                    fs::write(&target, b"old").unwrap();
                    let task = format!("{stage} {signal} {named} {}", dir.path().display());
                    let out = signal_child(TEST, &task, None);
                    let case = format!(
                        "{named}, signal {signal}, stage {stage}: {}",
                        String::from_utf8_lossy(&out.stderr)
                    );
                    assert_eq!(out.status.signal(), Some(signal), "{case}");
                    assert_eq!(names_in(dir.path()), ["target"], "{case}");
                    let expected: &[u8] = if stage == RENAMED { b"new" } else { b"old" };
                    assert_eq!(fs::read(&target).unwrap(), expected, "{case}");
                }
            }
        }
    }

    /// The handler is there only while a temporary is, and only for the
    /// signals that had the default action: a signal the process ignores
    /// stays ignored and the write goes through, a handler the caller
    /// installed is the one that runs and is still installed afterwards,
    /// and a write that fails puts back what it found as one that succeeds
    /// does.
    #[cfg(unix)]
    #[test]
    fn write_atomic_leaves_signal_actions_as_it_found_them() {
        use cleanup::test_hook::{SIGNAL, STAGE, WRITTEN};
        use std::sync::atomic::{AtomicBool, Ordering::SeqCst};
        const TEST: &str = "io::tests::write_atomic_leaves_signal_actions_as_it_found_them";
        static CAUGHT: AtomicBool = AtomicBool::new(false);
        extern "C" fn callers_handler(_: libc::c_int) {
            CAUGHT.store(true, SeqCst);
        }

        if let Some(task) = std::env::var_os(SIGNAL_CHILD) {
            let task = task.into_string().unwrap();
            let (kind, dir) = task.split_once(' ').unwrap();
            let target = Path::new(dir).join("target");
            let callers: extern "C" fn(libc::c_int) = callers_handler;
            let callers = callers as libc::sighandler_t;
            let mut expected = [libc::SIG_DFL; 4];
            match kind {
                // Started ignoring SIGHUP, which then arrives mid-write.
                "ignored" => {
                    expected[1] = libc::SIG_IGN;
                    SIGNAL.store(libc::SIGHUP, SeqCst);
                    STAGE.store(WRITTEN, SeqCst);
                }
                // The caller handles SIGINT, which then arrives mid-write.
                "handled" => {
                    unsafe { libc::signal(libc::SIGINT, callers) };
                    expected[0] = callers;
                    SIGNAL.store(libc::SIGINT, SeqCst);
                    STAGE.store(WRITTEN, SeqCst);
                }
                // No signal; the write fails or succeeds.
                "failed" | "succeeded" => {}
                other => panic!("{other}"),
            }
            assert_eq!(SIGNALS.map(signal_action), expected, "before");

            if kind == "failed" {
                let missing = Path::new(dir).join("no-such-dir/target");
                assert!(write_atomic(&missing, b"new").is_err());
            } else {
                write_atomic(&target, b"new").unwrap();
                assert_eq!(fs::read(&target).unwrap(), b"new");
            }
            assert_eq!(SIGNALS.map(signal_action), expected, "after");
            assert_eq!(CAUGHT.load(SeqCst), kind == "handled");
            return;
        }

        for kind in ["ignored", "handled", "failed", "succeeded"] {
            let dir = crate::tmp::tempdir().unwrap();
            fs::write(dir.path().join("target"), b"old").unwrap();
            let ignored = (kind == "ignored").then_some(libc::SIGHUP);
            let out = signal_child(TEST, &format!("{kind} {}", dir.path().display()), ignored);
            let stdout = String::from_utf8_lossy(&out.stdout);
            assert!(
                out.status.success() && stdout.contains("1 passed"),
                "{kind}: {stdout}{}",
                String::from_utf8_lossy(&out.stderr)
            );
            assert_eq!(names_in(dir.path()), ["target"], "{kind}");
        }
    }
}
