//
// Copyright (c) 2025 Jeff Garzik
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//

//! File I/O operations for vi.
//!
//! POSIX vi supports:
//! - Reading files into buffer
//! - Writing buffer to files
//! - Reading/writing ranges
//! - Alternate file tracking

use crate::buffer::Buffer;
use crate::error::{Result, ViError};
use std::fs::{self, File, OpenOptions};
use std::io::{BufWriter, Write};
use std::path::{Path, PathBuf};

/// File manager for the editor.
#[derive(Debug)]
pub struct FileManager {
    /// Current file name.
    current_file: Option<PathBuf>,
    /// Alternate file name (for Ctrl-^).
    alternate_file: Option<PathBuf>,
    /// Argument list of files.
    arg_list: Vec<PathBuf>,
    /// Current index in argument list.
    arg_index: usize,
    /// The reference is before the first file (after `-t`): the next file is
    /// the first.
    before_first: bool,
    /// Whether current file is read-only.
    readonly: bool,
    /// Whether the current pathname was changed by `:f` or `:r` since the last
    /// successful write. POSIX ex `write` rule 5 makes a write to a
    /// changed-and-existing pathname fail until forced.
    pathname_changed: bool,
}

impl Default for FileManager {
    fn default() -> Self {
        Self::new()
    }
}

impl FileManager {
    /// Create a new file manager.
    pub fn new() -> Self {
        Self {
            current_file: None,
            alternate_file: None,
            arg_list: Vec::new(),
            arg_index: 0,
            before_first: false,
            readonly: false,
            pathname_changed: false,
        }
    }

    /// True when files after the current one remain in the argument list.
    pub fn has_more_files(&self) -> bool {
        if self.before_first {
            return !self.arg_list.is_empty();
        }
        self.arg_index + 1 < self.arg_list.len()
    }

    /// True when `:f`/`:r` changed the current pathname since the last write.
    pub fn pathname_changed(&self) -> bool {
        self.pathname_changed
    }

    /// Record that `:f`/`:r` changed the current pathname (write rule 5).
    pub fn mark_pathname_changed(&mut self) {
        self.pathname_changed = true;
    }

    /// Clear the rule-5 flag after a successful write.
    pub fn clear_pathname_changed(&mut self) {
        self.pathname_changed = false;
    }

    /// Set the argument list of files.
    pub fn set_args(&mut self, args: Vec<PathBuf>) {
        self.arg_list = args;
        self.arg_index = 0;
        self.before_first = false;
    }

    /// Set the argument list with its reference before the first file, so
    /// `:n` edits the first.
    pub fn set_args_before_first(&mut self, args: Vec<PathBuf>) {
        self.set_args(args);
        self.before_first = true;
    }

    /// Get the argument list.
    pub fn args(&self) -> &[PathBuf] {
        &self.arg_list
    }

    /// Get the current argument index.
    pub fn arg_index(&self) -> usize {
        self.arg_index
    }

    /// Get the current file name.
    pub fn current_file(&self) -> Option<&Path> {
        self.current_file.as_deref()
    }

    /// Get the alternate file name.
    pub fn alternate_file(&self) -> Option<&Path> {
        self.alternate_file.as_deref()
    }

    /// Set the current file name; the old one becomes the alternate.  A
    /// new current pathname starts unchanged: `:f`, which changes it, marks
    /// it so afterwards.
    pub fn set_current_file(&mut self, path: Option<PathBuf>) {
        if let Some(current) = self.current_file.take() {
            self.alternate_file = Some(current);
        }
        self.current_file = path;
        self.pathname_changed = false;
    }

    /// Note a file argument to `:r`, `:w` or `:x` (POSIX ex, Initialization in
    /// ex and vi): it becomes the current pathname if there is none, and
    /// otherwise the alternate.  Returns whether it became the current
    /// pathname.
    pub fn note_file_argument(&mut self, path: &Path) -> bool {
        if self.current_file.is_none() {
            self.current_file = Some(path.to_path_buf());
            true
        } else {
            self.alternate_file = Some(path.to_path_buf());
            false
        }
    }

    /// Set read-only mode.
    pub fn set_readonly(&mut self, readonly: bool) {
        self.readonly = readonly;
    }

    /// Check if read-only mode.
    pub fn is_readonly(&self) -> bool {
        self.readonly
    }

    /// Switch to alternate file.
    pub fn switch_to_alternate(&mut self) -> Result<PathBuf> {
        let alt = self.alternate_file.take().ok_or(ViError::NoAlternateFile)?;

        // Swap current and alternate
        let current = self.current_file.take();
        self.current_file = Some(alt.clone());
        self.alternate_file = current;

        Ok(alt)
    }

    /// The index of the next file in the argument list -- the first, before
    /// any has been edited -- without going there: a command checks it
    /// before giving up the buffer, and only then [`Self::select`]s it.
    pub fn next_index(&self) -> Result<usize> {
        if self.arg_list.is_empty() {
            return Err(ViError::NoFileName);
        }
        if self.before_first {
            Ok(self.arg_index)
        } else if self.arg_index + 1 >= self.arg_list.len() {
            Err(ViError::InvalidCommand("No more files".to_string()))
        } else {
            Ok(self.arg_index + 1)
        }
    }

    /// The index of the previous file in the argument list.
    pub fn prev_index(&self) -> Result<usize> {
        if self.arg_list.is_empty() {
            return Err(ViError::NoFileName);
        }
        if self.arg_index == 0 || self.before_first {
            return Err(ViError::InvalidCommand("Already at first file".to_string()));
        }
        Ok(self.arg_index - 1)
    }

    /// The index of the first file in the argument list.
    pub fn rewind_index(&self) -> Result<usize> {
        if self.arg_list.is_empty() {
            return Err(ViError::NoFileName);
        }
        Ok(0)
    }

    /// Make argument `index` (from one of the `*_index` methods) the one
    /// being edited, and return its path.
    pub fn select(&mut self, index: usize) -> PathBuf {
        self.arg_index = index;
        self.before_first = false;
        self.arg_list[index].clone()
    }

    /// Go to the next file in the argument list.  Returns its path; the
    /// edit that opens it makes it the current pathname.
    pub fn next_file(&mut self) -> Result<PathBuf> {
        let i = self.next_index()?;
        Ok(self.select(i))
    }

    /// Go to the previous file in the argument list.
    pub fn prev_file(&mut self) -> Result<PathBuf> {
        let i = self.prev_index()?;
        Ok(self.select(i))
    }

    /// Go to the first file in the argument list.
    pub fn rewind(&mut self) -> Result<PathBuf> {
        let i = self.rewind_index()?;
        Ok(self.select(i))
    }

    /// Get count of remaining files.
    pub fn files_remaining(&self) -> usize {
        if self.before_first {
            self.arg_list.len()
        } else if self.arg_list.is_empty() {
            0
        } else {
            self.arg_list.len() - self.arg_index - 1
        }
    }

    /// Format args list for display.
    pub fn format_args(&self) -> String {
        let mut result = String::new();
        for (i, path) in self.arg_list.iter().enumerate() {
            let current = i == self.arg_index && !self.before_first;
            if current {
                result.push('[');
            }
            result.push_str(&crate::bytes::from_path(path));
            if current {
                result.push(']');
            }
            if i + 1 < self.arg_list.len() {
                result.push(' ');
            }
        }
        result
    }
}

/// What vi last saw of a file on disk: which file it was, and when and to
/// what size it was last changed.  A file whose stamp differs has been
/// changed, or replaced, by something other than this editor since.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct FileStamp {
    dev: u64,
    ino: u64,
    mtime: i64,
    mtime_nsec: i64,
    size: u64,
}

impl FileStamp {
    /// The stamp of an open file.  Anything but a regular file -- a
    /// device, a FIFO -- is stamped by its identity alone: its times move
    /// with every write anyone makes to it (the null device on macOS),
    /// which is no change to what was read.
    fn of(file: &File) -> std::io::Result<Self> {
        use std::os::unix::fs::MetadataExt;
        let m = file.metadata()?;
        let regular = m.file_type().is_file();
        Ok(Self {
            dev: m.dev(),
            ino: m.ino(),
            mtime: if regular { m.mtime() } else { 0 },
            mtime_nsec: if regular { m.mtime_nsec() } else { 0 },
            size: if regular { m.size() } else { 0 },
        })
    }
}

/// Open a file to read text from -- to edit, `read` or `source` -- if it
/// is one: a character or block device other than the null device is
/// refused, judged by what was opened.  A device need never end
/// (/dev/zero, /dev/urandom, a terminal), and its endless text would fill
/// memory; the null device ends at once.  A FIFO's end is up to its writer.
pub fn open_to_read(path: &Path) -> std::io::Result<File> {
    use std::os::unix::fs::FileTypeExt;
    let file = File::open(path)?;
    let meta = file.metadata()?;
    let kind = meta.file_type();
    if (kind.is_char_device() || kind.is_block_device()) && !is_null_device(&meta) {
        return Err(std::io::Error::new(
            std::io::ErrorKind::InvalidInput,
            "is a device, not read",
        ));
    }
    Ok(file)
}

/// Whether a device is the null device, under whatever name it was opened.
fn is_null_device(meta: &std::fs::Metadata) -> bool {
    use std::os::unix::fs::{FileTypeExt, MetadataExt};
    std::fs::metadata("/dev/null").is_ok_and(|null| {
        null.file_type().is_char_device()
            && meta.file_type().is_char_device()
            && null.rdev() == meta.rdev()
    })
}

/// Read a file into a buffer, with the stamp of what was read: `None` if
/// there was no file.
///
/// Only a file that is not there is a new, empty buffer. Any other failure is
/// reported: `Path::exists` is false whenever `stat` fails, so testing it
/// opened a file behind an unsearchable directory as an empty buffer.
pub fn read_file(path: &Path) -> Result<(Buffer, Option<FileStamp>)> {
    let file = match open_to_read(path) {
        Ok(file) => file,
        Err(e) if e.kind() == std::io::ErrorKind::NotFound => return Ok((Buffer::new(), None)),
        Err(e) => return Err(e.into()),
    };
    // The stamp before the read: a change made during it then shows.
    let stamp = FileStamp::of(&file)?;
    let mut lines = crate::buffer::LineReader::new(std::io::BufReader::new(file));
    let buffer = Buffer::from_lines(&mut lines);
    lines.finish()?;
    Ok((buffer, Some(stamp)))
}

/// What is to be checked of a file before it is overwritten: that it is
/// still as vi last saw it.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Expect {
    /// No check (`!`, the `writeany` option, a file other than the edit
    /// file, or one vi has no record of).
    Anything,
    /// The file as vi last read or wrote it -- `None`, no file at all.
    Stamp(Option<FileStamp>),
}

/// The outcome of a write.
#[derive(Debug, Clone, Copy)]
pub struct Written {
    /// What was written.
    pub stats: WriteStats,
    /// The file as written.
    pub stamp: FileStamp,
    /// Whether it went to a terminal, which is not a complete write (POSIX
    /// ex, ASYNCHRONOUS EVENTS).
    pub to_terminal: bool,
}

/// A write that failed: why, and the file as it stands after the attempt,
/// if the write had opened it -- changed by the attempt, so what the next
/// write is to expect.
#[derive(Debug)]
pub struct WriteFailed {
    pub error: ViError,
    pub stamp: Option<FileStamp>,
}

impl From<WriteFailed> for ViError {
    fn from(failed: WriteFailed) -> Self {
        failed.error
    }
}

/// Write buffer lines -- `lines`, or all -- to `path`, appending or
/// replacing its contents.
///
/// A file is written in place, through a symbolic link if `path` is one,
/// so its hard links, owner and permissions stay as they were.  When the
/// contents are replaced, the space for the new contents is reserved
/// first where the system can (a full file system or a file-size limit is
/// then an error with the file untouched), the new bytes go over the old
/// from the start, the file is cut to their length, and it is synced to
/// the disk: a write that returns success has the contents on the disk,
/// and any failure is an error.  With `expect` a stamp, a file that is no
/// longer as vi last saw it is not touched.
pub fn write_lines(
    buffer: &Buffer,
    path: &Path,
    lines: Option<(usize, usize)>,
    append: bool,
    expect: Expect,
) -> std::result::Result<Written, WriteFailed> {
    let (start, end) = lines.unwrap_or((1, buffer.line_count()));
    let lines = || {
        (start..=end)
            .filter_map(|n| buffer.line(n))
            .map(|l| crate::bytes::encode(l.content()))
    };
    let file =
        open_for_write(path, append, expect).map_err(|error| WriteFailed { error, stamp: None })?;
    let failed = |error: ViError| WriteFailed {
        error,
        stamp: FileStamp::of(&file).ok(),
    };
    let metadata = file.metadata().map_err(|e| failed(e.into()))?;
    let regular = metadata.file_type().is_file();
    // SAFETY: isatty on an open descriptor.
    let to_terminal = unsafe { libc::isatty(std::os::fd::AsRawFd::as_raw_fd(&file)) } == 1;

    let length: u64 = lines().map(|l| l.len() as u64 + 1).sum();
    if regular && !append {
        if let Err(e) = reserve(&file, length) {
            // A reservation that failed may still have made the file
            // longer: put it back as it was.
            if let Err(e) = file.set_len(metadata.len()) {
                return Err(failed(ViError::WriteIncomplete(
                    path.display().to_string(),
                    e,
                )));
            }
            return Err(failed(e));
        }
    }
    // From here on, a failure may leave the file part written.
    let count = (|| -> std::io::Result<usize> {
        let mut writer = BufWriter::new(&file);
        let mut count = 0;
        for line in lines() {
            writer.write_all(&line)?;
            writer.write_all(b"\n")?;
            count += 1;
        }
        writer.flush()?;
        drop(writer);
        if regular {
            if !append {
                file.set_len(length)?;
            }
            file.sync_all()?;
        }
        Ok(count)
    })()
    .map_err(|e| failed(ViError::WriteIncomplete(path.display().to_string(), e)))?;
    Ok(Written {
        stats: WriteStats {
            lines: count,
            bytes: length as usize,
        },
        stamp: FileStamp::of(&file).map_err(|e| failed(e.into()))?,
        to_terminal,
    })
}

/// Open `path` to be written, not truncated: created if it is not there,
/// positioned at its end to append.  With `expect` a stamp, an error if
/// the file is not the one vi last saw, or is there when vi saw none.
fn open_for_write(path: &Path, append: bool, expect: Expect) -> Result<File> {
    let mut options = OpenOptions::new();
    options.write(true).append(append);
    let changed = || ViError::FileChanged(path.display().to_string());
    // Set when a name is there to O_EXCL but not to a plain open: a
    // symbolic link to a file that does not exist.
    let mut dangling = false;
    loop {
        // An existing file first, so that one created here is known to
        // be new: then nothing else can have put it there.
        match options.open(path) {
            Ok(file) => {
                if let Expect::Stamp(seen) = expect {
                    if seen != Some(FileStamp::of(&file)?) {
                        return Err(changed());
                    }
                }
                return Ok(file);
            }
            Err(e) if e.kind() == std::io::ErrorKind::NotFound => {}
            Err(e) => return Err(e.into()),
        }
        if let Expect::Stamp(Some(_)) = expect {
            // The file vi read is gone: it was removed or renamed.
            return Err(changed());
        }
        if dangling {
            // Create the file the link names, through the link: the kernel
            // follows it, under its rules for links in shared directories.
            let file = options.clone().create(true).open(path)?;
            // No O_EXCL through a link, so nothing makes the file new: one
            // with something in it is not the one this open made.
            if let Expect::Stamp(None) = expect {
                if file.metadata()?.len() != 0 {
                    return Err(changed());
                }
            }
            return Ok(file);
        }
        match options.clone().create_new(true).open(path) {
            Ok(file) => return Ok(file),
            // Created by something else between the two opens, or a link
            // to nothing (O_EXCL never follows one): look again.
            Err(e) if e.kind() == std::io::ErrorKind::AlreadyExists => {
                dangling = std::fs::symlink_metadata(path).is_ok_and(|m| m.is_symlink());
            }
            Err(e) => return Err(e.into()),
        }
    }
}

/// Reserve `length` bytes of disk for `file`, so that writing that many
/// cannot run out of space part way.  Where the file system or the system
/// cannot reserve, nothing is done.
fn reserve(file: &File, length: u64) -> Result<()> {
    #[cfg(any(target_os = "linux", target_os = "android", target_os = "freebsd"))]
    {
        use std::os::fd::AsRawFd;
        let Ok(length) = libc::off_t::try_from(length) else {
            return Err(ViError::Io(std::io::ErrorKind::FileTooLarge.into()));
        };
        if length > 0 {
            let err = loop {
                // SAFETY: an open descriptor; posix_fallocate returns an
                // errno.
                match unsafe { libc::posix_fallocate(file.as_raw_fd(), 0, length) } {
                    // A signal came: it is the editor's to act on later.
                    libc::EINTR => continue,
                    err => break err,
                }
            };
            match err {
                0 => {}
                // No reservation on this file system: write without one.
                libc::EOPNOTSUPP | libc::EINVAL | libc::ENODEV | libc::ESPIPE => {}
                _ => return Err(std::io::Error::from_raw_os_error(err).into()),
            }
        }
    }
    #[cfg(not(any(target_os = "linux", target_os = "android", target_os = "freebsd")))]
    let _ = (file, length);
    Ok(())
}

/// Statistics from a write operation.
#[derive(Debug, Clone, Copy)]
pub struct WriteStats {
    /// Number of lines written.
    pub lines: usize,
    /// Number of bytes written.
    pub bytes: usize,
}

impl WriteStats {
    /// Format as a message.
    pub fn message(&self, path: &Path) -> String {
        format!(
            "\"{}\" {} lines, {} bytes",
            path.display(),
            self.lines,
            self.bytes
        )
    }
}

/// Get file information.
pub fn file_info(path: &Path) -> Result<FileInfo> {
    if !path.exists() {
        return Ok(FileInfo {
            exists: false,
            size: 0,
            readonly: false,
        });
    }

    let metadata = fs::metadata(path)?;
    let readonly = metadata.permissions().readonly();

    Ok(FileInfo {
        exists: true,
        size: metadata.len(),
        readonly,
    })
}

/// Information about a file.
#[derive(Debug, Clone, Copy)]
pub struct FileInfo {
    /// Whether the file exists.
    pub exists: bool,
    /// File size in bytes.
    pub size: u64,
    /// Whether file is read-only.
    pub readonly: bool,
}

#[cfg(test)]
mod tests {
    use super::*;
    use plib::tmp::NamedTempFile;
    use std::io::Write as IoWrite;

    /// A device's stamp is its identity alone: its times move with every
    /// write anyone makes to it (the null device on macOS), which is no
    /// change to what vi read.
    #[test]
    fn test_a_device_stamp_is_its_identity() {
        let stamp = FileStamp::of(&File::open("/dev/null").unwrap()).unwrap();
        assert_eq!((stamp.mtime, stamp.mtime_nsec, stamp.size), (0, 0, 0));
    }

    #[test]
    fn test_read_file() {
        let mut tmp = NamedTempFile::new().unwrap();
        writeln!(tmp, "line one").unwrap();
        writeln!(tmp, "line two").unwrap();
        writeln!(tmp, "line three").unwrap();

        let (buffer, stamp) = read_file(tmp.path()).unwrap();
        assert!(stamp.is_some());
        assert_eq!(buffer.line_count(), 3);
        assert_eq!(buffer.line(1).unwrap().content(), "line one");
        assert_eq!(buffer.line(2).unwrap().content(), "line two");
        assert_eq!(buffer.line(3).unwrap().content(), "line three");
    }

    #[test]
    fn test_read_file_unsearchable_dir_is_an_error() {
        use std::os::unix::fs::PermissionsExt;
        if unsafe { libc::geteuid() } == 0 {
            return; // root searches any directory
        }
        let dir = plib::tmp::tempdir().unwrap();
        let sub = dir.path().join("locked");
        fs::create_dir(&sub).unwrap();
        fs::write(sub.join("f"), "data\n").unwrap();
        fs::set_permissions(&sub, fs::Permissions::from_mode(0o000)).unwrap();
        let result = read_file(&sub.join("f"));
        fs::set_permissions(&sub, fs::Permissions::from_mode(0o700)).unwrap();
        assert!(result.is_err(), "an unreadable file must not open empty");
    }

    #[test]
    fn test_read_nonexistent_file() {
        // Reading a nonexistent file returns an empty buffer (new file case)
        let (buffer, stamp) = read_file(Path::new("/nonexistent/file/path")).unwrap();
        assert!(stamp.is_none());
        // Empty buffer has no lines yet (will get populated when editing)
        assert_eq!(buffer.line_count(), 0);
    }

    #[test]
    fn test_write_file() {
        let buffer = Buffer::from_text("hello\nworld");
        let tmp = NamedTempFile::new().unwrap();

        let stats = write_lines(&buffer, tmp.path(), None, false, Expect::Anything)
            .unwrap()
            .stats;
        assert_eq!(stats.lines, 2);

        // Read back and verify
        let (read_buffer, _) = read_file(tmp.path()).unwrap();
        assert_eq!(read_buffer.line_count(), 2);
        assert_eq!(read_buffer.line(1).unwrap().content(), "hello");
        assert_eq!(read_buffer.line(2).unwrap().content(), "world");
    }

    #[test]
    fn test_write_range() {
        let buffer = Buffer::from_text("one\ntwo\nthree\nfour");
        let tmp = NamedTempFile::new().unwrap();

        let stats = write_lines(&buffer, tmp.path(), Some((2, 3)), false, Expect::Anything)
            .unwrap()
            .stats;
        assert_eq!(stats.lines, 2);

        let (read_buffer, _) = read_file(tmp.path()).unwrap();
        assert_eq!(read_buffer.line_count(), 2);
        assert_eq!(read_buffer.line(1).unwrap().content(), "two");
        assert_eq!(read_buffer.line(2).unwrap().content(), "three");
    }

    #[test]
    fn test_write_append() {
        let buffer = Buffer::from_text("appended");
        let mut tmp = NamedTempFile::new().unwrap();
        writeln!(tmp, "existing").unwrap();

        write_lines(&buffer, tmp.path(), None, true, Expect::Anything).unwrap();

        let (read_buffer, _) = read_file(tmp.path()).unwrap();
        assert_eq!(read_buffer.line_count(), 2);
        assert_eq!(read_buffer.line(1).unwrap().content(), "existing");
        assert_eq!(read_buffer.line(2).unwrap().content(), "appended");
    }

    #[test]
    fn test_file_manager_args() {
        let mut fm = FileManager::new();
        fm.set_args(vec![
            PathBuf::from("file1.txt"),
            PathBuf::from("file2.txt"),
            PathBuf::from("file3.txt"),
        ]);

        assert_eq!(fm.arg_index(), 0);
        assert_eq!(fm.files_remaining(), 2);

        let next = fm.next_file().unwrap();
        assert_eq!(next, PathBuf::from("file2.txt"));
        assert_eq!(fm.arg_index(), 1);

        let prev = fm.prev_file().unwrap();
        assert_eq!(prev, PathBuf::from("file1.txt"));
        assert_eq!(fm.arg_index(), 0);
    }

    #[test]
    fn test_file_manager_alternate() {
        let mut fm = FileManager::new();
        fm.set_current_file(Some(PathBuf::from("file1.txt")));
        fm.set_current_file(Some(PathBuf::from("file2.txt")));

        assert_eq!(fm.current_file(), Some(Path::new("file2.txt")));
        assert_eq!(fm.alternate_file(), Some(Path::new("file1.txt")));

        let alt = fm.switch_to_alternate().unwrap();
        assert_eq!(alt, PathBuf::from("file1.txt"));
        assert_eq!(fm.current_file(), Some(Path::new("file1.txt")));
        assert_eq!(fm.alternate_file(), Some(Path::new("file2.txt")));
    }

    #[test]
    fn test_file_info_exists() {
        let tmp = NamedTempFile::new().unwrap();
        let info = file_info(tmp.path()).unwrap();
        assert!(info.exists);
    }

    #[test]
    fn test_file_info_not_exists() {
        let info = file_info(Path::new("/nonexistent")).unwrap();
        assert!(!info.exists);
    }

    #[test]
    fn test_format_args() {
        let mut fm = FileManager::new();
        fm.set_args(vec![
            PathBuf::from("a.txt"),
            PathBuf::from("b.txt"),
            PathBuf::from("c.txt"),
        ]);

        assert_eq!(fm.format_args(), "[a.txt] b.txt c.txt");

        fm.next_file().unwrap();
        assert_eq!(fm.format_args(), "a.txt [b.txt] c.txt");
    }
}
