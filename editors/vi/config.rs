//
// Copyright (c) 2026 Jeff Garzik
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//

//! Startup configuration helpers.
//!
//! This module contains functions for validating and loading .exrc
//! configuration files per POSIX security requirements.

use std::fs;
use std::io::{self, Read};
use std::os::unix::fs::{MetadataExt, OpenOptionsExt};
use std::path::Path;

/// Check if a path refers to the same file as $HOME/.exrc using inode/device comparison.
pub fn is_same_file_as_home_exrc(path: &str) -> bool {
    let home = match std::env::var("HOME") {
        Ok(h) if !h.is_empty() => h,
        _ => return false,
    };

    let home_exrc = format!("{}/.exrc", home);
    let meta_home = match fs::metadata(&home_exrc) {
        Ok(m) => m,
        Err(_) => return false,
    };
    let meta_local = match fs::metadata(Path::new(path)) {
        Ok(m) => m,
        Err(_) => return false,
    };

    meta_home.dev() == meta_local.dev() && meta_home.ino() == meta_local.ino()
}

/// Open an .exrc file race-free, validate safety, and return its content.
///
/// The file is opened, through any symbolic link, and judged by fstat of
/// what was opened, so what is checked is what is read.  O_NONBLOCK keeps a
/// FIFO from blocking the open; it is no regular file, and not read.  Per
/// POSIX the file must be:
/// - A regular file
/// - Owned by the real user ID, or the process has appropriate privileges
/// - Not writable by group or others
///
/// Returns `Ok(None)` when the file does not exist, or is not a regular
/// file.  One that exists but is not read for ownership or permission
/// reasons is an error (POSIX ex, Initialization in ex and vi), as is one
/// that cannot be read.
pub fn read_safe_exrc(path: &str) -> io::Result<Option<String>> {
    let mut file = match fs::OpenOptions::new()
        .read(true)
        .custom_flags(libc::O_NONBLOCK)
        .open(path)
    {
        Ok(f) => f,
        Err(e) if e.kind() == io::ErrorKind::NotFound => return Ok(None),
        Err(e) => return Err(e),
    };

    let metadata = file.metadata()?;

    // Must be a regular file
    if !metadata.file_type().is_file() {
        return Ok(None);
    }

    // SAFETY: getuid and geteuid cannot fail and touch no memory.
    let (real, effective) = unsafe { (libc::getuid(), libc::geteuid()) };
    if !owner_ok(metadata.uid(), real, effective) {
        return Err(refused("is not owned by you"));
    }

    // Check permissions: not writable by group or others
    let mode = metadata.mode();
    if (mode & 0o022) != 0 {
        return Err(refused("is writable by group or others"));
    }

    // Bytes, escaped as editor text where they are not UTF-8, as for every
    // ex command.
    let mut content = Vec::new();
    file.read_to_end(&mut content)?;
    Ok(Some(crate::bytes::decode(&content)))
}

/// Whether an `.exrc` owned by `owner` may be read: it is the real user's,
/// or the process has appropriate privileges -- an effective user ID of 0
/// -- so that a user who has taken on privileges still reads the `.exrc`
/// in their home directory.
fn owner_ok(owner: libc::uid_t, real: libc::uid_t, effective: libc::uid_t) -> bool {
    owner == real || effective == 0
}

/// The error for an `.exrc` not read for an ownership or permission reason.
fn refused(why: &str) -> io::Error {
    io::Error::new(io::ErrorKind::PermissionDenied, format!("{why}: not read"))
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::os::unix::fs::PermissionsExt;

    fn write_mode(path: &std::path::Path, content: &str, mode: u32) {
        fs::write(path, content).unwrap();
        fs::set_permissions(path, fs::Permissions::from_mode(mode)).unwrap();
    }

    #[test]
    fn test_read_safe_exrc_ok() {
        let dir = plib::tmp::tempdir().unwrap();
        let p = dir.path().join(".exrc");
        write_mode(&p, "set number\n", 0o600);
        assert_eq!(
            read_safe_exrc(p.to_str().unwrap()).unwrap(),
            Some("set number\n".to_string())
        );
    }

    /// An `.exrc` that exists but is not read for ownership or permission
    /// reasons is an error (POSIX ex, Initialization in ex and vi), and
    /// says why.
    fn assert_refused(p: &std::path::Path, why: &str) {
        match read_safe_exrc(p.to_str().unwrap()) {
            Err(e) => assert!(e.to_string().contains(why), "{e}"),
            r => panic!("expected an error saying {why:?}, got {r:?}"),
        }
    }

    #[test]
    fn test_read_safe_exrc_group_writable_is_an_error() {
        let dir = plib::tmp::tempdir().unwrap();
        let p = dir.path().join(".exrc");
        write_mode(&p, "set number\n", 0o620);
        assert_refused(&p, "writable");
    }

    #[test]
    fn test_read_safe_exrc_other_writable_is_an_error() {
        let dir = plib::tmp::tempdir().unwrap();
        let p = dir.path().join(".exrc");
        write_mode(&p, "set number\n", 0o602);
        assert_refused(&p, "writable");
    }

    /// A symbolic link is followed: what it names is judged and read.
    #[test]
    fn test_read_safe_exrc_follows_a_symlink() {
        let dir = plib::tmp::tempdir().unwrap();
        let target = dir.path().join("target");
        write_mode(&target, "set number\n", 0o600);
        let p = dir.path().join(".exrc");
        std::os::unix::fs::symlink(&target, &p).unwrap();
        assert_eq!(
            read_safe_exrc(p.to_str().unwrap()).unwrap(),
            Some("set number\n".to_string())
        );
        // ...and what it names is judged: here, writable by others.
        fs::set_permissions(&target, fs::Permissions::from_mode(0o602)).unwrap();
        assert_refused(&p, "writable");
    }

    /// A FIFO is not a regular file: not read, and the open does not wait
    /// for a writer.
    #[test]
    fn test_read_safe_exrc_fifo_is_skipped() {
        let dir = plib::tmp::tempdir().unwrap();
        let p = dir.path().join(".exrc");
        let c = std::ffi::CString::new(p.to_str().unwrap()).unwrap();
        // SAFETY: c is a valid NUL-terminated path.
        assert_eq!(unsafe { libc::mkfifo(c.as_ptr(), 0o600) }, 0);
        assert_eq!(read_safe_exrc(p.to_str().unwrap()).unwrap(), None);
    }

    /// The real user's file, or any with appropriate privileges.
    #[test]
    fn test_owner_ok() {
        assert!(owner_ok(1000, 1000, 1000));
        assert!(!owner_ok(1001, 1000, 1000));
        assert!(owner_ok(1001, 1000, 0));
        assert!(owner_ok(1001, 0, 0));
    }

    #[test]
    fn test_read_safe_exrc_unreadable_is_err() {
        // An .exrc that exists but cannot be read must be distinguishable from
        // one that is absent or was deliberately skipped for safety --
        // otherwise a mis-permissioned config is silently ignored.
        //
        // Skipped as root, which can read a mode-000 file regardless.
        if unsafe { libc::getuid() } == 0 {
            return;
        }
        let dir = plib::tmp::tempdir().unwrap();
        let p = dir.path().join(".exrc");
        write_mode(&p, "set number\n", 0o000);
        let r = read_safe_exrc(p.to_str().unwrap());
        assert!(
            r.is_err(),
            "exists-but-unreadable must be an error, got {:?}",
            r
        );
    }

    #[test]
    fn test_read_safe_exrc_missing_is_none() {
        let dir = plib::tmp::tempdir().unwrap();
        let p = dir.path().join("does-not-exist");
        assert_eq!(read_safe_exrc(p.to_str().unwrap()).unwrap(), None);
    }
}
