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
/// Opens with O_NOFOLLOW to prevent symlink attacks, then validates via
/// fstat on the open handle (no TOCTOU window). Per POSIX, the file must be:
/// - A regular file (not a symlink, device, etc.)
/// - Owned by the real user ID (or process has appropriate privileges)
/// - Not writable by group or others
///
/// Returns `Ok(None)` when the file does not exist, or is not a regular
/// file.  One that exists but is not read for ownership or permission
/// reasons -- the checks above, a symbolic link included -- is an error
/// (POSIX ex, Initialization in ex and vi), as is one that cannot be read.
pub fn read_safe_exrc(path: &str) -> io::Result<Option<String>> {
    let mut file = match fs::OpenOptions::new()
        .read(true)
        .custom_flags(libc::O_NOFOLLOW)
        .open(path)
    {
        Ok(f) => f,
        Err(e) if e.kind() == io::ErrorKind::NotFound => return Ok(None),
        // O_NOFOLLOW refuses a symbolic link: not read for a permission
        // reason.
        Err(e) if e.raw_os_error() == Some(libc::ELOOP) => {
            return Err(refused("is a symbolic link"));
        }
        Err(e) => return Err(e),
    };

    let metadata = file.metadata()?;

    // Must be a regular file
    if !metadata.file_type().is_file() {
        return Ok(None);
    }

    // Check ownership: must be owned by real user ID
    let real_uid = unsafe { libc::getuid() };
    if metadata.uid() != real_uid {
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

    #[test]
    fn test_read_safe_exrc_symlink_is_an_error() {
        let dir = plib::tmp::tempdir().unwrap();
        let target = dir.path().join("target");
        write_mode(&target, "set number\n", 0o600);
        let p = dir.path().join(".exrc");
        std::os::unix::fs::symlink(&target, &p).unwrap();
        assert_refused(&p, "symbolic link");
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
