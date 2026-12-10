//
// Copyright (c) 2024-2026 Hemi Labs, Inc.
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//

use std::io::{self, Read, Write};
use std::path::{Path, PathBuf};

use clap::Parser;
use gettextrs::gettext;

#[derive(Parser)]
#[command(version, about = gettext("cat - concatenate and print files"))]
struct Args {
    #[arg(
        short,
        long,
        help = gettext("Write each piece of input as soon as it is read")
    )]
    unbuffered: bool,

    #[arg(short = 'v', long = "show-nonprinting", help = gettext("Show nonprinting characters as ^X and M-X, except tab and newline"))]
    show_nonprinting: bool,

    #[arg(short = 'e', help = gettext("Same as -v, and mark the end of each line with $"))]
    show_ends: bool,

    #[arg(help = gettext("Files to read as input. Use '-' or no-args for stdin"))]
    files: Vec<PathBuf>,
}

/// Bytes read and written at a time: GNU cat's size, large enough that the
/// per-call cost of a read and a write is lost in the copying.
const COPY_BUFSZ: usize = 128 * 1024;

/// How bytes are written out.
#[derive(Clone, Copy)]
struct Render {
    /// `-v`: nonprinting bytes as `^X`, `^?` and `M-X`.
    nonprinting: bool,
    /// `-e`: a `$` before each newline.
    ends: bool,
    /// `-u`: each piece written as soon as it is read.
    unbuffered: bool,
}

impl Render {
    /// The bytes are written as they are read.
    fn is_plain(self) -> bool {
        !self.nonprinting && !self.ends
    }
}

/// Bytes asked of one sendfile or splice call. Nothing is staged in this
/// process, so a call can move far more than [`COPY_BUFSZ`].
#[cfg(any(target_os = "linux", target_os = "android"))]
const KERNEL_COPY_CHUNK: usize = 1 << 20;

/// Copy the rest of `file` to standard output inside the kernel, where Linux
/// can: sendfile from a regular file, splice from a pipe. Returns whether the
/// whole of `file` was copied that way.
///
/// `false` hands the rest to the read/write loop: when neither call applies,
/// when one is refused (a terminal takes no splice), and on any error. A
/// failed call moves no bytes and leaves the offsets where they were, so the
/// loop starts exactly where this stopped, and meets a real error again on
/// the side it belongs to -- a read error naming the operand, a write error
/// standard output. One call cannot tell which of its two ends failed.
///
/// Not used for `-u`, which asks for each piece to be written as it is read.
#[cfg(any(target_os = "linux", target_os = "android"))]
fn kernel_copy(file: &Input) -> bool {
    use std::os::fd::{AsFd, AsRawFd};

    let input = match file {
        Input::File(f) => f.as_fd(),
        // The lock's buffer is always empty here: every read through it asks
        // for COPY_BUFSZ bytes, more than its capacity, which bypasses it.
        Input::Stdin(s) => s.as_fd(),
    };
    let Some(st) = fstat(input) else {
        return false;
    };
    let (regular, fifo) = (is_regular(&st), st.st_mode & libc::S_IFMT == libc::S_IFIFO);
    let (in_fd, out_fd) = (input.as_raw_fd(), io::stdout().as_fd().as_raw_fd());
    loop {
        // SAFETY: both descriptors are open for the duration of the call; a
        // null offset means each file's own offset is used and advanced.
        let moved = unsafe {
            if regular {
                libc::sendfile(out_fd, in_fd, std::ptr::null_mut(), KERNEL_COPY_CHUNK)
            } else if fifo {
                libc::splice(
                    in_fd,
                    std::ptr::null_mut(),
                    out_fd,
                    std::ptr::null_mut(),
                    KERNEL_COPY_CHUNK,
                    0,
                )
            } else {
                return false;
            }
        };
        match moved {
            0 => return true,
            n if n > 0 => continue,
            _ if io::Error::last_os_error().kind() == io::ErrorKind::Interrupted => continue,
            _ => return false,
        }
    }
}

/// Append the `-v` form of `byte` to `out`, as GNU and BSD cat write it: a
/// byte above 127 is `M-` and the form of the byte 128 below it, a control
/// character is `^` and the character 64 above it, DEL is `^?`. Tab and
/// newline, below 128, are written as they are.
fn push_visible(out: &mut Vec<u8>, byte: u8) {
    let low = if byte >= 0x80 {
        out.extend_from_slice(b"M-");
        byte - 0x80
    } else {
        byte
    };
    match low {
        b'\t' | b'\n' if byte < 0x80 => out.push(low),
        0x00..=0x1f => out.extend_from_slice(&[b'^', low + 0x40]),
        0x7f => out.extend_from_slice(b"^?"),
        _ => out.push(low),
    }
}

/// The bytes `data` is written as under `render`, appended to `out`.
fn render_into(out: &mut Vec<u8>, data: &[u8], render: Render) {
    for &byte in data {
        if byte == b'\n' && render.ends {
            out.push(b'$');
        }
        if render.nonprinting {
            push_visible(out, byte);
        } else {
            out.push(byte);
        }
    }
}

/// An open input operand: a file, or standard input for `-`. Concrete
/// rather than a `Box<dyn Read>`, so its descriptor can be compared with
/// standard output's.
enum Input {
    File(std::fs::File),
    Stdin(io::StdinLock<'static>),
}

impl Read for Input {
    fn read(&mut self, buf: &mut [u8]) -> io::Result<usize> {
        match self {
            Input::File(f) => f.read(buf),
            Input::Stdin(s) => s.read(buf),
        }
    }
}

/// Open `pathname`, or take standard input for `-`. Standard input is never
/// closed and reopened, so each `-` continues where the last one stopped.
fn input_stream(pathname: &Path) -> io::Result<Input> {
    if pathname.as_os_str() == "-" {
        Ok(Input::Stdin(io::stdin().lock()))
    } else {
        std::fs::File::open(pathname).map(Input::File)
    }
}

/// Why an operand was not copied in full. Both are diagnosed where they
/// happen: an input failure names the operand, an output failure standard
/// output.
enum Failure {
    /// The operand could not be opened or read; the next one is still tried.
    Input,
    /// Standard output failed; nothing more can be written.
    Output,
}

/// `fstat` of `fd`, which takes no descriptor of its own: a duplicate to
/// read the metadata from could fail at the descriptor limit, and the check
/// that needs the answer would then be skipped.
#[cfg(unix)]
fn fstat(fd: std::os::fd::BorrowedFd<'_>) -> Option<libc::stat> {
    use std::os::fd::AsRawFd;
    let mut st = std::mem::MaybeUninit::<libc::stat>::uninit();
    // SAFETY: `fd` is open for the duration of the call, and fstat fills
    // `st` when it returns 0.
    (unsafe { libc::fstat(fd.as_raw_fd(), st.as_mut_ptr()) } == 0)
        .then(|| unsafe { st.assume_init() })
}

/// Whether `st` describes a regular file.
#[cfg(unix)]
fn is_regular(st: &libc::stat) -> bool {
    st.st_mode & libc::S_IFMT == libc::S_IFREG
}

/// The device and inode of standard output, when it is a regular file: the
/// one kind of output an input can be copied onto.
#[cfg(unix)]
fn regular_stdout_id() -> Option<(u64, u64)> {
    use std::os::fd::AsFd;
    let st = fstat(io::stdout().as_fd())?;
    #[allow(clippy::unnecessary_cast)] // dev_t and ino_t vary by platform
    is_regular(&st).then_some((st.st_dev as u64, st.st_ino as u64))
}

/// Whether `fd`, an input, is the regular file standard output is, with
/// bytes left to read. POSIX STDOUT lets cat "treat this as an error": the
/// copy would append the file to itself without end. An input already at its
/// end -- `cat f > f`, where the shell emptied f -- has nothing to copy and is
/// no error, as in GNU cat.
#[cfg(unix)]
fn is_unread_output(fd: std::os::fd::BorrowedFd<'_>, stdout_id: Option<(u64, u64)>) -> bool {
    use std::os::fd::AsRawFd;
    let (Some(out), Some(st)) = (stdout_id, fstat(fd)) else {
        return false;
    };
    #[allow(clippy::unnecessary_cast)] // dev_t and ino_t vary by platform
    let same = (st.st_dev as u64, st.st_ino as u64) == out;
    // SAFETY: lseek on an open descriptor; SEEK_CUR by 0 only reads the
    // offset.
    let pos = unsafe { libc::lseek(fd.as_raw_fd(), 0, libc::SEEK_CUR) };
    same && pos >= 0 && pos < st.st_size
}

/// Copy one input file to standard output; `stdout_id` is
/// [`regular_stdout_id`].
fn cat_file(pathname: &Path, render: Render, stdout_id: Option<(u64, u64)>) -> Result<(), Failure> {
    let mut file = match input_stream(pathname) {
        Ok(f) => f,
        Err(e) => {
            plib::diag::error_path(pathname, &plib::diag::io_error_text(&e));
            return Err(Failure::Input);
        }
    };
    #[cfg(unix)]
    {
        use std::os::fd::AsFd;
        let unread_output = match &file {
            Input::File(f) => is_unread_output(f.as_fd(), stdout_id),
            Input::Stdin(s) => is_unread_output(s.as_fd(), stdout_id),
        };
        if unread_output {
            plib::diag::error_path(pathname, &gettext("input file is output file"));
            return Err(Failure::Input);
        }
    }
    #[cfg(not(unix))]
    let _ = stdout_id;
    // -u asks for each piece to be written as soon as it is read.
    let copy_in_kernel = render.is_plain() && !render.unbuffered;
    #[cfg(not(any(target_os = "linux", target_os = "android")))]
    let _ = copy_in_kernel;
    #[cfg(any(target_os = "linux", target_os = "android"))]
    if copy_in_kernel {
        // Anything still in standard output's buffer goes first, or the kernel
        // copy would overtake it.
        if let Err(e) = io::stdout().flush() {
            plib::diag::write_error(&e);
            return Err(Failure::Output);
        }
        if kernel_copy(&file) {
            return Ok(());
        }
    }

    let mut buffer = vec![0; COPY_BUFSZ];
    let stdout = io::stdout();
    let mut handle = stdout.lock();
    let mut rendered = Vec::new();

    loop {
        let n_read = match file.read(&mut buffer[..]) {
            Ok(0) => break,
            Ok(n) => n,
            Err(e) if e.kind() == io::ErrorKind::Interrupted => continue,
            Err(e) => {
                plib::diag::error_path(pathname, &plib::diag::io_error_text(&e));
                return Err(Failure::Input);
            }
        };

        let data = if render.is_plain() {
            &buffer[0..n_read]
        } else {
            rendered.clear();
            render_into(&mut rendered, &buffer[0..n_read], render);
            &rendered[..]
        };

        // One write per read, flushed at once: stdout is line-buffered, and a
        // chunk with no <newline> left in the buffer would otherwise reach the
        // device only at exit, where a write error is lost. It is also what
        // -u asks for.
        if let Err(e) = handle.write_all(data).and_then(|()| handle.flush()) {
            plib::diag::write_error(&e);
            return Err(Failure::Output);
        }
    }

    Ok(())
}

fn main() -> Result<(), Box<dyn std::error::Error>> {
    plib::diag::init_locale("cat");

    let mut args = plib::optarg::parse::<Args>();

    // if no file args, read from stdin
    if args.files.is_empty() {
        args.files.push(PathBuf::from("-"));
    }

    let render = Render {
        nonprinting: args.show_nonprinting || args.show_ends,
        ends: args.show_ends,
        unbuffered: args.unbuffered,
    };

    #[cfg(unix)]
    let stdout_id = regular_stdout_id();
    #[cfg(not(unix))]
    let stdout_id = None;

    let mut exit_code = 0;

    for filename in &args.files {
        match cat_file(filename, render, stdout_id) {
            Ok(()) => {}
            Err(Failure::Input) => exit_code = 1,
            // Writing the rest would only repeat the diagnostic, or append
            // later files after a hole if the device recovered.
            Err(Failure::Output) => std::process::exit(1),
        }
    }

    std::process::exit(exit_code)
}
