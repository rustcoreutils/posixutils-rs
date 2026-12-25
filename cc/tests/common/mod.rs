//
// Copyright (c) 2025-2026 Jeff Garzik
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//
// Common test utilities for c17 integration tests
//

pub mod asm_probe;
pub mod diag_check;

use plib::testing::run_test_base;
use plib::tmp::NamedTempFile;
use std::io::Write;
use std::path::PathBuf;
use std::process::Command;
use std::time::{Duration, Instant};

/// Shared named-subtest C harness header for new multi-case integration tests.
pub const C_TEST_HARNESS_H: &str = include_str!("c_harness.h");

/// Default deadline for a single `c17` driver/compile invocation.
const DEFAULT_COMPILE_TIMEOUT: Duration = Duration::from_secs(120);
/// Default deadline for running a compiled test binary.
const DEFAULT_RUN_TIMEOUT: Duration = Duration::from_secs(60);

/// Typed result of compiling, linking, and running a test program.
///
/// Replaces the ambiguous `-1` sentinel that previously conflated compiler
/// rejection, linker failure, signal death, and exit code 255.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Outcome {
    /// Compiler rejected the translation unit before producing an executable.
    Rejected(String),
    /// Compilation succeeded, but assembling or linking failed.
    LinkFailed(String),
    /// Executable ran and exited normally with the given status code.
    Exited(i32),
    /// Executable was terminated by a signal (Unix signal number, or -1 on non-Unix).
    Signaled(i32),
    /// Either compilation or execution exceeded its deadline.
    TimedOut,
}

impl Outcome {
    /// Whether the build succeeded and the program exited with status 0.
    pub fn is_ok(&self) -> bool {
        matches!(self, Outcome::Exited(0))
    }
}

// ============================================================================
// Compile Matrix Configuration
// ============================================================================

/// Full compile matrix (enabled with --features test_matrix).
#[cfg(feature = "test_matrix")]
pub const COMPILE_MATRIX: &[(&str, &[&str])] = &[
    ("O0", &["-O0"]),
    ("debug", &["-g"]),
    ("O1", &["-O1"]),
    ("O2", &["-O2"]),
    ("debug_opt", &["-g", "-O2"]),
];

/// Default compile matrix: -O0 (default compiler mode) and -O2 (distribution
/// optimization level), so every runtime test exercises both unoptimized and
/// fully optimized codegen.
#[cfg(not(feature = "test_matrix"))]
pub const COMPILE_MATRIX: &[(&str, &[&str])] = &[("O0", &["-O0"]), ("O2", &["-O2"])];

// ============================================================================
// File Path Utilities
// ============================================================================

/// A private directory for one build's outputs, removed with them when
/// dropped -- a panic included.
///
/// An executable goes here rather than into a `NamedTempFile`: the handle a
/// temp file keeps open makes the linked binary "Text file busy" when it is
/// executed. A directory holds no handle.
pub fn work_dir(name: &str) -> plib::tmp::TempDir {
    plib::tmp::Builder::new()
        .prefix(&format!("c17_{}_", name))
        .tempdir()
        .expect("failed to create work dir")
}

/// Create a temporary C file with the given content
/// Returns NamedTempFile which auto-deletes on drop
pub fn create_c_file(name: &str, content: &str) -> NamedTempFile {
    let mut file = plib::tmp::Builder::new()
        .prefix(&format!("c17_test_{}_", name))
        .suffix(".c")
        .tempfile()
        .expect("failed to create temp file");
    file.write_all(content.as_bytes())
        .expect("failed to write test file");
    file
}

/// Create a private scratch directory containing a single C source file `name`.
pub fn scratch(name: &str, src: &str) -> (plib::tmp::TempDir, PathBuf) {
    let dir = work_dir(name.trim_end_matches(".c"));
    let path = dir.path().join(name);
    std::fs::write(&path, src).expect("failed to write scratch source");
    (dir, path)
}

/// Run `c17` with `args`, killing it if it does not finish within `timeout`.
/// Stdout and stderr go to scratch files so large output can never deadlock a pipe.
fn run_c17_bounded(args: &[String], timeout: Duration) -> (C17Run, bool) {
    let dir = work_dir("c17_run");
    let out_path = dir.path().join("stdout");
    let err_path = dir.path().join("stderr");
    let out_file = std::fs::File::create(&out_path).expect("create stdout capture");
    let err_file = std::fs::File::create(&err_path).expect("create stderr capture");

    let mut child = Command::new(plib::testing::get_binary_path("c17"))
        .args(args)
        .env("LC_ALL", "C")
        .stdin(std::process::Stdio::null())
        .stdout(out_file)
        .stderr(err_file)
        .spawn()
        .expect("spawn c17");

    let deadline = Instant::now() + timeout;
    let status = loop {
        if let Some(status) = child.try_wait().expect("wait for c17") {
            break Some(status);
        }
        if Instant::now() >= deadline {
            let _ = child.kill();
            let _ = child.wait();
            break None;
        }
        std::thread::sleep(Duration::from_millis(5));
    };

    let stdout = std::fs::read(&out_path)
        .map(|b| String::from_utf8_lossy(&b).into_owned())
        .unwrap_or_default();
    let stderr = std::fs::read(&err_path)
        .map(|b| String::from_utf8_lossy(&b).into_owned())
        .unwrap_or_default();
    match status {
        Some(st) => (
            C17Run {
                stdout,
                stderr,
                success: st.success(),
            },
            false,
        ),
        None => (
            C17Run {
                stdout,
                stderr,
                success: false,
            },
            true,
        ),
    }
}

/// Classify a finished child process `Output` into `Outcome::Exited` or
/// `Outcome::Signaled`.
fn output_to_outcome(out: &std::process::Output) -> Outcome {
    if let Some(code) = out.status.code() {
        return Outcome::Exited(code);
    }
    #[cfg(unix)]
    {
        use std::os::unix::process::ExitStatusExt;
        Outcome::Signaled(out.status.signal().unwrap_or(-1))
    }
    #[cfg(not(unix))]
    {
        Outcome::Signaled(-1)
    }
}

/// Internal helper returning `(Outcome, stdout, stderr)` so callers such as
/// [`run_named_c_suite`] can display child diagnostics on failure.
fn build_and_run_captured(
    name: &str,
    content: &str,
    extra_opts: &[String],
) -> (Outcome, String, String) {
    let c_file = create_c_file(name, content);
    let c_path = c_file.path().to_path_buf();
    let work = work_dir(name);
    let exe_path = work.path().join("exe");

    let mut args = vec!["-o".to_string(), exe_path.to_string_lossy().to_string()];
    args.push(c_path.to_string_lossy().to_string());
    args.extend(extra_opts.iter().cloned());

    let (build, timed_out) = run_c17_bounded(&args, DEFAULT_COMPILE_TIMEOUT);
    if timed_out {
        return (Outcome::TimedOut, build.stdout, build.stderr);
    }
    if !build.success {
        let is_link = build.stderr.contains("c17: linker failed")
            || build.stderr.contains("assembler failed");
        let outcome = if is_link {
            Outcome::LinkFailed(build.stderr.clone())
        } else {
            Outcome::Rejected(build.stderr.clone())
        };
        return (outcome, build.stdout, build.stderr);
    }

    let mut cmd = Command::new(&exe_path);
    match try_run_cmd_with_timeout(&mut cmd, DEFAULT_RUN_TIMEOUT) {
        Some(out) => (
            output_to_outcome(&out),
            String::from_utf8_lossy(&out.stdout).into_owned(),
            String::from_utf8_lossy(&out.stderr).into_owned(),
        ),
        None => (Outcome::TimedOut, String::new(), String::new()),
    }
}

/// Compile, link, and run `content` with `extra_opts` under a bounded deadline,
/// returning a typed [`Outcome`] distinguishing compile errors, link failures,
/// normal exits, signals, and timeouts.
pub fn build_and_run(name: &str, content: &str, extra_opts: &[String]) -> Outcome {
    build_and_run_captured(name, content, extra_opts).0
}

/// Run a multi-subtest C suite using [`C_TEST_HARNESS_H`] across all
/// [`COMPILE_MATRIX`] configurations; prints the failing subtest name(s) and
/// child stdout/stderr on error.
#[track_caller]
pub fn run_named_c_suite(name: &str, body: &str) {
    let src = format!("{C_TEST_HARNESS_H}\n{body}");
    for (config_name, matrix_flags) in COMPILE_MATRIX {
        let flags: Vec<String> = matrix_flags.iter().map(|s| s.to_string()).collect();
        let (outcome, stdout, stderr) = build_and_run_captured(name, &src, &flags);
        assert!(
            outcome.is_ok(),
            "named C suite '{name}' failed under [{config_name}]: {outcome:?}\nstdout:\n{stdout}\nstderr:\n{stderr}"
        );
    }
    if ref_cc_enabled() {
        verify_with_host_ref_cc(name, &src, &[]);
    }
}

fn ref_cc_enabled() -> bool {
    std::env::var_os("C17_TEST_REF_CC").is_some_and(|v| !v.is_empty() && v != "0")
}

/// Opt-in host-compiler differential verification (`C17_TEST_REF_CC=1`):
/// verifies that a self-checking C runtime test also builds and exits 0 under
/// `HOST_CC -O2`.
fn verify_with_host_ref_cc(name: &str, content: &str, extra_opts: &[String]) {
    let work = work_dir(&format!("{name}_ref"));
    let c_path = work.path().join(format!("{name}.c"));
    let exe_path = work.path().join("ref_exe");
    std::fs::write(&c_path, content).expect("write ref source");

    let mut cmd = Command::new(HOST_CC);
    cmd.args(HOST_CC_BASELINE)
        .args(["-O2", "-w", "-o"])
        .arg(&exe_path)
        .arg(&c_path);
    // Forward link libraries, preprocessor flags (both joined and separated),
    // and semantic `-f` flags so HOST_CC compiles with matching semantics.
    let mut it = extra_opts.iter();
    while let Some(opt) = it.next() {
        if matches!(opt.as_str(), "-D" | "-U" | "-I" | "-L" | "-l" | "-include") {
            cmd.arg(opt);
            if let Some(val) = it.next() {
                cmd.arg(val);
            }
        } else if opt.starts_with("-l")
            || opt.starts_with("-L")
            || opt.starts_with("-D")
            || opt.starts_with("-U")
            || opt.starts_with("-I")
            || opt.starts_with("-fstrict-flex-arrays")
            || matches!(
                opt.as_str(),
                "-pthread"
                    | "-fpermissive"
                    | "-fgnu89-inline"
                    | "-funsigned-char"
                    | "-fsigned-char"
                    | "-fno-unsigned-char"
                    | "-fno-signed-char"
                    | "-fshort-wchar"
                    | "-fwrapv"
                    | "-fcommon"
                    | "-fno-common"
                    | "-fmath-errno"
                    | "-fno-math-errno"
                    | "-frounding-math"
                    | "-fno-trapping-math"
            )
        {
            cmd.arg(opt);
        }
    }
    let build = cmd.output().expect("run host reference compiler");
    assert!(
        build.status.success(),
        "C17_TEST_REF_CC: {HOST_CC} failed to build '{name}':\n{}",
        String::from_utf8_lossy(&build.stderr)
    );
    let run = run_cmd_with_timeout(
        &mut Command::new(&exe_path),
        DEFAULT_RUN_TIMEOUT,
        name,
        "ref-cc",
    );
    assert_eq!(
        run.status.code(),
        Some(0),
        "C17_TEST_REF_CC: {HOST_CC} binary for '{name}' exited {:?}:\n{}{}",
        run.status.code(),
        String::from_utf8_lossy(&run.stdout),
        String::from_utf8_lossy(&run.stderr)
    );
}

// ============================================================================
// Matrix-aware Compile and Run (main API)
// ============================================================================

/// Internal: Compile and run with a single specific configuration (no matrix loop)
fn compile_and_run_single(
    name: &str,
    content: &str,
    extra_opts: &[String],
    config_name: &str,
) -> i32 {
    let c_file = create_c_file(name, content);
    let c_path = c_file.path().to_path_buf();

    let work = work_dir(name);
    let exe_path = work.path().join("exe");

    // The source operand goes before `extra_opts`, because those may contain
    // `-l` and a library is searched where its name is encountered — naming it
    // ahead of the object that references it resolves nothing. This is the
    // ordinary `c17 prog.c -lm` shape.
    let mut args = vec!["-o".to_string(), exe_path.to_string_lossy().to_string()];
    args.push(c_path.to_string_lossy().to_string());
    args.extend(extra_opts.iter().cloned());

    let (output, timed_out) = run_c17_bounded(&args, DEFAULT_COMPILE_TIMEOUT);
    if timed_out {
        panic!(
            "c17 compilation timed out after {}s for {} [config: {}]",
            DEFAULT_COMPILE_TIMEOUT.as_secs(),
            name,
            config_name
        );
    }

    if !output.success {
        eprintln!(
            "c17 compilation failed for {} [config: {}]:\n{}",
            name, config_name, output.stderr
        );
        return -1;
    }

    let mut cmd = Command::new(&exe_path);
    let run_output = run_cmd_with_timeout(&mut cmd, Duration::from_secs(60), name, config_name);

    let exit_code = run_output.status.code().unwrap_or(-1);

    // `-1` is also what a failed build returns, so say which happened and, if
    // the program died, on what signal. Without this a segfault and a compiler
    // error are the same number, and on a target that cannot be run locally
    // that is the difference between a diagnosis and a guess.
    report_abnormal_exit(name, config_name, &run_output);

    // On failure, dump generated assembly for diagnosis
    if exit_code != 0 {
        let asm_path = work.path().join(format!("{}_{}.s", name, config_name));
        let mut asm_args = vec![
            "-S".to_string(),
            "-o".to_string(),
            asm_path.to_string_lossy().to_string(),
        ];
        asm_args.push(c_path.to_string_lossy().to_string());
        asm_args.extend(extra_opts.iter().cloned());
        let asm_output = run_test_base("c17", &asm_args, &[]);
        if asm_output.status.success() {
            if let Ok(asm) = std::fs::read_to_string(&asm_path) {
                eprintln!(
                    "=== Generated assembly for '{}' [{}] ===",
                    name, config_name
                );
                eprintln!("{}", asm);
                eprintln!("=== End assembly ===");
            }
        }
    }

    // `work` and `c_file` remove the executable, assembly and source on drop.
    exit_code
}

/// Compile two translation units together, link them, and run the result.
///
/// Every other helper here compiles a single file, which cannot see the class
/// of defect that only appears at link time: a definition emitted into two
/// objects that should have been emitted into neither. `inline` in a shared
/// header is the ordinary way to hit that.
///
/// Returns the program's exit status, or -1 if compiling or linking failed
/// (with the toolchain's own message on stderr, since a duplicate-symbol error
/// is the interesting outcome and is worth reading).
pub fn compile_and_run_two_units(
    name: &str,
    unit_a: &str,
    unit_b: &str,
    extra_opts: &[String],
) -> i32 {
    let a = create_c_file(&format!("{}_a", name), unit_a);
    let b = create_c_file(&format!("{}_b", name), unit_b);

    let work = work_dir(name);
    let exe_path = work.path().join("exe");

    let mut args = vec!["-o".to_string(), exe_path.to_string_lossy().to_string()];
    args.push(a.path().to_string_lossy().to_string());
    args.push(b.path().to_string_lossy().to_string());
    args.extend(extra_opts.iter().cloned());

    let (output, timed_out) = run_c17_bounded(&args, DEFAULT_COMPILE_TIMEOUT);
    if timed_out {
        panic!(
            "c17 timed out after {}s building two units for {}",
            DEFAULT_COMPILE_TIMEOUT.as_secs(),
            name
        );
    }
    if !output.success {
        eprintln!(
            "c17 failed to build {} from two units:\n{}",
            name, output.stderr
        );
        return -1;
    }

    let run_output = run_cmd_with_timeout(
        &mut Command::new(&exe_path),
        DEFAULT_RUN_TIMEOUT,
        name,
        "two-units",
    );
    let exit_code = run_output.status.code().unwrap_or(-1);
    report_abnormal_exit(name, "single", &run_output);
    exit_code
}

/// Build `lib_src` into a shared object with c17, then run `main_src` (also
/// built with c17) which is expected to `dlopen` it.
///
/// The library is written to a private directory and always named `lib.so`, so
/// `main_src` can hardcode `"./lib.so"` and the test can `chdir`-free by
/// running the executable with that directory as its working directory.
///
/// This exists for the class of defect that only appears at load time. A
/// thread-local model that is wrong for a dynamically loaded library links
/// perfectly and then fails in `dlopen`, and does so only once the library's
/// TLS block outgrows the loader's static-TLS surplus -- so neither compiling
/// nor linking nor a small test case reveals it.
///
/// Returns the program's exit status, or -1 if any build step failed. `dlopen`
/// diagnostics are on stdout/stderr and are echoed on failure, since the
/// loader's message is the interesting part.
pub fn compile_and_dlopen(name: &str, lib_src: &str, main_src: &str, extra_opts: &[String]) -> i32 {
    let dir = plib::tmp::Builder::new()
        .prefix(&format!("c17_dl_{}_", name))
        .tempdir()
        .expect("failed to create work dir");

    let lib_c = dir.path().join("lib.c");
    let main_c = dir.path().join("main.c");
    std::fs::write(&lib_c, lib_src).expect("failed to write library source");
    std::fs::write(&main_c, main_src).expect("failed to write driver source");
    let so = dir.path().join("lib.so");
    let exe = dir.path().join("driver");

    let mut lib_args = vec![
        "-fPIC".to_string(),
        "--shared".to_string(),
        "-o".to_string(),
        so.to_string_lossy().into_owned(),
        lib_c.to_string_lossy().into_owned(),
    ];
    lib_args.extend(extra_opts.iter().cloned());
    let r = run_test_base("c17", &lib_args, &[]);
    if !r.status.success() {
        eprintln!(
            "c17 failed to build the shared object for {}:\n{}",
            name,
            String::from_utf8_lossy(&r.stderr)
        );
        return -1;
    }

    let main_args = vec![
        "-o".to_string(),
        exe.to_string_lossy().into_owned(),
        main_c.to_string_lossy().into_owned(),
        "-ldl".to_string(),
    ];
    let r = run_test_base("c17", &main_args, &[]);
    if !r.status.success() {
        eprintln!(
            "c17 failed to build the dlopen driver for {}:\n{}",
            name,
            String::from_utf8_lossy(&r.stderr)
        );
        return -1;
    }

    let mut dl_cmd = Command::new(&exe);
    dl_cmd.current_dir(dir.path());
    let out = run_cmd_with_timeout(&mut dl_cmd, DEFAULT_RUN_TIMEOUT, name, "dlopen");
    let code = out.status.code().unwrap_or(-1);
    if code != 0 {
        eprintln!(
            "dlopen driver for {} exited {}:\n{}{}",
            name,
            code,
            String::from_utf8_lossy(&out.stdout),
            String::from_utf8_lossy(&out.stderr)
        );
    }
    code
}

/// Compile inline C code and run with all matrix configurations.
/// Returns 0 if all configurations pass, or the first non-zero exit code on failure.
///
/// When `C17_TEST_REF_CC=1` is set, also builds and runs `content` with the
/// host reference compiler (`HOST_CC -O2`) to cross-check test expectations.
pub fn compile_and_run(name: &str, content: &str, extra_opts: &[String]) -> i32 {
    let code = compile_and_run_c17_only(name, content, extra_opts);
    if code == 0 && ref_cc_enabled() {
        verify_with_host_ref_cc(name, content, extra_opts);
    }
    code
}

/// Like [`compile_and_run`], but skips the `C17_TEST_REF_CC=1` host-compiler
/// cross-check (for tests exercising c17-specific behavior).
pub fn compile_and_run_c17_only(name: &str, content: &str, extra_opts: &[String]) -> i32 {
    for (config_name, matrix_flags) in COMPILE_MATRIX {
        // Combine matrix flags with caller's extra options
        let mut combined: Vec<String> = matrix_flags.iter().map(|s| s.to_string()).collect();
        combined.extend(extra_opts.iter().cloned());

        let result = compile_and_run_single(name, content, &combined, config_name);
        if result != 0 {
            eprintln!(
                "Test '{}' FAILED with config '{}': exit code {}",
                name, config_name, result
            );
            return result;
        }
    }
    0
}

/// Run `src` on the host at the [`COMPILE_MATRIX`] levels (which cover `-O0`
/// and `-O2`), and on aarch64 under qemu at `-O0` and `-O2` when the cross
/// toolchain is present; every run must exit 0.
pub fn compile_and_run_everywhere(name: &str, src: &str) {
    assert_eq!(
        compile_and_run(name, src, &[]),
        0,
        "{name} at the matrix levels"
    );
    // On native aarch64-linux, `compile_and_run` already ran the host
    // aarch64 binary at `-O0` and `-O2`; only run the cross path on other hosts.
    if !cfg!(all(target_arch = "aarch64", target_os = "linux")) {
        for opt in ["-O0", "-O2"] {
            if let Some(code) = compile_and_run_aarch64(name, src, opt) {
                assert_eq!(code, 0, "{name} on aarch64 at {opt}");
            }
        }
    }
}

/// Compile inline C code at -O1 and run it (single config, skips matrix).
/// This is used by tests that specifically test optimization behavior; a
/// defect that needs -O2 to appear needs an explicit `-O2` run instead.
pub fn compile_and_run_optimized(name: &str, content: &str) -> i32 {
    compile_and_run_single(name, content, &["-O1".to_string()], "optimized_only")
}

// ============================================================================
// Arbitrary-argv driver invocation
// ============================================================================

/// The result of invoking `c17` with an arbitrary argument vector.
pub struct C17Run {
    pub stdout: String,
    pub stderr: String,
    pub success: bool,
}

/// Invoke `c17` with exactly `args`.
///
/// `compile_and_run` always builds one source with one `-o`, which cannot
/// express the multi-operand and option-ordering cases the POSIX spec's
/// EXAMPLE 1 and EXAMPLE 3 describe. Driver tests need the raw vector.
pub fn run_c17(args: &[&str]) -> C17Run {
    let owned: Vec<String> = args.iter().map(|s| s.to_string()).collect();
    let (run, timed_out) = run_c17_bounded(&owned, DEFAULT_COMPILE_TIMEOUT);
    assert!(
        !timed_out,
        "c17 {:?} timed out after {}s",
        args,
        DEFAULT_COMPILE_TIMEOUT.as_secs()
    );
    run
}

/// Compile `content` with `-S`, killing c17 if it has not finished within
/// `secs` seconds. For an input that once made c17 loop: an unbounded run of
/// a regression would not fail, it would hang the suite and eat memory.
///
/// Stderr goes to a file rather than a pipe, so a chatty run cannot block on
/// a full pipe and be mistaken for a hang.
pub fn compile_bounded(name: &str, content: &str, secs: u64) -> C17Run {
    let c_file = create_c_file(name, content);
    let err = plib::tmp::Builder::new()
        .prefix(&format!("c17_bounded_{}_", name))
        .suffix(".err")
        .tempfile()
        .expect("failed to create temp file");
    let mut child = Command::new(plib::testing::get_binary_path("c17"))
        .args(["-S", "-o", "/dev/null"])
        .arg(c_file.path())
        .env("LC_ALL", "C")
        .stdin(std::process::Stdio::null())
        .stdout(std::process::Stdio::null())
        .stderr(err.as_file().try_clone().expect("clone stderr file"))
        .spawn()
        .expect("spawn c17");
    let deadline = std::time::Instant::now() + std::time::Duration::from_secs(secs);
    let status = loop {
        if let Some(status) = child.try_wait().expect("wait for c17") {
            break status;
        }
        if std::time::Instant::now() >= deadline {
            let _ = child.kill();
            let _ = child.wait();
            panic!("'{}': c17 did not finish within {}s", name, secs);
        }
        std::thread::sleep(std::time::Duration::from_millis(20));
    };
    C17Run {
        stdout: String::new(),
        stderr: std::fs::read_to_string(err.path()).unwrap_or_default(),
        success: status.success(),
    }
}

/// Compile one translation unit with c17 and the other with the system C
/// compiler, link them together and run the result. Returns the exit status,
/// or `None` when no system compiler is available.
///
/// This is the only shape of test that can see c17 being wrong in the *same
/// way* on both sides of a call. Three ABI defects found in one day were
/// invisible to every c17-only test because the caller and the callee shifted
/// together: a zero-sized argument charged a register on aarch64, an
/// over-aligned argument placed in an area whose base was not aligned, and
/// `va_arg` rounding that argument to 16 rather than to its own alignment.
/// Each passed a c17-built program and failed against gcc.
///
/// `which_unit` says which source c17 compiles, so a single pair of units
/// gives both directions.
pub fn compile_with_host_cc(name: &str, c17_unit: &str, host_unit: &str) -> Option<i32> {
    let host_cc = ["cc", "gcc"].into_iter().find(|tool| {
        Command::new("sh")
            .arg("-c")
            .arg(format!("command -v {tool} >/dev/null 2>&1"))
            .status()
            .map(|st| st.success())
            .unwrap_or(false)
    })?;

    let c17_src = create_c_file(&format!("{name}_c17"), c17_unit);
    let host_src = create_c_file(&format!("{name}_host"), host_unit);
    let asm = plib::tmp::Builder::new()
        .prefix(&format!("c17_hostcc_{name}_"))
        .suffix(".s")
        .tempfile()
        .expect("failed to create temp file");
    let asm_path = asm.path().to_string_lossy().to_string();
    // In a work directory, not a `NamedTempFile`: see `work_dir`.
    let work = work_dir(&format!("hostcc_{name}"));
    let exe_path = work.path().join("exe").to_string_lossy().to_string();

    let run = run_c17(&[
        "-O0",
        "-S",
        "-o",
        &asm_path,
        &c17_src.path().to_string_lossy(),
    ]);
    assert!(
        run.success,
        "c17 failed to compile the {name} unit:\n{}",
        run.stderr
    );

    let linked = Command::new(host_cc)
        .args(HOST_CC_BASELINE)
        .arg("-w")
        .arg("-o")
        .arg(&exe_path)
        .arg(&asm_path)
        .arg(host_src.path())
        .output()
        .expect("failed to run the host C compiler");
    assert!(
        linked.status.success(),
        "linking {name} with {host_cc} failed:\n{}",
        String::from_utf8_lossy(&linked.stderr)
    );

    let status = Command::new(&exe_path)
        .output()
        .expect("failed to run the linked program")
        .status
        .code()
        .unwrap_or(-1);
    Some(status)
}

/// Run a child command with a wall-clock timeout so an infinite-loop miscompile
/// fails with a named error instead of hanging CI.
///
/// Captures stdout/stderr via scratch files instead of pipes so a binary that
/// writes more than the OS pipe buffer (~64 KiB) cannot deadlock while we poll
/// `try_wait`.
fn try_run_cmd_with_timeout(cmd: &mut Command, timeout: Duration) -> Option<std::process::Output> {
    use std::process::Stdio;
    let out_file = plib::tmp::Builder::new()
        .prefix("c17_run_out_")
        .tempfile()
        .expect("stdout tempfile");
    let err_file = plib::tmp::Builder::new()
        .prefix("c17_run_err_")
        .tempfile()
        .expect("stderr tempfile");
    cmd.stdout(Stdio::from(
        out_file.as_file().try_clone().expect("clone stdout"),
    ))
    .stderr(Stdio::from(
        err_file.as_file().try_clone().expect("clone stderr"),
    ));
    // Retry briefly on ETXTBSY (parallel tests racing with linker fd close).
    let mut child = {
        let mut attempt = 0;
        loop {
            match cmd.spawn() {
                Ok(c) => break c,
                Err(e) if e.kind() == std::io::ErrorKind::ExecutableFileBusy && attempt < 10 => {
                    attempt += 1;
                    std::thread::sleep(Duration::from_millis(5));
                }
                Err(e) => panic!("failed to spawn executable: {e:?}"),
            }
        }
    };
    let start = Instant::now();
    loop {
        match child.try_wait().expect("try_wait failed") {
            Some(status) => {
                let stdout = std::fs::read(out_file.path()).unwrap_or_default();
                let stderr = std::fs::read(err_file.path()).unwrap_or_default();
                return Some(std::process::Output {
                    status,
                    stdout,
                    stderr,
                });
            }
            None if start.elapsed() >= timeout => {
                let _ = child.kill();
                let _ = child.wait();
                return None;
            }
            None => std::thread::sleep(Duration::from_millis(5)),
        }
    }
}

fn run_cmd_with_timeout(
    cmd: &mut Command,
    timeout: Duration,
    name: &str,
    config_name: &str,
) -> std::process::Output {
    try_run_cmd_with_timeout(cmd, timeout).unwrap_or_else(|| {
        panic!(
            "executable for '{}' [{}] timed out after {}s",
            name,
            config_name,
            timeout.as_secs()
        )
    })
}

/// Compile `src` with both the host reference compiler (`HOST_CC -O2`) and
/// `c17` at `opt`, run both binaries, and assert identical exit status and
/// stdout. Returns the verified stdout bytes.
pub fn assert_matches_host_cc(name: &str, src: &str, opt: &str) -> Vec<u8> {
    let work = work_dir(name);
    let c_path = work.path().join(format!("{name}.c"));
    std::fs::write(&c_path, src).expect("write oracle source");

    let ref_exe = work.path().join("ref_exe");
    let mut ref_cmd = Command::new(HOST_CC);
    ref_cmd
        .args(HOST_CC_BASELINE)
        .args(["-O2", "-w", "-o"])
        .arg(&ref_exe)
        .arg(&c_path)
        .arg("-lm");
    let ref_build = ref_cmd.output().expect("run host compiler");
    assert!(
        ref_build.status.success(),
        "{HOST_CC} failed to build oracle test {name}:\n{}",
        String::from_utf8_lossy(&ref_build.stderr)
    );
    let ref_out = run_cmd_with_timeout(
        &mut Command::new(&ref_exe),
        Duration::from_secs(60),
        name,
        "host-cc",
    );

    let c17_exe = work.path().join("c17_exe");
    let c17_build = run_test_base(
        "c17",
        &[
            opt.to_string(),
            "-w".to_string(),
            "-o".to_string(),
            c17_exe.to_string_lossy().to_string(),
            c_path.to_string_lossy().to_string(),
            "-lm".to_string(),
        ],
        &[],
    );
    assert!(
        c17_build.status.success(),
        "c17 {opt} failed to build oracle test {name}:\n{}",
        String::from_utf8_lossy(&c17_build.stderr)
    );
    let c17_out = run_cmd_with_timeout(
        &mut Command::new(&c17_exe),
        Duration::from_secs(60),
        name,
        opt,
    );

    assert_eq!(
        c17_out.status.code(),
        ref_out.status.code(),
        "exit status mismatch for {name} (c17 {opt} vs {HOST_CC} -O2)\nc17 stdout:\n{}\nref stdout:\n{}",
        String::from_utf8_lossy(&c17_out.stdout),
        String::from_utf8_lossy(&ref_out.stdout)
    );
    assert_eq!(
        c17_out.stdout,
        ref_out.stdout,
        "stdout mismatch for {name} (c17 {opt} vs {HOST_CC} -O2)\nc17:\n{}\nref:\n{}",
        String::from_utf8_lossy(&c17_out.stdout),
        String::from_utf8_lossy(&ref_out.stdout)
    );
    ref_out.stdout
}

/// Return the AArch64 user-mode QEMU binary available on `PATH`
/// (`qemu-aarch64-static` on older Debian/Ubuntu or `qemu-aarch64` on newer
/// Ubuntu 25.04+/Fedora/Arch where `qemu-user-static` was folded into `qemu-user`).
pub fn qemu_aarch64() -> Option<&'static str> {
    static BIN: std::sync::OnceLock<Option<&'static str>> = std::sync::OnceLock::new();
    *BIN.get_or_init(|| {
        ["qemu-aarch64-static", "qemu-aarch64"]
            .into_iter()
            .find(|tool| tool_on_path(tool))
    })
}

/// Whether the aarch64 Linux cross-compilation toolchain
/// (`aarch64-linux-gnu-gcc`, `/usr/aarch64-linux-gnu/include`, and
/// `qemu-aarch64-static` or `qemu-aarch64`) is installed.
///
/// Tests that invoke `aarch64-linux-gnu-gcc` or `qemu_aarch64()` directly
/// (such as BTI/PAC enforcement and shared-library TLS probes) must gate on
/// this check rather than assuming native aarch64 hosts have qemu installed.
pub fn aarch64_cross_available() -> bool {
    static AVAILABLE: std::sync::OnceLock<bool> = std::sync::OnceLock::new();
    *AVAILABLE.get_or_init(|| {
        std::path::Path::new("/usr/aarch64-linux-gnu/include").is_dir()
            && tool_on_path("aarch64-linux-gnu-gcc")
            && qemu_aarch64().is_some()
    })
}

/// Whether `C17_TEST_REQUIRE` demands that optional tool `kind` (`"aarch64"`,
/// `"clang"`, or `"all"`) be present rather than skipping tests that need it.
pub fn require_tool(kind: &str) -> bool {
    std::env::var("C17_TEST_REQUIRE")
        .map(|v| {
            v.split(',')
                .map(str::trim)
                .any(|item| item == "all" || item == kind)
        })
        .unwrap_or(false)
}

/// Whether an aarch64 Linux program built by `c17` can be linked and executed
/// here: either natively on `aarch64-linux`, or via the cross toolchain.
pub fn aarch64_run_available() -> bool {
    cfg!(all(target_arch = "aarch64", target_os = "linux")) || aarch64_cross_available()
}

/// Check if a command is present on `PATH`.
fn tool_on_path(tool: &str) -> bool {
    Command::new("sh")
        .arg("-c")
        .arg(format!("command -v {tool} >/dev/null 2>&1"))
        .status()
        .map(|st| st.success())
        .unwrap_or(false)
}

/// Host reference compilers available for cross-compiler ABI checks:
/// Apple `cc` (clang) on macOS; `gcc` plus `clang` (when installed) on Linux.
///
/// Testing against clang on Linux catches narrow-integer argument/return
/// extension bugs that gcc hides by re-extending in the callee.
pub fn reference_compilers() -> &'static [&'static str] {
    if cfg!(target_os = "macos") {
        return &["cc"];
    }
    static REFS: std::sync::OnceLock<&'static [&'static str]> = std::sync::OnceLock::new();
    REFS.get_or_init(|| {
        if tool_on_path("clang") {
            &["gcc", "clang"]
        } else {
            assert!(
                !require_tool("clang"),
                "C17_TEST_REQUIRE includes 'clang', but clang is not on PATH"
            );
            &["gcc"]
        }
    })
}

/// The c17 options that compile for linux-aarch64 against the target's own C
/// library headers, which the cross toolchain installs outside any sysroot.
/// Without the `-isystem`, a system header comes from the host's glibc, whose
/// `<bits/...>` headers live in the host's multiarch directory and are not
/// found for aarch64. `cc/scripts/c17_torture.sh -t aarch64` passes the same.
pub const AARCH64_TARGET_ARGS: [&str; 4] = [
    "--target",
    "aarch64-unknown-linux-gnu",
    "-isystem",
    "/usr/aarch64-linux-gnu/include",
];

/// Compile `content` for linux-aarch64 with c17, assemble and link it with the
/// cross toolchain, and run it under qemu. Returns the exit status, or `None`
/// when the cross toolchain is absent.
///
/// This exists because `compile_and_run` always targets the host, so an
/// aarch64-only defect cannot fail a test here at all -- it fails in CI, or
/// not at all if CI is x86-64 too. Two ABI bugs were found this way that no
/// host test and no assembly assertion could have caught: c17's aarch64 caller
/// and callee both charged a zero-sized argument a register, so they agreed
/// with each other while disagreeing with gcc. Only running c17 code against
/// gcc-compiled code shows that, which `cross_link_with` below is for.
pub fn compile_and_run_aarch64(name: &str, content: &str, opt: &str) -> Option<i32> {
    compile_and_run_aarch64_with(name, content, &[opt], &[])
}

/// [`compile_and_run_aarch64`] with any number of c17 options, and `libs`
/// (`-lm`) given to the link after the program.
pub fn compile_and_run_aarch64_with(
    name: &str,
    content: &str,
    opts: &[&str],
    libs: &[&str],
) -> Option<i32> {
    compile_and_capture_aarch64(name, content, opts, libs)
        .map(|out| out.status.code().unwrap_or(-1))
}

/// [`compile_and_run_aarch64_with`], handing back everything the program
/// did: its status and what it wrote.
pub fn compile_and_capture_aarch64(
    name: &str,
    content: &str,
    opts: &[&str],
    libs: &[&str],
) -> Option<std::process::Output> {
    if !aarch64_run_available() {
        assert!(
            !require_tool("aarch64"),
            "C17_TEST_REQUIRE includes 'aarch64', but {name} cannot run aarch64 binaries"
        );
        eprintln!(
            "SKIP {name}: no aarch64 cross toolchain (aarch64-linux-gnu-gcc, qemu-aarch64-static)"
        );
        return None;
    }
    let c_file = create_c_file(name, content);
    let asm = plib::tmp::Builder::new()
        .prefix(&format!("c17_a64_{name}_"))
        .suffix(".s")
        .tempfile()
        .expect("failed to create temp file");
    let asm_path = asm.path().to_string_lossy().to_string();

    let src = c_file.path().to_string_lossy().to_string();
    let mut args: Vec<&str> = if cfg!(all(target_arch = "aarch64", target_os = "linux")) {
        Vec::new()
    } else {
        AARCH64_TARGET_ARGS.to_vec()
    };
    args.extend_from_slice(opts);
    args.extend_from_slice(&["-S", "-o", &asm_path, &src]);
    let run = run_c17(&args);
    assert!(
        run.success,
        "c17 failed to compile {name} for aarch64 with {opts:?}:\n{}",
        run.stderr
    );

    Some(cross_link_and_capture(name, &[&asm_path], libs))
}

/// Assemble/link the given aarch64 sources (`.c` or `.s`) with the cross
/// toolchain (or native `cc` on aarch64 Linux) and run the result, returning
/// its exit status.
///
/// Mixing a c17-produced `.s` with a gcc-compiled `.c` is the point: that is
/// the only way to test that c17 agrees with gcc about the ABI rather than
/// merely with itself.
pub fn cross_link_and_run(name: &str, inputs: &[&str]) -> i32 {
    cross_link_and_run_with(name, inputs, &[])
}

/// [`cross_link_and_run`], with `libs` given to the link after the inputs.
pub fn cross_link_and_run_with(name: &str, inputs: &[&str], libs: &[&str]) -> i32 {
    let run = cross_link_and_capture(name, inputs, libs);
    run.status.code().unwrap_or(-1)
}

/// [`cross_link_and_run_with`], handing back everything the program did.
fn cross_link_and_capture(name: &str, inputs: &[&str], libs: &[&str]) -> std::process::Output {
    // Place the output binary inside a TempDir (not an open NamedTempFile) so
    // no writable file descriptor remains open when execve() runs it natively
    // on aarch64-linux (which otherwise fails with ETXTBSY).
    let dir = work_dir(&format!("a64_{name}"));
    let exe_path = dir.path().join(format!("c17_a64_{name}.bin"));

    if cfg!(all(target_arch = "aarch64", target_os = "linux")) {
        let mut link = Command::new(HOST_CC);
        link.args(HOST_CC_BASELINE)
            .arg("-w")
            .arg("-o")
            .arg(&exe_path);
        for input in inputs {
            link.arg(input);
        }
        link.args(libs);
        let linked = link.output().expect("failed to run native aarch64 linker");
        assert!(
            linked.status.success(),
            "native aarch64 link of {name} failed:\n{}",
            String::from_utf8_lossy(&linked.stderr)
        );
        return run_cmd_with_timeout(
            &mut Command::new(&exe_path),
            Duration::from_secs(60),
            name,
            "aarch64-native",
        );
    }

    let mut link = Command::new("aarch64-linux-gnu-gcc");
    link.arg("-std=gnu17")
        .arg("-static")
        .arg("-w")
        .arg("-o")
        .arg(&exe_path);
    for input in inputs {
        link.arg(input);
    }
    link.args(libs);
    let linked = link.output().expect("failed to run the cross linker");
    assert!(
        linked.status.success(),
        "cross link of {name} failed:\n{}",
        String::from_utf8_lossy(&linked.stderr)
    );

    let mut cmd = Command::new(qemu_aarch64().expect("qemu-aarch64 on PATH"));
    cmd.env("QEMU_LD_PREFIX", "/usr/aarch64-linux-gnu")
        .arg(&exe_path);
    run_cmd_with_timeout(&mut cmd, Duration::from_secs(60), name, "aarch64-qemu")
}

/// The host's own C compiler, the other half of every host interop test:
/// Apple clang on macOS, gcc elsewhere.
pub const HOST_CC: &str = if cfg!(target_os = "macos") {
    "cc"
} else {
    "gcc"
};

/// The options that hold the host compiler to what c17 implements -- C17 and
/// the baseline ISA -- ahead of a test's own.
///
/// A distribution may default to neither. gcc 15 compiles C23, where
/// `int f();` takes no arguments. Ubuntu 26.04's amd64v3 build defaults to
/// `-march=x86-64-v3`, which passes a 32-byte vector in a YMM register where
/// the baseline psABI passes it in memory.
pub const HOST_CC_BASELINE: &[&str] = if cfg!(target_arch = "x86_64") {
    &["-std=gnu17", "-march=x86-64"]
} else {
    &["-std=gnu17"]
};

/// Compile `src` with `extra` options to a host object in a scratch
/// directory and return the run, its warnings included -- and the
/// assembler's, which `-S` never reaches.
pub fn compile_object_run(name: &str, src: &str, extra: &[&str]) -> C17Run {
    let c = create_c_file(name, src);
    let dir = plib::tmp::Builder::new()
        .prefix(&format!("c17_object_{name}_"))
        .tempdir()
        .expect("tempdir");
    let o = dir.path().join(format!("{name}.o"));
    let mut args = extra.to_vec();
    args.extend_from_slice(&["-c", "-o", o.to_str().unwrap(), c.path().to_str().unwrap()]);
    run_c17(&args)
}

/// Compile `src` with c17 to a host object in `dir`, returning its path.
pub fn c17_object(name: &str, src: &str, opt: &str, dir: &std::path::Path) -> String {
    c17_object_with(name, src, opt, &[], dir)
}

/// [`c17_object`], with `extra` options after `opt`.
pub fn c17_object_with(
    name: &str,
    src: &str,
    opt: &str,
    extra: &[&str],
    dir: &std::path::Path,
) -> String {
    let c = create_c_file(name, src);
    let o = dir.join(format!("{name}.o"));
    let mut args = vec![opt, "-w"];
    args.extend_from_slice(extra);
    args.extend_from_slice(&["-c", "-o", o.to_str().unwrap(), c.path().to_str().unwrap()]);
    let run = run_c17(&args);
    assert!(run.success, "c17 failed on {name}:\n{}", run.stderr);
    o.to_string_lossy().into_owned()
}

/// Link `objs` with the C sources `c_srcs` using [`HOST_CC`] at `opt`, and run
/// it.
///
/// `opt` is the platform compiler's own optimization level, and it matters to
/// what the test can see. At `-O0` gcc and clang re-extend a narrow integer
/// argument on entry, which hides a caller that never extended it; at `-O1`
/// and above `int take(signed char)` is a bare `movl %edi, %eax` that reads
/// whatever the caller left above the byte. Building this side unoptimized is
/// what let a wrong narrowing cross every one of these tests untouched.
pub fn host_link_and_run(
    name: &str,
    objs: &[&str],
    c_srcs: &[&str],
    opt: &str,
    dir: &std::path::Path,
) -> i32 {
    host_link_and_run_with(name, objs, c_srcs, opt, &[], dir)
}

/// [`host_link_and_run`], with `extra` options given to [`HOST_CC`] after
/// `opt`.
pub fn host_link_and_run_with(
    name: &str,
    objs: &[&str],
    c_srcs: &[&str],
    opt: &str,
    extra: &[&str],
    dir: &std::path::Path,
) -> i32 {
    host_link_and_run_with_cc(HOST_CC, name, objs, c_srcs, opt, extra, dir)
}

/// Like [`host_link_and_run_with`], using an explicit reference compiler `cc`.
pub fn host_link_and_run_with_cc(
    cc: &str,
    name: &str,
    objs: &[&str],
    c_srcs: &[&str],
    opt: &str,
    extra: &[&str],
    dir: &std::path::Path,
) -> i32 {
    let exe = dir.join(name);
    let files: Vec<_> = c_srcs.iter().map(|s| create_c_file(name, s)).collect();
    let mut cmd = Command::new(cc);
    cmd.args(HOST_CC_BASELINE)
        .arg("-w")
        .arg(opt)
        .args(extra)
        .arg("-o")
        .arg(&exe);
    for f in &files {
        cmd.arg(f.path());
    }
    cmd.args(objs);
    let out = cmd.output().expect("run the host C compiler");
    assert!(
        out.status.success(),
        "{cc} link of {name} failed:\n{}",
        String::from_utf8_lossy(&out.stderr)
    );
    let run = run_cmd_with_timeout(&mut Command::new(&exe), Duration::from_secs(60), name, cc);
    run.status.code().unwrap_or(-1)
}

/// Every pairing of c17 and host reference compilers ([`reference_compilers`])
/// -- c17 on both sides at same and crossed optimization levels (`-O0`/`-O2`),
/// plus each reference compiler as caller and callee of c17 at `-O0` and `-O2`.
///
/// `callee` and `caller` are separate translation units, so each side reads
/// what the other wrote only through the calling convention.
pub fn interop_host(tag: &str, callee: &str, caller: &str) {
    interop_host_with(tag, callee, caller, &[]);
}

/// Try to compile `src` to an object with `cc` at `opt`; returns `Some(obj)` on
/// success or `None` if `cc` rejects the source (e.g., gcc-only `_Float128`
/// under clang).
fn try_cc_object(
    cc: &str,
    name: &str,
    src: &str,
    opt: &str,
    extra: &[&str],
    dir: &std::path::Path,
) -> Option<String> {
    let c = create_c_file(name, src);
    let o = dir.join(format!("{name}.o"));
    let mut cmd = Command::new(cc);
    cmd.args(HOST_CC_BASELINE)
        .arg("-w")
        .arg(opt)
        .args(extra)
        .arg("-c")
        .arg("-o")
        .arg(&o)
        .arg(c.path());
    let out = cmd.output().ok()?;
    out.status
        .success()
        .then(|| o.to_string_lossy().into_owned())
}

/// Try to link `objs` with `cc` and run; returns `Some(exit_code)` on link
/// success or `None` on link failure.
fn try_link_and_run_with_cc(
    cc: &str,
    name: &str,
    objs: &[&str],
    extra: &[&str],
    dir: &std::path::Path,
) -> Option<i32> {
    let exe = dir.join(name);
    let mut cmd = Command::new(cc);
    cmd.args(HOST_CC_BASELINE)
        .arg("-w")
        .args(extra)
        .arg("-o")
        .arg(&exe)
        .args(objs);
    let out = cmd.output().ok()?;
    if !out.status.success() {
        return None;
    }
    let run = run_cmd_with_timeout(&mut Command::new(&exe), Duration::from_secs(60), name, cc);
    Some(run.status.code().unwrap_or(-1))
}

/// Whether `gcc` and `clang` both compile `(callee, caller)` and agree with
/// each other in both directions at `-O2`. Used as the control gate before
/// holding c17 to `clang` on Linux, so tests covering gcc-only extensions or
/// known gcc-vs-clang ABI divergences do not false-fail.
fn reference_compilers_agree(
    tag: &str,
    callee: &str,
    caller: &str,
    flags: &[&str],
    dir: &std::path::Path,
) -> bool {
    let Some(gcc_callee) =
        try_cc_object("gcc", &format!("{tag}_ctrl_ge"), callee, "-O2", flags, dir)
    else {
        return false;
    };
    let Some(gcc_caller) =
        try_cc_object("gcc", &format!("{tag}_ctrl_gc"), caller, "-O2", flags, dir)
    else {
        return false;
    };
    let Some(cl_callee) = try_cc_object(
        "clang",
        &format!("{tag}_ctrl_ce"),
        callee,
        "-O2",
        flags,
        dir,
    ) else {
        return false;
    };
    let Some(cl_caller) = try_cc_object(
        "clang",
        &format!("{tag}_ctrl_cc"),
        caller,
        "-O2",
        flags,
        dir,
    ) else {
        return false;
    };
    try_link_and_run_with_cc(
        "gcc",
        &format!("{tag}_ctrl_gc_ce"),
        &[&gcc_caller, &cl_callee],
        flags,
        dir,
    ) == Some(0)
        && try_link_and_run_with_cc(
            "gcc",
            &format!("{tag}_ctrl_cc_ge"),
            &[&cl_caller, &gcc_callee],
            flags,
            dir,
        ) == Some(0)
}

/// [`interop_host`], with `flags` given to both compilers on every side.
pub fn interop_host_with(tag: &str, callee: &str, caller: &str, flags: &[&str]) {
    let dir = plib::tmp::Builder::new()
        .prefix(&format!("{tag}_"))
        .tempdir()
        .unwrap();
    let d = dir.path();

    let callee_o0 = c17_object_with(&format!("{tag}_callee_o0"), callee, "-O0", flags, d);
    let caller_o0 = c17_object_with(&format!("{tag}_caller_o0"), caller, "-O0", flags, d);
    let callee_o2 = c17_object_with(&format!("{tag}_callee_o2"), callee, "-O2", flags, d);
    let caller_o2 = c17_object_with(&format!("{tag}_caller_o2"), caller, "-O2", flags, d);

    // Same-level and cross-level c17 self-consistency pairings.
    for (label, co, eo, opt) in [
        ("cc_00", &caller_o0, &callee_o0, "-O0"),
        ("cc_22", &caller_o2, &callee_o2, "-O2"),
        ("cc_02", &caller_o0, &callee_o2, "-O2"),
        ("cc_20", &caller_o2, &callee_o0, "-O0"),
    ] {
        assert_eq!(
            host_link_and_run_with(label, &[co.as_str(), eo.as_str()], &[], opt, flags, d),
            0,
            "c17 {label}, {flags:?}"
        );
    }

    for &ref_cc in reference_compilers() {
        let is_secondary_clang = !cfg!(target_os = "macos") && ref_cc == "clang";
        if is_secondary_clang && !reference_compilers_agree(tag, callee, caller, flags, d) {
            continue;
        }
        for (opt, co, eo) in [
            ("-O0", &caller_o0, &callee_o0),
            ("-O2", &caller_o2, &callee_o2),
        ] {
            assert_eq!(
                host_link_and_run_with_cc(
                    ref_cc,
                    &format!("rc_{ref_cc}_{opt}"),
                    &[eo.as_str()],
                    &[caller],
                    opt,
                    flags,
                    d
                ),
                0,
                "{ref_cc} caller, c17 callee, {opt} {flags:?}"
            );
            assert_eq!(
                host_link_and_run_with_cc(
                    ref_cc,
                    &format!("cr_{ref_cc}_{opt}"),
                    &[co.as_str()],
                    &[callee],
                    opt,
                    flags,
                    d
                ),
                0,
                "c17 caller, {ref_cc} callee, {opt} {flags:?}"
            );
        }
    }
}

/// Every pairing of c17 and aarch64 `gcc` (natively on `aarch64-linux`, or
/// under qemu when the cross toolchain is installed), at -O0 and -O2
/// (including cross-level c17 `-O0`/`-O2`): the linux-aarch64 counterpart of
/// [`interop_host`]. Skips cleanly when neither is available unless
/// `C17_TEST_REQUIRE` includes `aarch64` or `all`.
pub fn interop_aarch64(tag: &str, callee: &str, caller: &str) {
    if !aarch64_run_available() {
        assert!(
            !require_tool("aarch64"),
            "C17_TEST_REQUIRE includes 'aarch64', but {tag} cannot run aarch64 binaries"
        );
        eprintln!(
            "SKIP {tag}: no aarch64 cross toolchain (aarch64-linux-gnu-gcc, qemu-aarch64-static)"
        );
        return;
    }
    let dir = plib::tmp::Builder::new()
        .prefix(&format!("{tag}_a64_"))
        .tempdir()
        .unwrap();
    let callee_c = create_c_file(&format!("{tag}_callee_a64"), callee);
    let caller_c = create_c_file(&format!("{tag}_caller_a64"), caller);
    let callee_src = callee_c.path().to_string_lossy().into_owned();
    let caller_src = caller_c.path().to_string_lossy().into_owned();
    let asm = |src: &str, n: &str, opt: &str| {
        let s = dir.path().join(format!("{n}{opt}.s"));
        let mut args: Vec<&str> = if cfg!(all(target_arch = "aarch64", target_os = "linux")) {
            Vec::new()
        } else {
            AARCH64_TARGET_ARGS.to_vec()
        };
        args.extend_from_slice(&[opt, "-w", "-S", "-o", s.to_str().unwrap(), src]);
        let run = run_c17(&args);
        assert!(run.success, "c17 failed on {n}:\n{}", run.stderr);
        s.to_string_lossy().into_owned()
    };
    let callee_s0 = asm(&callee_src, "callee", "-O0");
    let caller_s0 = asm(&caller_src, "caller", "-O0");
    let callee_s2 = asm(&callee_src, "callee", "-O2");
    let caller_s2 = asm(&caller_src, "caller", "-O2");
    for (label, cs, es) in [
        ("cc_00", &caller_s0, &callee_s0),
        ("cc_22", &caller_s2, &callee_s2),
        ("cc_02", &caller_s0, &callee_s2),
        ("cc_20", &caller_s2, &callee_s0),
    ] {
        assert_eq!(
            cross_link_and_run(&format!("{tag}_{label}"), &[cs.as_str(), es.as_str()]),
            0,
            "c17 aarch64 {label}"
        );
    }
    for (opt, cs, es) in [
        ("-O0", &caller_s0, &callee_s0),
        ("-O2", &caller_s2, &callee_s2),
    ] {
        assert_eq!(
            cross_link_and_run(&format!("{tag}_gc"), &[&caller_src, es.as_str()]),
            0,
            "gcc caller, c17 callee, {opt}"
        );
        assert_eq!(
            cross_link_and_run(&format!("{tag}_cg"), &[cs.as_str(), &callee_src]),
            0,
            "c17 caller, gcc callee, {opt}"
        );
    }
}

/// Compile `content` and require it to be **rejected** with a diagnostic
/// containing `expected`.
///
/// Nothing could express this before: `compile_and_run` collapses a compile
/// failure into the sentinel `-1`, indistinguishable from a program that exits
/// `-1`, and discards stderr to the test log. So the suites proved that
/// accepted programs run correctly, never that invalid programs are diagnosed
/// — which is how a dozen missing constraint checks went unnoticed.
///
/// Compiles with `-S` to a scratch file: that path runs the whole front end and
/// passes all error checkpoints (parsing, statement constraint check, and
/// linearization).
pub fn compile_expect_error(name: &str, content: &str, expected: &str) {
    let stderr = compile_rejected(name, content);
    assert!(
        stderr.contains(expected),
        "'{}' was rejected, but no diagnostic mentioned {:?}.\nstderr:\n{}",
        name,
        expected,
        stderr
    );
}

/// Compile `content`, require it to be rejected, and return what was written
/// to stderr -- for a test that must see *every* diagnostic, such as one
/// proving that an error is not followed by a cascade of others.
pub fn compile_rejected(name: &str, content: &str) -> String {
    compile_rejected_with(name, content, &[])
}

/// [`compile_rejected`] with extra driver flags, such as an `-O` level for a
/// diagnostic that depends on what the optimizer leaves behind.
pub fn compile_rejected_with(name: &str, content: &str, extra: &[&str]) -> String {
    let c_file = create_c_file(name, content);
    let asm = plib::tmp::Builder::new()
        .prefix(&format!("c17_reject_{}_", name))
        .suffix(".s")
        .tempfile()
        .expect("failed to create temp file");

    let mut args: Vec<String> = extra.iter().map(|s| s.to_string()).collect();
    args.extend([
        "-S".to_string(),
        "-o".to_string(),
        asm.path().to_string_lossy().to_string(),
        c_file.path().to_string_lossy().to_string(),
    ]);
    let output = run_test_base("c17", &args, &[]);
    let stderr = String::from_utf8_lossy(&output.stderr).into_owned();

    assert!(
        !output.status.success(),
        "'{}' should have been rejected but compiled cleanly.\nSource:\n{}\nstderr:\n{}",
        name,
        content,
        stderr
    );
    // A compiler panic/ICE must never satisfy a negative rejection test.
    assert!(
        !stderr.contains("panicked at") && !stderr.contains("internal compiler error"),
        "'{}' crashed the compiler instead of diagnosing an error:\n{}",
        name,
        stderr
    );
    assert_eq!(
        output.status.code(),
        Some(1),
        "'{}' exited with unexpected status {:?} instead of diagnostic exit 1:\n{}",
        name,
        output.status.code(),
        stderr
    );
    stderr
}

/// Compile `content` and require it to be **accepted**.
///
/// The companion to `compile_expect_error`: every new constraint check needs a
/// case proving it does not fire on legal code.
pub fn compile_expect_ok(name: &str, content: &str) {
    let c_file = create_c_file(name, content);
    let asm = plib::tmp::Builder::new()
        .prefix(&format!("c17_accept_{}_", name))
        .suffix(".s")
        .tempfile()
        .expect("failed to create temp file");

    let args = vec![
        "-S".to_string(),
        "-o".to_string(),
        asm.path().to_string_lossy().to_string(),
        c_file.path().to_string_lossy().to_string(),
    ];
    let output = run_test_base("c17", &args, &[]);
    assert!(
        output.status.success(),
        "'{}' should have compiled, but was rejected.\nSource:\n{}\nstderr:\n{}",
        name,
        content,
        String::from_utf8_lossy(&output.stderr)
    );
}

/// Preprocess `content` with `-E` and return the run.
///
/// Every other preprocessor test asserts on the exit code of a compiled
/// program, which cannot see spacing, stringification, or which branch of a
/// `#if` survived. This looks at the text.
pub fn preprocess_text(name: &str, content: &str, extra_opts: &[&str]) -> C17Run {
    let c_file = create_c_file(name, content);
    let mut args = vec!["-E".to_string()];
    args.extend(extra_opts.iter().map(|s| s.to_string()));
    args.push(c_file.path().to_string_lossy().to_string());

    let output = run_test_base("c17", &args, &[]);
    C17Run {
        stdout: String::from_utf8_lossy(&output.stdout).into_owned(),
        stderr: String::from_utf8_lossy(&output.stderr).into_owned(),
        success: output.status.success(),
    }
}

/// Print why a test program produced no exit code.
///
/// A program killed by a signal has `code() == None`, which the callers turn
/// into `-1` -- the same value a failed build returns. Reporting the signal,
/// and whatever the program managed to write first, is what tells a segfault
/// apart from a compiler error when the target cannot be run locally.
fn report_abnormal_exit(name: &str, config_name: &str, out: &std::process::Output) {
    if out.status.code().is_some() {
        return;
    }
    #[cfg(unix)]
    let detail = {
        use std::os::unix::process::ExitStatusExt;
        match out.status.signal() {
            Some(sig) => format!("killed by signal {sig}"),
            None => "terminated without an exit code".to_string(),
        }
    };
    #[cfg(not(unix))]
    let detail = "terminated without an exit code".to_string();

    eprintln!(
        "c17 test {name} [config: {config_name}] {detail}\n\
         --- program stdout ---\n{}\n--- program stderr ---\n{}",
        String::from_utf8_lossy(&out.stdout),
        String::from_utf8_lossy(&out.stderr),
    );
}

/// Compile `src` to assembly with `extra` options and return the text.
///
/// The default is `-O0`, so a test about an optimizer decision has to name
/// the level it is asking about.
pub fn asm_for_at(prefix: &str, src: &str, extra: &[&str]) -> String {
    let dir = plib::tmp::Builder::new()
        .prefix(prefix)
        .tempdir()
        .expect("tempdir");
    let c = dir.path().join("t.c");
    let s = dir.path().join("t.s");
    std::fs::write(&c, src).expect("write source");
    let mut args = vec!["-S"];
    args.extend_from_slice(extra);
    args.extend_from_slice(&[c.to_str().unwrap(), "-o", s.to_str().unwrap()]);
    let out = run_c17(&args);
    assert!(out.success, "compile failed: {}", out.stderr);
    std::fs::read_to_string(&s).expect("read asm")
}

/// The symbol prefix `asm` uses, read off a symbol it is known to define.
///
/// Mach-O spells every C identifier with a leading underscore. Reading the
/// prefix off the output is right both for a test that names a `--target`
/// and for one compiled for the host; `cfg!(target_os)` is wrong for the
/// first and a hardcoded `""` is wrong for the second. The
/// `-fgnu89-inline` test has now been wrong in both directions, each time
/// passing on Linux and failing only on macOS CI.
pub fn asm_prefix(asm: &str, defined: &str) -> &'static str {
    let mangled = format!("_{defined}:");
    if asm.lines().any(|l| l.trim_start() == mangled) {
        "_"
    } else {
        ""
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn outcome_distinguishes_exit_reject_and_link() {
        assert_eq!(
            build_and_run("outcome_ok", "int main(void) { return 0; }\n", &[]),
            Outcome::Exited(0)
        );
        assert_eq!(
            build_and_run("outcome_nz", "int main(void) { return 7; }\n", &[]),
            Outcome::Exited(7)
        );
        assert!(matches!(
            build_and_run(
                "outcome_reject",
                "int main(void) { return undeclared; }\n",
                &[]
            ),
            Outcome::Rejected(ref s) if s.contains("undeclared")
        ));
        assert!(matches!(
            build_and_run(
                "outcome_link",
                "extern int missing_sym(void); int main(void) { return missing_sym(); }\n",
                &[]
            ),
            Outcome::LinkFailed(_)
        ));
    }

    #[test]
    fn named_c_suite_runs_all_subtests() {
        run_named_c_suite(
            "named_suite_self_test",
            r#"
            static int sub_add(void) { C17_CHECK(1 + 2 == 3); return 0; }
            static int sub_mul(void) { C17_CHECK(6 * 7 == 42); return 0; }
            int main(void) {
                C17_RUN(sub_add);
                C17_RUN(sub_mul);
                C17_SUMMARY();
            }
            "#,
        );
    }

    #[test]
    fn unified_asm_probe_and_scratch_self_test() {
        let (_dir, path) = scratch("probe_self.c", "int leaf(int x) { return x + 1; }\n");
        let src = std::fs::read_to_string(&path).unwrap();
        let asm = asm_probe::asm_for("probe_self", asm_probe::X86_64_LINUX, &src);
        asm_probe::assert_body_contains(&asm, "leaf", "ret", "leaf returns");
        assert!(asm_probe::count_in_body(&asm, "leaf", "ret") >= 1);
        assert!(asm_probe::section_of(&asm, "leaf").is_some());
        assert!(!asm_probe::asm_symbol("leaf").is_empty());
        assert!(asm_probe::asm_prefix(&asm, "leaf").is_empty());
        assert!(!asm_probe::calls_any(&asm, &["printf"]));
        assert!(asm_probe::mentions(&asm, "leaf"));
        let su = asm_probe::stack_use("probe_su", asm_probe::X86_64_LINUX, &src, &["-O2"]);
        assert!(su.contains_key("leaf"));
        let _ = asm_probe::host_asm("probe_host", &src);
        let diag_file = _dir.path().join("diag_self.c");
        std::fs::write(&diag_file, "/* expected-no-diagnostics */\nint ok = 1;\n").unwrap();
        diag_check::check_diag_file(&diag_file, &[]);
    }

    #[test]
    fn stack_use_reads_each_functions_record() {
        let src = "int leaf(int x) { return x + 1; }\n\
                   int g(int);\n\
                   int calls(int x) { return g(x) + g(x + 1); }\n";
        let x86 = asm_probe::stack_use("stack_use_probe", asm_probe::X86_64_LINUX, src, &["-O2"]);
        // A leaf at -O2: the return address and the saved %rbp.
        assert_eq!(x86["leaf"], 16, "{x86:?}");
        assert!(x86["calls"] >= 16, "{x86:?}");
        let a64 = asm_probe::stack_use(
            "stack_use_probe_a64",
            asm_probe::AARCH64_LINUX,
            src,
            &["-O2"],
        );
        assert!(
            a64.contains_key("leaf") && a64.contains_key("calls"),
            "{a64:?}"
        );
    }
}
