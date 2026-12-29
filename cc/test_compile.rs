//
// Copyright (c) 2025-2026 Jeff Garzik
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//
// In-process compilation for tests: one translation unit from source text to
// assembly through `driver` + `pipeline`, exercising the exact same option
// parsing and configuration assembly as `c17 -S` with diagnostics captured
// instead of printed.
//

use crate::arch::stack_usage::StackUsage;
use crate::diag;
use crate::driver;
use crate::pipeline::{self, Observer};
use crate::strings::StringTable;
use crate::token::preprocess_collecting;

/// The stack a compile runs on, as the driver's own compiler thread: the
/// front end recurses per nesting level, and the test harness's default
/// stack is too small for the deep cases.
const STACK_BYTES: usize = 256 * 1024 * 1024;

/// What compiling one translation unit produced, shaped like the
/// integration suite's `C17Run` so a case reads the same in either.
pub struct Compiled {
    /// Whether it compiled.
    pub success: bool,
    /// Every diagnostic line, as `c17` would print it to stderr, including
    /// the driver's final `c17: <name>.c: ...` line on failure.
    pub stderr: String,
    /// The assembly, if it compiled.
    pub asm: Option<String>,
    /// Each function's stack use, as `-fstack-usage` records it.
    pub stack_usage: Vec<StackUsage>,
}

/// The observer of a test compile: it keeps the stack use the back end
/// reports, which `c17 -fstack-usage` would write to a `.su` file.
#[derive(Default)]
struct Recorder {
    stack_usage: Vec<StackUsage>,
}

impl Observer for Recorder {
    fn generated(&mut self, stack_usage: &[StackUsage]) -> std::io::Result<()> {
        self.stack_usage = stack_usage.to_vec();
        Ok(())
    }
}

/// The body of [`compile`], on the compile thread.
fn compile_here(name: &str, src: &str, flags: &[&str]) -> Compiled {
    diag::capture_diagnostics();

    let source_name = format!("{name}.c");

    // Parse flags through the real driver pre-pass + clap parser so in-process
    // tests never drift from `c17`'s CLI handling.
    let mut raw = Vec::with_capacity(flags.len() + 2);
    raw.push("c17".to_string());
    raw.extend(flags.iter().map(|f| (*f).to_string()));
    raw.push(source_name.clone());

    let argv = driver::preprocess_args_from(raw)
        .unwrap_or_else(|e| panic!("test_compile: unsupported option: {e}"));
    let args = driver::try_parse(&argv)
        .unwrap_or_else(|e| panic!("test_compile: {}", driver::parse_error_text(&e, &argv)));

    assert!(
        args.ignored_options.is_empty(),
        "test_compile: unrecognized/ignored option(s): {:?}",
        args.ignored_options
    );
    assert!(
        args.other_language_options.is_empty(),
        "test_compile: non-C option(s): {:?}",
        args.other_language_options
    );

    driver::apply_thread_switches(&args);
    let resolved = driver::resolve_target(&args)
        .unwrap_or_else(|errs| panic!("test_compile: {}", errs.join("\n")));
    let target = resolved.target;
    let prefix_maps = args.prefix_maps();

    let pp_cfg = driver::preprocess_config(&args, &target);
    let mut strings = StringTable::for_c(args.strict);
    let (tokens, _) = pipeline::source_tokens(
        src.as_bytes(),
        &source_name,
        pp_cfg.trigraphs,
        false,
        args.comments(),
        &mut strings,
    );
    let (preprocessed, _) =
        preprocess_collecting(tokens, &target, &mut strings, &source_name, &pp_cfg);

    let opts = driver::codegen_options(
        &args,
        &target,
        &source_name,
        &prefix_maps.debug,
        resolved.code,
    );
    let mut recorder = Recorder::default();
    let result = pipeline::compile_tokens(preprocessed, &strings, &target, &opts, &mut recorder);

    diag::finish_unit();
    let mut diags = diag::take_captured_diagnostics();
    let asm = match result {
        Ok(asm) => asm,
        Err(e) => {
            diags.push(format!(
                "c17: {source_name}: {}",
                plib::diag::io_error_text(&e)
            ));
            None
        }
    };
    let mut stderr = diags.join("\n");
    if !stderr.is_empty() {
        stderr.push('\n');
    }
    Compiled {
        success: asm.is_some(),
        stderr,
        asm,
        stack_usage: recorder.stack_usage,
    }
}

/// Compile `src` as `<name>.c` with `flags`, as `c17 -S` would, on a thread
/// of its own so that no switch or count leaks between tests.
pub fn compile(name: &str, src: &str, flags: &[&str]) -> Compiled {
    let name = name.to_string();
    let src = src.to_string();
    let flags: Vec<String> = flags.iter().map(|f| f.to_string()).collect();
    std::thread::Builder::new()
        .stack_size(STACK_BYTES)
        .spawn(move || {
            let flags: Vec<&str> = flags.iter().map(String::as_str).collect();
            compile_here(&name, &src, &flags)
        })
        .expect("failed to start the compile thread")
        .join()
        .unwrap_or_else(|panic| std::panic::resume_unwind(panic))
}

// The assertions below have the names and signatures of the integration
// suite's `tests/common` helpers they replace, so a case moves between the
// two without being rewritten.

/// Compile `content` and require it to be rejected with a diagnostic
/// mentioning `expected`.
#[track_caller]
pub fn compile_expect_error(name: &str, content: &str, expected: &str) {
    let stderr = compile_rejected(name, content);
    assert!(
        stderr.contains(expected),
        "'{name}' was rejected, but no diagnostic mentioned {expected:?}.\nstderr:\n{stderr}"
    );
}

/// Compile `content`, require it to be rejected, and return every diagnostic.
#[track_caller]
pub fn compile_rejected(name: &str, content: &str) -> String {
    compile_rejected_with(name, content, &[])
}

/// [`compile_rejected`] with command-line options.
#[track_caller]
pub fn compile_rejected_with(name: &str, content: &str, extra: &[&str]) -> String {
    let c = compile(name, content, extra);
    let stderr = c.stderr;
    assert!(
        !c.success,
        "'{name}' should have been rejected but compiled cleanly.\nSource:\n{content}\nstderr:\n{stderr}"
    );
    stderr
}

/// Compile `content` and require it to be accepted.
#[track_caller]
pub fn compile_expect_ok(name: &str, content: &str) {
    compile_accepted(name, content, &[]);
}

/// Compile `content`, require it to be accepted, and return every diagnostic.
#[track_caller]
pub fn compile_accepted(name: &str, content: &str, extra: &[&str]) -> String {
    let c = compile(name, content, extra);
    let stderr = c.stderr;
    assert!(
        c.success,
        "'{name}' should have compiled, but was rejected.\nSource:\n{content}\nstderr:\n{stderr}"
    );
    stderr
}

/// Compile `content` and require it to be accepted with a diagnostic
/// mentioning `expected`.
#[track_caller]
pub fn compile_expect_warning(name: &str, content: &str, expected: &str) {
    let stderr = compile_accepted(name, content, &[]);
    assert!(
        stderr.contains(expected),
        "'{name}' compiled, but no diagnostic mentioned {expected:?}.\nstderr:\n{stderr}"
    );
}

/// Compile `content` with options, require it to be accepted, and return
/// every diagnostic.
#[track_caller]
pub fn compile_expect_warning_with(name: &str, content: &str, extra: &[String]) -> String {
    let extra: Vec<&str> = extra.iter().map(String::as_str).collect();
    compile_accepted(name, content, &extra)
}

/// Compile `content` and require it to be accepted without a diagnostic
/// mentioning `forbidden`.
#[track_caller]
pub fn compile_expect_no_diagnostic(name: &str, content: &str, forbidden: &str) {
    let stderr = compile_accepted(name, content, &[]);
    assert!(
        !stderr.contains(forbidden),
        "'{name}' compiled, but a diagnostic mentioned {forbidden:?}.\nstderr:\n{stderr}"
    );
}

/// The warnings a translation unit that must compile draws, each as
/// `line:col: message` -- for a test that has to see every one, where it
/// points, and that there are no others.
#[track_caller]
pub fn compile_warnings(name: &str, src: &str, flags: &[&str]) -> Vec<String> {
    let c = compile(name, src, flags);
    assert!(c.success, "'{name}' should have compiled:\n{}", c.stderr);
    let prefix = format!("{name}.c:");
    c.stderr
        .lines()
        .filter_map(|l| l.strip_prefix(&prefix))
        .filter_map(|l| {
            let (at, msg) = l.split_once(": warning: ")?;
            Some(format!("{at}: {msg}"))
        })
        .collect()
}

/// The assembly of a translation unit that must compile.
#[track_caller]
pub fn asm_for(name: &str, src: &str, flags: &[&str]) -> String {
    let c = compile(name, src, flags);
    match c.asm {
        Some(asm) => asm,
        None => panic!(
            "'{name}' should have compiled:\n{}\nSource:\n{src}",
            c.stderr
        ),
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn captures_errors_and_warnings() {
        let c = compile("t", "int f(void) { return undeclared; }\n", &[]);
        assert!(!c.success);
        assert!(c.stderr.contains("t.c:1:"), "{}", c.stderr);
        assert!(c.stderr.contains("error: "), "{}", c.stderr);
        assert!(c.stderr.contains("c17: t.c: "), "{}", c.stderr);

        let src = "int f(void) { int a[2] = {1, 2, 3}; return a[0]; }\n";
        let warned = compile("w", src, &[]);
        let quiet = compile("w", src, &["-w"]);
        assert!(warned.success && quiet.success);
        assert!(warned.stderr.contains("warning: "), "{}", warned.stderr);
        assert!(quiet.stderr.is_empty(), "{}", quiet.stderr);
    }

    #[test]
    fn switches_stay_on_their_thread() {
        // -fpermissive turns an implicit declaration into a warning, and must
        // not leak into the next compile.
        let src = "int main(void) { return f(); }\n";
        assert!(compile("p", src, &["-fpermissive"]).success);
        assert!(!compile("p", src, &[]).success);
    }

    #[test]
    fn strict_diagnostics_stay_with_the_invocation() {
        let src = "int a[0];\n";
        assert!(!compile("strict", src, &["--strict", "-pedantic-errors"]).success);
        assert!(compile("strict", src, &["--strict"])
            .stderr
            .contains("zero-size"));
        assert!(compile("strict", src, &[]).stderr.is_empty());
    }

    #[test]
    fn produces_assembly() {
        let asm = asm_for("a", "int add(int a, int b) { return a + b; }\n", &["-O2"]);
        assert!(asm.contains("add"), "{asm}");
    }

    #[test]
    fn shares_real_driver_flag_semantics() {
        // Verify `-pthread` (`_REENTRANT`) and `-fstack-protector` (`__SSP__`)
        // reach in-process compilation through the shared driver parser.
        let src =
            "#if !defined(_REENTRANT) || !defined(__SSP__)\n#error missing\n#endif\nint ok;\n";
        let c = compile("driver_parity", src, &["-pthread", "-fstack-protector"]);
        assert!(c.success, "{}", c.stderr);
    }
}

#[test]
fn invocation_isolation() {
    use crate::builtins;
    assert!(
        !compile_here(
            "bad",
            "int x = ;",
            &[
                "-w",
                "-ffreestanding",
                "-fgnu89-inline",
                "-fpermissive",
                "-fno-builtin-abs"
            ]
        )
        .success
    );
    assert!(diag::permissive() && builtins::freestanding() && builtins::gnu89_inline());
    let good = compile_here("good", "#warning visible\nint x;", &[]);
    assert!(
        good.success && good.stderr.contains("visible"),
        "{}",
        good.stderr
    );
    assert!(!diag::permissive() && !builtins::freestanding() && !builtins::gnu89_inline());
    assert!(!builtins::bare_builtin_disabled("abs"));
}
