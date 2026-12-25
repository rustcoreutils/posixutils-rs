//
// Copyright (c) 2025-2026 Jeff Garzik
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//
// Unwind tables: the CFI rules that let `backtrace()`, a debugger, a profiler
// or the C++ runtime walk out of a c17 function. They are part of the default
// output, like gcc's `-fasynchronous-unwind-tables`, not something `-g` adds.
//

use crate::common::{compile_and_run_aarch64_with, create_c_file, run_c17};

/// Every frame shape the prologue has: callee-saved general and FP registers
/// live across a call, `alloca` and a VLA moving the stack pointer after the
/// prologue, a frame past what one `stp` pre-index can allocate (and past the
/// 4 KiB a single `sub` immediate holds), an over-aligned local, a variadic
/// function, and a mid-function return. Each calls on, so every one of them
/// is a frame the unwinder has to step through. Its CFI is walked
/// instruction by instruction in process by `cc/tests/control_flow/unwind_asm.rs`.
const FRAMES: &str = include_str!("unwind_frames.c");

/// The runnable program: [`FRAMES`] beneath a `backtrace()` call. Each of
/// the first eight return addresses has to lie in the function that made the
/// call -- the nearest function start below it -- and the walk has to reach at
/// least the C library frame that called main. A count alone is not enough: a
/// walk with wrong rules reads garbage and can count as deep as a right one.
const BACKTRACE_MAIN: &str = r#"
int main(void);

__attribute__((noinline, noclone)) int depth(void) {
    void *frames[64];
    void *fns[] = { (void *)depth, (void *)pressure, (void *)dyn, (void *)big,
                    (void *)mid, (void *)aligned, (void *)varargs, (void *)main };
    int n = backtrace(frames, 64);
    if (n < 9)
        return 100 + n;
    for (int i = 0; i < 8; i++) {
        char *pc = frames[i], *best = 0;
        int which = -1;
        for (int j = 0; j < 8; j++) {
            char *start = fns[j];
            if (start <= pc && (!best || start > best)) {
                best = start;
                which = j;
            }
        }
        if (which != i)
            return 10 + i;
    }
    return 0;
}

int main(void) {
    return varargs(0, 16) + sink - sink;
}
"#;

fn backtrace_program() -> String {
    format!("#include <execinfo.h>\n{FRAMES}{BACKTRACE_MAIN}")
}

/// Build `src` for the host with exactly `opts` -- no `-g`, which the shared
/// helpers always add and which is not what turns unwind tables on -- and run
/// it.
fn run_host_plain(name: &str, src: &str, opts: &[&str]) -> i32 {
    let c = create_c_file(name, src);
    let dir = plib::tmp::Builder::new()
        .prefix(&format!("c17_{name}_"))
        .tempdir()
        .expect("tempdir");
    let exe = dir.path().join("a.out");
    let mut args = opts.to_vec();
    let (exe_s, c_s) = (
        exe.to_string_lossy().into_owned(),
        c.path().to_string_lossy().into_owned(),
    );
    args.extend_from_slice(&["-o", &exe_s, &c_s]);
    let r = run_c17(&args);
    assert!(r.success, "c17 failed for {name} {opts:?}:\n{}", r.stderr);
    std::process::Command::new(&exe)
        .status()
        .expect("run")
        .code()
        .unwrap_or(-1)
}

/// `backtrace()` walks every frame, without `-g`.
///
/// The prologue's rules were emitted only under `-g`, so a plain build had
/// `.cfi_startproc` and nothing else: every function claimed its return
/// address was still at the entry stack pointer. On aarch64 the walk stopped
/// after one frame; on x86-64 it read past the frame and invented thirty.
///
/// And with `-fstack-clash-protection`, whose probes move the stack pointer
/// in the prologue of `big` (on x86-64) and after `dyn`'s `alloca` and VLA.
#[test]
fn codegen_backtrace_walks_every_frame() {
    let src = backtrace_program();
    for opt in ["-O0", "-O2"] {
        for opts in [&[opt][..], &[opt, "-fstack-clash-protection"]] {
            assert_eq!(
                run_host_plain("backtrace", &src, opts),
                0,
                "host backtrace with {opts:?}"
            );
            if let Some(code) = compile_and_run_aarch64_with("backtrace", &src, opts, &[]) {
                assert_eq!(code, 0, "aarch64 backtrace with {opts:?}");
            }
        }
    }
}

/// With unwind tables off, an object has no `.eh_frame`; with `-g` as well
/// it keeps the rules for the debugger in `.debug_frame`, as gcc's does.
#[cfg(target_os = "linux")]
#[test]
fn codegen_no_unwind_tables_object_sections() {
    let c_file = create_c_file(
        "no_eh_frame",
        "int g(int);\nint f(int x) { return g(x) + 1; }\n",
    );
    let src = c_file.path().to_str().unwrap().to_string();
    let dir = plib::tmp::Builder::new()
        .prefix("c17_unwind_obj_")
        .tempdir()
        .expect("tempdir");
    let sections = |opts: &[&str]| -> String {
        let obj = dir.path().join("out.o");
        let obj = obj.to_str().unwrap();
        let mut args = vec!["-O2", "-c", "-o", obj];
        args.extend(opts);
        args.push(&src);
        let r = run_c17(&args);
        assert!(r.success, "{opts:?}: {}", r.stderr);
        let dump = std::process::Command::new("objdump")
            .args(["-h", obj])
            .output()
            .expect("failed to run objdump");
        String::from_utf8_lossy(&dump.stdout).into_owned()
    };
    let off = ["-fno-asynchronous-unwind-tables", "-fno-unwind-tables"];
    let plain = sections(&[]);
    assert!(plain.contains(".eh_frame"), "{plain}");
    let none = sections(&off);
    assert!(!none.contains(".eh_frame"), "{none}");
    assert!(!none.contains(".debug_frame"), "{none}");
    let debug = sections(&[off[0], off[1], "-g"]);
    assert!(!debug.contains(".eh_frame"), "{debug}");
    assert!(debug.contains(".debug_frame"), "{debug}");
}

/// `<unwind.h>` is the compiler's own header, from gcc's private include
/// directory, which c17 searches after every other: libbacktrace walks the
/// stack with `_Unwind_Backtrace` and `_Unwind_GetIPInfo` and degrades to
/// "no stack trace" without it. Each frame the walk reports has to be one
/// of the functions on the stack. (macOS's SDK has its own `<unwind.h>`.)
#[cfg(target_os = "linux")]
#[test]
fn codegen_unwind_h_walks_the_stack() {
    let src = r#"
#include <unwind.h>
#include <stdint.h>

struct walk { int n; uintptr_t ip[8]; };

static _Unwind_Reason_Code step(struct _Unwind_Context *ctx, void *arg) {
    struct walk *w = arg;
    int before = 0;
    uintptr_t ip = _Unwind_GetIPInfo(ctx, &before);
    if (ip && w->n < 8)
        w->ip[w->n++] = ip;
    return _URC_NO_REASON;
}

__attribute__((noinline)) int inner(struct walk *w) {
    w->n = 0;
    return _Unwind_Backtrace(step, w) == _URC_END_OF_STACK ? w->n : -1;
}

__attribute__((noinline)) int outer(struct walk *w) { return inner(w) + 1; }

static int within(uintptr_t ip, void *fn) {
    uintptr_t f = (uintptr_t)fn;
    return ip > f && ip - f < 256;
}

int main(void) {
    struct walk w;
    int n = outer(&w);
    if (n < 4) return 10 + n;
    if (!within(w.ip[0], (void *)inner)) return 2;
    if (!within(w.ip[1], (void *)outer)) return 3;
    if (!within(w.ip[2], (void *)main)) return 4;
    return 0;
}
"#;
    for opt in ["-O0", "-O2"] {
        assert_eq!(run_host_plain("unwind_h", src, &[opt]), 0, "at {opt}");
    }
}
