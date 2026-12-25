#!/usr/bin/env bash
#
# Open-ended rotating-seed differential fuzzer gate for c17 (TEST-1).
#
# Generates bounded batches of UB-free C programs with rotating seeds, compiles
# each with c17 (-O0 and -O2, with C17_VERIFY_REGALLOC=1) and a reference
# compiler (gcc, plus clang when installed), and compares outputs. Exits 0 on
# clean completion and non-zero on any mismatch, crash, or verifier error.
#
# Usage:
#   cc/scripts/c17_fuzz.sh [--seeds N] [--start-seed S] [--c17 PATH]
#
set -euo pipefail

SEEDS=10
START_SEED=1
C17_BIN="${C17_BIN:-}"

while [[ $# -gt 0 ]]; do
    case "$1" in
        --seeds)
            SEEDS="$2"
            shift 2
            ;;
        --start-seed)
            START_SEED="$2"
            shift 2
            ;;
        --c17)
            C17_BIN="$2"
            shift 2
            ;;
        *)
            echo "usage: $0 [--seeds N] [--start-seed S] [--c17 PATH]" >&2
            exit 2
            ;;
    esac
done

SCRIPT_DIR="$(cd "$(dirname "$0")" && pwd)"
REPO_ROOT="$(cd "$SCRIPT_DIR/../.." && pwd)"

if [[ -z "$C17_BIN" ]]; then
    if [[ -x "$REPO_ROOT/target/release/c17" ]]; then
        C17_BIN="$REPO_ROOT/target/release/c17"
    elif [[ -x "$REPO_ROOT/target/debug/c17" ]]; then
        C17_BIN="$REPO_ROOT/target/debug/c17"
    else
        echo "c17_fuzz.sh: no c17 binary found; build with 'cargo build -p posixutils-cc --bin c17' or pass --c17" >&2
        exit 2
    fi
fi

if ! command -v python3 >/dev/null 2>&1; then
    echo "c17_fuzz.sh: python3 is required" >&2
    exit 2
fi

if ! command -v gcc >/dev/null 2>&1; then
    echo "c17_fuzz.sh: gcc is required as the reference oracle" >&2
    exit 2
fi

export C17_VERIFY_REGALLOC=1

python3 - "$C17_BIN" "$START_SEED" "$SEEDS" <<'PY'
import os
import random
import shutil
import subprocess
import sys
import tempfile

c17_bin = sys.argv[1]
start_seed = int(sys.argv[2])
num_seeds = int(sys.argv[3])
has_clang = shutil.which("clang") is not None


def gen_expr(rng, depth, nvars):
    if depth == 0:
        pick = rng.randrange(6)
        if pick == 0:
            return f"v{rng.randrange(nvars)}"
        if pick == 1:
            return f"(uint64_t)(int8_t)v{rng.randrange(nvars)}"
        if pick == 2:
            return f"(uint64_t)(uint8_t)v{rng.randrange(nvars)}"
        if pick == 3:
            return f"(uint64_t)(int16_t)v{rng.randrange(nvars)}"
        if pick == 4:
            return f"(uint64_t)(int32_t)v{rng.randrange(nvars)}"
        return f"{rng.randrange(0, 65536)}ULL"
    a = gen_expr(rng, depth - 1, nvars)
    b = gen_expr(rng, depth - 1, nvars)
    op = rng.randrange(12)
    if op == 0:
        return f"({a} + {b})"
    if op == 1:
        return f"({a} - {b})"
    if op == 2:
        return f"({a} * {b})"
    if op == 3:
        return f"({a} ^ {b})"
    if op == 4:
        return f"({a} & {b})"
    if op == 5:
        return f"({a} | {b})"
    if op == 6:
        return f"({a} << ({b} & 63U))"
    if op == 7:
        return f"({a} >> ({b} & 63U))"
    if op == 8:
        return f"safe_udiv64({a}, {b})"
    if op == 9:
        return f"safe_umod64({a}, {b})"
    if op == 10:
        return f"(uint64_t)safe_sdiv32((int32_t){a}, (int32_t){b})"
    cmp_op = rng.choice(["<", "<=", ">", ">=", "==", "!="])
    c = gen_expr(rng, 0, nvars)
    return f"((({a}) {cmp_op} ({b})) ? ({c}) : (~({a})))"


def gen_program(seed, nfuncs=25):
    rng = random.Random(seed)
    lines = [
        "#include <stdint.h>",
        "#include <stdio.h>",
        "static uint64_t safe_udiv64(uint64_t a, uint64_t b) { return b ? a / b : a; }",
        "static uint64_t safe_umod64(uint64_t a, uint64_t b) { return b ? a % b : a; }",
        "static int32_t safe_sdiv32(int32_t a, int32_t b) {",
        "    if (b == 0 || (a == (-2147483647 - 1) && b == -1)) return a;",
        "    return a / b;",
        "}",
    ]
    for f in range(nfuncs):
        lines.append(
            f"__attribute__((noinline)) static uint64_t fn_{f}(uint64_t v0, uint64_t v1, uint64_t v2, uint64_t v3) {{"
        )
        lines.append("    uint64_t acc = v0 ^ 0x9e3779b97f4a7c15ULL;")
        for step in range(4):
            expr = gen_expr(rng, 2, 4)
            lines.append(f"    uint64_t t{step} = {expr};")
            lines.append(f"    acc = (acc * 1315423911ULL) ^ t{step};")
            lines.append(f"    v{step % 4} ^= t{step};")
        lines.append("    return acc;")
        lines.append("}")
    lines.append("int main(void) {")
    lines.append("    uint64_t s = 0x123456789abcdef0ULL;")
    for f in range(nfuncs):
        a, b, c, d = (rng.getrandbits(64) for _ in range(4))
        lines.append(
            f"    s ^= fn_{f}(0x{a:016x}ULL ^ s, 0x{b:016x}ULL, 0x{c:016x}ULL, 0x{d:016x}ULL);"
        )
    lines.append('    printf("%016llx\\n", (unsigned long long)s);')
    lines.append("    return 0;")
    lines.append("}")
    return "\n".join(lines) + "\n"


def compile_and_run(cmd, exe_path):
    r = subprocess.run(cmd, capture_output=True, text=True, timeout=60)
    if r.returncode != 0:
        raise RuntimeError(f"compile failed ({cmd}):\n{r.stderr}")
    run = subprocess.run([exe_path], capture_output=True, text=True, timeout=30)
    if run.returncode != 0:
        raise RuntimeError(f"execution failed ({cmd}): rc={run.returncode}\n{run.stderr}")
    return run.stdout.strip()


passed = 0
with tempfile.TemporaryDirectory(prefix="c17_fuzz_") as tmp:
    for seed in range(start_seed, start_seed + num_seeds):
        src = gen_program(seed)
        c_path = os.path.join(tmp, f"seed_{seed}.c")
        with open(c_path, "w", encoding="utf-8") as fp:
            fp.write(src)

        gcc_exe = os.path.join(tmp, f"gcc_{seed}")
        ref = compile_and_run(["gcc", "-O2", "-w", c_path, "-o", gcc_exe], gcc_exe)

        if has_clang:
            cl_exe = os.path.join(tmp, f"clang_{seed}")
            cl_out = compile_and_run(["clang", "-O2", "-w", c_path, "-o", cl_exe], cl_exe)
            if cl_out != ref:
                print(f"seed {seed}: generator control mismatch gcc={ref} clang={cl_out}", file=sys.stderr)
                sys.exit(1)

        for opt in ("-O0", "-O2"):
            c17_exe = os.path.join(tmp, f"c17_{seed}_{opt.lstrip('-')}")
            got = compile_and_run([c17_bin, opt, "-w", c_path, "-o", c17_exe], c17_exe)
            if got != ref:
                print(f"FAIL seed={seed} opt={opt}: c17={got} expected={ref}", file=sys.stderr)
                sys.exit(1)

        passed += 1

print(f"c17_fuzz: {passed}/{num_seeds} seeds passed (gcc" + ("+clang" if has_clang else "") + " vs c17 -O0/-O2 + regalloc verifier)")
PY
