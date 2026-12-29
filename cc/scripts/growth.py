#!/usr/bin/env python3
# SPDX-License-Identifier: MIT
"""Linux compiler scaling probes. Run from the repository root."""
import os
import resource
import subprocess
import sys
import tempfile
import time
from pathlib import Path


def sources(n):
    indices = range(n)
    yield "macros", "#define F(x) ((x)+1)\nunsigned a[]={" + "F(1)," * n + "};"
    yield "nested", "unsigned f(unsigned x){return " + "(1u+" * n + "x" + ")" * n + ";}"
    yield "init", "unsigned a[]={" + "1," * n + "};"
    start = "unsigned f(unsigned x){"
    yield "switch", start + "switch(x){" + "".join(
        f"case {i}:return {i*i%257};" for i in indices) + "}return x;}"
    yield "joins", start + "".join(
        f"if(x=={i})x+=7;" for i in indices) + "return x;}"
    yield "inline", "static inline unsigned f0(unsigned x){return x;}\n" + "".join(
        f"static inline unsigned f{i+1}(unsigned x){{return f{i}(x)+1;}}\n"
        for i in indices) + start + f"return f{n}(x);}}"
    yield "locals", start + "".join(
        f"volatile unsigned a{i}=x+{i};x^=a{i};" for i in indices) + "return x;}"


def measure(cc, name, n, source, root):
    src, asm = root / "probe.c", root / "probe.s"
    src.write_text(source)
    cmd = [cc, "-O2", "--stats", "-S", str(src), "-o", str(asm)]
    with (root / "log").open("w+") as log:
        start = time.monotonic()
        with subprocess.Popen(cmd, stderr=log) as p:
            _, status, usage = os.wait4(p.pid, 0)
            p.returncode = os.waitstatus_to_exitcode(status)
        elapsed = time.monotonic() - start
        log.seek(0)
        stats = log.read()
        if p.returncode:
            sys.exit(f"{name} {n}: {stats}")
    # Smallest passing power-of-two reservation, not exact stack use.
    stack = 128
    while True:
        env = dict(os.environ, RUST_MIN_STACK=str(stack * 1024))
        result = subprocess.run(cmd, env=env, stderr=subprocess.PIPE, text=True)
        if not result.returncode:
            break
        if "stack overflow" not in result.stderr and "overflowed its stack" not in result.stderr:
            sys.exit(f"{name} {n}: stack probe: {result.stderr}")
        stack *= 2
        if stack > 262144:
            sys.exit(f"{name} {n}: stack probe failed")
    ir = [line.split()[-1] for line in stats.splitlines() if line.startswith("IR ")]
    if len(ir) != 3:
        sys.exit("expected three --stats IR counts")
    caps = stats.count("did not reach a fixed point")
    print(name, n, f"{elapsed:.4f}", usage.ru_maxrss, stack, asm.stat().st_size,
          *ir, caps, flush=True)
    if caps:
        print(stats, file=sys.stderr)


if __name__ == "__main__":
    if len(sys.argv) < 3:
        sys.exit("usage: growth.py C17 MAX_EXPONENT [CASE ...]")
    if int(sys.argv[2]) < 8 or set(sys.argv[3:]) - dict(sources(1)).keys():
        sys.exit("expected exponent >= 8 and known probe names")
    resource.setrlimit(resource.RLIMIT_CORE, (0, 0))
    print("case n seconds rssKiB stackKiB asmBytes linear ssa lowered caps")
    with tempfile.TemporaryDirectory() as tmp:
        for exponent in range(8, int(sys.argv[2]) + 1):
            size = 1 << exponent
            for case, text in sources(size):
                if sys.argv[3:] and case not in sys.argv[3:]:
                    continue
                measure(sys.argv[1], case, size, text, Path(tmp))
