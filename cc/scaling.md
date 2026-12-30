# Scaling checks

Run on Linux x86-64 from the repository root. Use release builds and a
quiet host. Absolute times are observations, never pass thresholds.

```sh
cc=target/release/c17
python3 cc/scripts/growth.py "$cc" 13
python3 cc/scripts/growth.py "$cc" 15 joins locals
cc/scripts/kernels.sh /path/to/v0.10.0/c17 "$cc"
CPYTHON_SRC=/path/to/configured/cpython cc/scripts/c17_frames.sh -c "$cc"
```

## Compiler

[growth.py](scripts/growth.py) doubles each source from 256 elements up
to the indicated power of two. It runs one timed `-O2 --stats -S`
translation per size, then retries with increasing worker stack limits.
Small-stack subprocesses deliberately overflow. The stack column is the
smallest successful reservation tested, starting at 128 KiB. Peak RSS
comes from Linux wait4. IR counts are instructions in emitted functions
after linearization, SSA optimization and lowering. The final column
counts fixed-point cutoffs, including searches before builtin settlement.

On an Intel Core Ultra 9 285K at `e87ac55d`, all seven shapes reached
8,192 with zero cutoffs. Nested expressions had the largest stack demand
(64 MiB at 8,192, doubling from 2 MiB at 256). The inline chain used
the most memory, about 418 MiB at 8,192. Its output grew linearly.
Global initializer and macro probes produce data with no function IR.

| Input | Elements | Seconds | Peak KiB | Linear IR | Lowered IR |
|---|---:|---:|---:|---:|---:|
| Joins | 8192 | 0.54 | 100444 | 114692 | 24578 |
| Joins | 16384 | 1.47 | 185152 | 229380 | 49154 |
| Joins | 32768 | 3.27 | 386728 | 458756 | 98306 |
| Volatile locals | 8192 | 0.33 | 89772 | 65540 | 40960 |
| Volatile locals | 16384 | 0.69 | 163764 | 131076 | 81920 |
| Volatile locals | 32768 | 1.77 | 338976 | 262148 | 163840 |

At `16e342d2` the last two locals cases took 1.33 and 7.80 seconds.
About 67% of perf samples at 32,768 were in `LocalRegions::conflicts`.
Above 2,048 locals the allocator now uses disjoint lifetime intervals
and a heap per slot shape and protection class. The ordinary exact
matrix stays within 512 KiB of bits. The forward walk stores sparse
sets and allows four million propagated memberships before conservatively
keeping every local live. This can increase frames. Charging the full
blocks × locals product up front grew a 6,000-scope frame from 48 to
96,032 bytes at `-O0`. Charging actual propagation kept it at 48.
See [stack usage tests](tests/driver/stack_usage.rs) and
[scaling tests](tests/opt/scaling.rs).

## Generated code

[kernels.sh](scripts/kernels.sh) checks results against GCC using one
separately compiled driver. Each row lists GCC 13.3, release v0.10.0
(`ebb93118`) and `e87ac55d`, in that order. All use `-O2`. Times are
median process CPU milliseconds over three runs of 1,024 calls on
65,536 unsigned words. The driver also tests 8,192, 16,384 and 32,768.
Count static instructions from the back edge's target through the branch,
including any skipped exit jump inside that range.

| Loop | Frame bytes | .text bytes | Loop instructions | ms |
|---|---|---|---|---|
| Rolling hash | 8 / 32 / 32 | 54 / 88 / 54 | 5 / 21 / 8 | 49.86 / 48.39 / 49.85 |
| Threshold count | 8 / 32 / 32 | 54 / 92 / 59 | 7 / 22 / 10 | 13.77 / 35.75 / 23.97 |
| Indexed sum | 8 / 32 / 48 | 64 / 106 / 71 | 6 / 29 / 10 | 22.43 / 48.89 / 23.94 |

No inner-loop calls or spills appeared in the candidate. The indexed
sum saves three callee-saved registers in the prologue. Counting is
slower than GCC but doubling the input roughly doubles CPU time.

The frame corpus used CPython 3.12.12 (`4a5632fbf9b`) and every 25th GCC
execute test (`b6ae4436`). Compare only functions emitted by both tools.
This script omits failed translations and does not qualify either package.
The release summed 657,824 bytes against GCC's 379,072 over 6,653 matches.
The candidate summed 476,616 against 382,552 over 6,703. The interpreter
loop used 480 bytes in the release, 448 now and 432 in GCC.

GCC torture case `pr20621-1` isolated the largest excess. One indexed
read caused copies of a 64 KiB argument. Before the fix, both x86-64
frames were 65,584 bytes. AArch64 used 65,584 and 196,656. Both now
use 16 bytes per frame and emit no memcpy. Only a full private snapshot
with a single ordinary read and no intervening side effects qualifies.
[Execution tests](tests/opt/memopt_blockops.rs) check that writes to the
source cannot change the parameter. These are Linux observations.
AArch64 frame measurements use cross compilation.

## Generated PostgreSQL parser

The [Debian 17.12 build](debian.md) on amd64 exposed a different
large join in `src/backend/parser/gram.c`. Its 2,040,467 linear IR
instructions included a parser function with 3,001 blocks. Sampling
during a compile that ran for over four minutes put the hot loop in
SCCP's phi transfer. Each incoming edge and operand could rescan the
entire list. The sparse solver now batches updates for phis wider than
16 inputs. One replay of the logged command with `--stats` took 13.8 s
and produced a byte-identical object (43,145 lowered instructions).
Both observations were under concurrent package builds. Use
`wide_phi_updates_share_one_scan` for a load-independent work check.
