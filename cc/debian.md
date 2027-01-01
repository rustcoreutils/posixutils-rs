# Debian package qualification

Debian package qualification uses Debian 13 (trixie) main. The [snapshot](https://snapshot.debian.org/archive/debian/20261225T000000Z/dists/trixie/)
and [source versions](scripts/debian/sources) fix the inputs. Both
architectures used a mirror serving the same signed InRelease, SHA-256
`bfacad4ca61899ce20d4a0d439f29339f66541561b67506364efb88e27dee870`.
The amd64 and first eight arm64 package builds ran from Linux x86-64
(using QEMU user emulation for those eight arm64 packages); arm64
`python3.13` was qualified natively on Linux AArch64.

## Reproduction

Run each architecture in a fresh, disposable Debian container. Build
from a clean checkout. The optional observer patch counts asm after
lowering without adding output to configure probes. Apply it only in a
throwaway checkout for the assembler study. The same scripts accept an
ordinary release binary for qualification without the IR counts.

```sh
git apply cc/scripts/debian/trace.patch
nice cargo build --locked --release -p posixutils-cc --bin c17
CC_aarch64_unknown_linux_gnu=aarch64-linux-gnu-gcc \
CARGO_TARGET_AARCH64_UNKNOWN_LINUX_GNU_LINKER=aarch64-linux-gnu-gcc \
    nice cargo build --locked --release -p posixutils-cc --bin c17 \
    --target aarch64-unknown-linux-gnu
```

Use an arm64 host or register QEMU with binfmt_misc for arm64.
Use `--init` to reap orphaned processes. Otherwise PostgreSQL recovery
test 017_shm can see a killed server as still running.
The bind mount must be writable by uid 1000. Keep the package trees,
logs and traces until review. The scripts refuse to reuse a build tree.
Run the following in Bash, setting `arch` to each of `amd64` and `arm64`.

```sh
set -eu
arch=amd64
C17_QEMU=0  # Set to 1 for arm64 under QEMU.
work=$(mktemp -d)
cp cc/scripts/debian/* "$work/"
case "$arch" in
    amd64) cp target/release/c17 "$work/compiler" ;;
    arm64) cp target/aarch64-unknown-linux-gnu/release/c17 "$work/compiler" ;;
esac
image=debian@sha256:3cda3ca472ce45507a5109c6a3907093e24d9ae67d55954c9a07a45665dafba2
id=$(docker run --rm --init -d --platform "linux/$arch" -v "$work:/work" "$image" sleep infinity)
trap 'docker stop "$id" >/dev/null' EXIT
docker exec "$id" nice /work/prepare
while IFS='=' read -r package version; do
    for compiler in gcc c17; do
        docker exec -u builder -e C17_QEMU="$C17_QEMU" "$id" nice /work/build "$package" "$compiler" \
            >"$work/$package-$compiler.log" 2>&1
    done
done <cc/scripts/debian/sources
[[ ! -f "$work/zlib-c17/ir" ]] || cc/scripts/debian/count "$work"/*-c17
```

The boundary is `dpkg-buildpackage -b -us -uc`. Debian supplies the
patches, dependencies, compiler flags and package tests. Each build
sets CC and intercepts cc, gcc and their Debian target names on PATH.
Check the tab-separated `tools` log for actual compilations, host queries
and links. Check verbose build logs for absolute paths that bypass PATH.
Compare generated headers, test skips, installed artifacts and hardening
with a GCC control. A successful exit alone cannot verify a recipe that
ignores test failures.

## Qualification record

A pass requires a completed binary-package build and review of the
tests run by the recipe or the supplements below. Counts include normal
Debian exclusions. They describe this snapshot only.

| Source | amd64 | arm64 | Evidence |
|---|---|---|---|
| zlib | Pass | Pass | Three explicit test OK markers |
| xz-utils | Pass | Pass | Normal 19/19, static 13/18, xzdec 3/18. Remaining tests skipped |
| libevent | Pass | Pass | 10/10 test runners |
| sqlite3 | Pass | Pass | 95 main tests, no errors |
| curl | Pass | Pass | OpenSSL 1,639 and GnuTLS 1,636 tests passed on each CPU |
| openssh | Pass | Pass | 742 unit tests on each CPU, compatibility and package checks |
| nginx | Pass | Pass | Three HTTP 200 responses |
| postgresql-17 | Pass | Pass | 229 main regressions on each CPU, plus package suites |
| python3.13 | Pass | Pass | Three variants, two matched shared failures on each CPU |

For PostgreSQL on both CPUs each compiler produced 22,001 test lines
starting with `ok` and the same eight `not ok` lines marked TODO
(four PTY skips and four SJIS restore expectations). The package
passed after adding a child reaper. Without one, both controls stopped
in recovery test 017_shm because a dead process remained visible.

The first eight packages on each CPU used the compiler at `fd878399` with
the observer. CPython needed the subsequent debugging changes in
`b7d5769c`. The original amd64 debug run failed the pretty-printer
tests. After the fix all 27 cases passed in a focused run with the CPU
resource enabled, then all five GDB test files passed in a fresh build.

Both amd64 CPython builds completed packaging. Debug passed 427 test
files and static passed 422. Shared passed 420 with two failures even
after retry. Check the individual results because the recipe tolerates
test failures. In both builds `test_dtrace` looks for probes in the
launcher while `readelf -n` shows all five in libpython. The freeze
test in `test_tools` fails to link the same 26 PyInit symbols.
Only those two shared failures qualify, and only when reproduced with
GCC on the same architecture.

On native Linux arm64 (`ubuntu-24.04-arm`), both `c17` and `gcc`
completed binary packaging (`dpkg-buildpackage -B`) with matching ELF
hardening (`ET_DYN`, `GNU_RELRO`, non-executable `GNU_STACK`, AArch64
`BTI`/`PAC`, stack checks and fortified libc calls). Both `build-static`
suites matched identically (`421` test files OK, `42,688` tests run,
`13` skipped, `1` resource-denied, `0` failures). Native arm64
`build-debug` completed `440/440` with zero failures, including
`test.test_gdb.test_pretty_print`,
`test.test_concurrent_futures.test_process_pool`, and
`test.test_multiprocessing_spawn.test_misc` at their original deadlines. Native arm64 `build-shared` reproduced the same two
Debian shared failures (`test_dtrace` and `test_tools`) on both
compilers.

Compare the staged libz, libevent, xz, sqlite3, curl, ssh, nginx and
postgres binaries with `readelf -Whldn --dyn-syms`. On amd64 both
compilers produced ET_DYN, GNU_RELRO, a non-executable GNU_STACK,
a stack check and fortified libc calls in each sample. All except
libz requested immediate binding. The first eight arm64 samples also
matched these checks and showed BTI with both compilers.
The number of fortified call sites can vary.

## Reviewed differences

* **zlib** uses Debian's `nobiarch` profile on amd64. The default recipe
  additionally invokes `-m32` for i386. Only the native 64-bit ABI
  qualifies. Check the static, shared and large-file tests explicitly.
* **xz-utils** uses portable CRC on amd64. All three configuration
  headers differed from GCC only in `HAVE_USABLE_CLMUL`. All 128
  defined dynamic symbol entries (types and versioned names) matched.
  On arm64 the portable path also matched the control's 128 entries
  and all three test configurations. The only probe differences were
  `HAVE_ARM64_CRC32` and `HAVE_GETAUXVAL`. The recipe checks for
  getauxval only after enabling Arm CRC.
* **SQLite** has no build-time test gate in this recipe. Run the upstream
  main suite against the non-amalgamated build. Deduplicate sources in
  the testfixture link command. Both GCC and c17 otherwise report
  duplicate FTS definitions.
* **nginx** runs Debian's core-simple test with the staged server on
  container loopback. The harness supplies a private config and manages
  the process in place of invoke-rc.d. This exercises requests after
  start, reload and restart. It does not test system service integration.
* **PostgreSQL** uses Clang for the additional LLVM bitcode only. Check
  native objects separately. The amd64 configuration uses the fallback
  population count without XSAVE and runtime AVX-512 selection.
  On arm64 GCC's arm_acle.h needs machine builtins c17 lacks, so
  PostgreSQL selects its portable CRC32C code.
* **CPython** uses `nopgo nolto` for both architectures. Keep ordinary
  optimization, debug builds, hardening and tests. On amd64 the
  readline argument probe gets a warning with c17 and an error with
  GCC 14. Debian readline defines `_RL_FUNCTION_TYPEDEF`, so both
  builds select the same no-argument hooks in Modules/readline.c.
  The GDB pretty-printer tests require native ptrace, so both amd64 and
  arm64 qualify them natively (rather than under QEMU user emulation).
  Debian requests non-PIE via GCC specs. c17 passes the specs to GCC
  with an explicit `-pie`, which takes precedence. Accept this additional
  protection with matching test results and required hardening. The
  amd64 minimal interpreter was ET_DYN with c17 and ET_EXEC with GCC.
  Both had RELRO, NX stack, stack checks and fortified calls without
  immediate binding.

### CPython under QEMU

For both compilers the arm64 test launcher in `debian/script.py`
keeps one worker for debug and uses six instead of one for static
and shared. This changes only scheduling. The build flags, test
selection and in-package deadlines stay the same. Run any timing
checks below separately from the package tree.

Both debug builds failed the forkserver and spawn variants of
`test_map_timeout` in `test_concurrent_futures.test_process_pool`.
Neither of the first two results arrived within five seconds. In
isolation both compilers passed forkserver and missed the spawn
deadline. For the approved timing check, copy the test package to
a separate directory named `scaled` and change only the sleep list
from `[0, 0, 6]` to `[0, 0, 60]` and the timeout from 5 to 50 in
`executor.py`'s `test_map_timeout`. From the directory containing
`scaled`, run each build's interpreter as follows.

```sh
"$python" -m unittest -v \
    scaled.test_process_pool.ProcessPoolForkserverProcessPoolExecutorTest.test_map_timeout \
    scaled.test_process_pool.ProcessPoolSpawnProcessPoolExecutorTest.test_map_timeout
```

Both debug interpreters passed both scaled tests. The test still
requires exactly two completed results and a timeout on the third.
Keep the package tests unchanged and require the original deadlines
on native arm64.

In `test_multiprocessing_spawn.test_misc.TestWait.test_wait_integer`
the child sleeps for three seconds. The full c17 debug run missed
the child exit deadline. The GCC run missed the earlier semaphore
deadline. An isolated debug run measured
5.34 seconds with c17 and 6.32 with GCC, above the five-second limit.
Both passed a separate copy changing only the first upper bound from
`expected + 2` to `expected + 7`. Keep the original lower bound, sentinel
and pipe results and both 0.4-second limits. Require the original
five-second bound on native arm64.

## Assembler decision

**Decision.** Keep the external assembler for this milestone. Direct
emission alone misses required inputs. A fallback retains the tool
dependency while adding two encoders and object writers. Full syntax
support costs too much code for this milestone. Revisit both assembly
and linking under the long-term goal of zero tool invocations.

[The observer](scripts/debian/trace.patch) records one line per
post-lowering module, counting inline asm operations in emitted
functions and runs of file-scope assembly. This includes machine builtins
lowered to asm. [The wrapper](scripts/debian/tool) counts assembler
calls independently, with instruction-like lines, CFI and source
locations in the final text input. The line counts are estimates.
Labels, multiline asm, aliases and directives prevent an exact
instruction count. Totals include probes, generated files, tests and
repeated compilation. One module may never reach the assembler.
One assembler input can also come from outside the C pipeline.

### Measured traffic

Run `scripts/debian/count` on the nine c17 build directories. Raw counts
modules containing inline or file-scope assembly. The next two columns
count individual operations and file-scope runs.

| amd64 source | Modules | Raw | Inline | File | as calls | .s/.S inputs | Host driver |
|---|---:|---:|---:|---:|---:|---:|---:|
| zlib | 89 | 0 | 0 | 0 | 89 | 0 | 24 |
| xz-utils | 716 | 6 | 24 | 12 | 716 | 0 | 411 |
| libevent | 217 | 0 | 0 | 0 | 217 | 0 | 103 |
| sqlite3 | 429 | 0 | 0 | 0 | 429 | 0 | 60 |
| curl | 3,304 | 10 | 50 | 0 | 3,304 | 0 | 925 |
| openssh | 1,601 | 2 | 32 | 0 | 1,601 | 0 | 818 |
| nginx | 327 | 4 | 6 | 0 | 327 | 0 | 126 |
| postgresql-17 | 1,775 | 84 | 1,166 | 0 | 1,794 | 0 | 638 |
| python3.13 | 9,321 | 87 | 396 | 3 | 9,342 | 9 | 4,163 |
| Total | 17,779 | 193 | 1,674 | 15 | 17,819 | 9 | 7,268 |

The amd64 assembler inputs contained about 30.5 million instruction
lines, 4.94 million CFI directives and 6.07 million source locations.
CPython builds `Python/asm_trampoline.S`. The remaining 31 extra
assembler calls match PostgreSQL C++ probes and JIT code (19) and
CPython's C++ extension tests (four per variant). C++ remains a host
tool responsibility.

### Design choices

The backends already have typed [x86](arch/x86_64/lir.rs) and
[Arm](arch/aarch64/lir.rs) instructions and
[shared directives](arch/lir.rs). A source inventory gives about 101
and 110 instruction variants plus 74 directives. A variant can hide
many encodings. Inline asm, file-scope text, symbolic expressions and
architecture directives still cross the text boundary. Keep textual
output for `-S` in every design.

These are planning ranges in additional implementation lines, excluding
tests, with no new dependencies. They assume only the three release
platforms. The ranges reflect the work below. Actual code
sizes depend on the supported syntax and relocation set.

| Design | Added LOC | External assembler use |
|---|---:|---|
| Existing text emission | 0 | Every object |
| Typed object emission alone | 9–17k | None for covered C. Unhandled text fails the package gate |
| Typed emission with whole-object fallback | 10–19k | Raw text, .s/.S, unhandled directives, encodings and forwarded options |
| Internal assembler plus writers | 25–50k+ | Zero within the supported syntax and option set |

* Budget roughly 4–8k for encoding and layout. x86 needs variable
  instruction lengths, prefixes, addressing, fixups and short/long
  branches. AArch64 needs immediate checks, paired page relocations,
  literal reach and convergence with [branch relaxation](arch/aarch64/relax.rs).
  Compare disassembly and relocated execution with system tools. Cover
  exact range boundaries, alignment and changing section sizes.
* Allow 3–5k for ELF64 and Mach-O writers. Track symbol binding, aliases,
  weak/common definitions, visibility, section attributes, COMDAT,
  PIC, GOT/PLT, TLS and addends. Test local, cross-object and shared
  references, archive extraction, tentative definitions and mixed
  GCC/Clang links. Mach-O needs its own sections, leading underscores,
  paired relocations, stubs and thread-local variable descriptors.
* Allow 2–4k for line tables, debug sections and relocations, CFI,
  unwind records and platform metadata. Test debugger breakpoints,
  stack walking, exception unwinding through C and hardening notes on
  native hosts. macOS debug assembly can currently use a driver.
* A fallback adds about 1–2k to classify unsupported constructs,
  preserve flags and restart emission before writing any output.
  Choose once per object. Inline text can redefine symbols, switch
  sections and change branch distances, so splicing independently
  assembled bytes is unsafe. Compare fallback and direct paths on
  identical inputs, including partial failures. Keep a reason counter.
* Full independence adds roughly 16–33k or more for a lexer, expressions,
  macros, local labels, target-specific assembly syntax and constraints,
  directives and diagnostics. Test inline substitutions, file-scope
  text and preprocessed and ordinary assembly against both GNU and
  Apple assemblers. Maintenance includes new instructions and assembler
  dialects whenever packages start using them.

All three replacements still need the host driver's library and startup
queries and link steps. Eliminating those is separate. The long-term
boundary permits target headers, startup objects, libc and runtime
libraries.
