# Debian package qualification

Section F uses Debian 13 (trixie) main. The [snapshot](https://snapshot.debian.org/archive/debian/20261225T000000Z/dists/trixie/)
and [source versions](scripts/debian/sources) fix the inputs. Both
architectures used a mirror serving the same signed InRelease, SHA-256
`bfacad4ca61899ce20d4a0d439f29339f66541561b67506364efb88e27dee870`.
The build host was Linux x86-64. All arm64 results here use QEMU user
emulation and cannot qualify a native release under section G.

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
        docker exec -u builder "$id" nice /work/build "$package" "$compiler" \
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

## Reviewed differences

* **zlib** uses Debian's `nobiarch` profile on amd64. The default recipe
  additionally invokes `-m32` for i386. Only the native 64-bit ABI
  qualifies. Check the static, shared and large-file tests explicitly.
* **xz-utils** uses portable CRC on amd64. All three configuration
  headers differed from GCC only in `HAVE_USABLE_CLMUL`. All 128
  defined dynamic symbol entries (types and versioned names) matched.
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
* **CPython** uses `nopgo nolto` for both architectures. Keep ordinary
  optimization, debug builds, hardening and tests. On amd64 the
  readline argument probe gets a warning with c17 and an error with
  GCC 14. Debian readline defines `_RL_FUNCTION_TYPEDEF`, so both
  builds select the same no-argument hooks in Modules/readline.c.

## Assembler decision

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
