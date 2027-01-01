# c17

Build a small, understandable Rust compiler for [POSIX.1-2024 c17](https://pubs.opengroup.org/onlinepubs/9799919799/utilities/c17.html)
and ISO/IEC 9899:2018. Keep the broadly useful ideas in modern compilers,
minimize the amount of code we must maintain, and make the flow of data
and control easy to follow. Avoid pathological compilation and generated
code. Peak speed is secondary.

**Status** — Native code generation and hosted C17 compilation work on
Linux x86-64, Linux AArch64 and macOS arm64. Use `c17 --strict` for C17
translation and namespace rules and pedantic extension diagnostics. It
enables all nine trigraphs before splicing, defines `__STRICT_ANSI__`,
protects ordinary names such as `linux`, `unix`, `typeof` and `asm`, and
requires declarations for bare library calls. Pass `--strict` to both steps
when compiling via `-E` and `.i`. Plain `c17` retains its compatibility
defaults. See [implementation-defined behavior](IMPLEMENTATION.md) for
Annex J.3 choices, per-ABI numeric limits and host dependencies, and
[conformance inventory](conformance.md) for per-clause test evidence.

Under `--strict`, supported extensions such as zero-length arrays,
`sizeof(void)`, statement expressions, range designators and binary
constants produce warnings unless marked with GNU `__extension__`. Add
`-pedantic-errors` to reject them. System header warnings follow the
existing suppression rules. See
[the diagnostic tests](tests/driver/conformance.rs) and
[gap regressions](tests/driver/conformance_gaps.rs) for the checked cases.

## Build and inspect

Run from the repository root. Native builds use the host assembler `as`
and link driver `cc`, system headers, libraries and startup files. The
compiler generates assembly itself. Cross-target output stops at `-S`.
Use a matching sysroot for target headers.

```sh
cargo build --locked --release -p posixutils-cc
(
work=$(mktemp -d) || exit 1
trap 'rm -f "$work/example"; rmdir "$work"' EXIT
printf 'int main(void){return 0;}\n' | target/release/c17 - -o "$work/example"
"$work/example"
)
printf 'int f(int x){return x+0;}\n' | target/release/c17 -O2 --dump-ir=all --dump-ir-func f -
```

`-E` writes preprocessed source. A `.i` input has already been preprocessed.
`-S` writes assembly, `-c` an object file. `--dump-tokens` and `--dump-ast`
stop early. `-fsyntax-only` reaches linearization, so it sees diagnostics
from that stage too. Use `--stats` for counts and `-fstack-usage` for frame
sizes. Use `--dump-ir=optimized-ssa` to inspect optimization before target
mapping. Bare `--dump-ir` still shows mapped IR. [IR stages and dump semantics](ir/README.md#pipeline).

Use `-g -Og` for optimized debugging. As at `-g -O0`, named parameters
and locals keep stack slots so GDB can inspect them. DWARF includes
file-scope typedefs, record tags and named bit-fields in native storage
order. When several typedefs name one record, pointer types use the
first file-scope alias. Other optimization levels can lose variable
locations.

## What the executable accepts today

- `#pragma STDC FENV_ACCESS ON` or its `_Pragma` equivalent enables
  dynamic rounding for the whole function, even in a nested block.
  Inlining carries that policy into the caller. At file scope, OFF
  and DEFAULT restore the command-line policy for later definitions.
  Static initializers, case bounds and immediate asm operands use
  translation-time rounding. Runtime conditions and casts preserve
  observable floating exceptions. The compiler leaves `__STDC_IEC_559__`
  and `__STDC_IEC_559_COMPLEX__` undefined. Neither Annex F nor Annex G
  is qualified across the compiler and host math library.
- One C17 language with GNU extensions. `-std=` accepts C99, C11 and C17
  spellings without changing the language. C90 requests warn by default.
  Later revisions are rejected. Trigraph replacement requires `--trigraphs`
  or `--strict`. In compatibility mode some predefined names can collide
  with user identifiers; `--strict` isolates the standard namespace and
  diagnoses compatibility extensions (`-pedantic-errors` rejects them).
- Linux and macOS are the primary environments. `target.rs` also models
  FreeBSD. Parsing a triple, emitting assembly, and passing native runtime
  tests are separate levels of evidence.
- Both targets handle inline assembly, atomics, thread-local storage,
  vectors and variadic calls. The x86-64 headers cover SSE through SSE4.2
  and selected other features. AVX intrinsics are outside that coverage.
  AArch64 includes a subset of NEON. GNU nested functions and imaginary
  types are unsupported. See [extensions](../NONPOSIX.md#c17),
  [attributes](ATTR.md) and [builtins](BUILTIN.md).

## Follow one translation unit

| Question | Start here |
|---|---|
| What files, options and host commands are involved? | [main.rs](main.rs) `compile_main`, `process_file`, `build_link_line`, [driver/config.rs](driver/config.rs), [linkargs.rs](linkargs.rs) |
| Where do source bytes become tokens? | [pipeline.rs](pipeline.rs) `source_tokens`, [token/lexer.rs](token/lexer.rs), [token/preprocess.rs](token/preprocess.rs), `preprocess_macro.rs` and `preprocess_directive.rs` |
| Where are names bound and constraints checked? | [parse/parser.rs](parse/parser.rs), [symbol.rs](symbol.rs), [types.rs](types.rs), [constexpr.rs](constexpr.rs), [parse/stmt_check.rs](parse/stmt_check.rs) |
| Who orders the rest of compilation? | [pipeline.rs](pipeline.rs) `compile_tokens`. Its observer provides driver output and early exits. |
| How does the typed tree become executable operations? | [ir/linearize.rs](ir/linearize.rs), `linearize_*`, [abi](abi), [ir/ssa.rs](ir/ssa.rs) |
| Where do transformations run? | [opt.rs](opt.rs), then [arch/mapping.rs](arch/mapping.rs), then [ir/lower.rs](ir/lower.rs). See the [IR guide](ir/README.md). |
| How are locations assigned and assembly emitted? | [arch/regalloc.rs](arch/regalloc.rs), [allocation verifier](arch/regalloc/verify.rs), [arch/codegen.rs](arch/codegen.rs), the two targets' `regalloc.rs`, `codegen.rs` and `lir.rs` |
| Who else consumes the front end? | `cflow.rs`, `ctags.rs` and `cxref.rs` parse C independently of code generation. |

## Verification

Use the [conformance inventory](conformance.md) to find a clause, its
implementation owner, the expected result and the exact integration test.
It separates portable behavior from diagnostics, implementation choices,
optional facilities and compatibility extensions.

```sh
cargo test --locked --release -p posixutils-cc
C17_VERIFY_IR_EACH=1 C17_TEST_REQUIRE=aarch64,clang \
  cargo test --locked --release -p posixutils-cc --features test_matrix
```

The second command is for a provisioned Linux host. On x86-64 install
Clang, AArch64 cross GCC, target headers and QEMU. The environment requests
required tools in helpers that honor it and enables extra IR checks after
changed passes. The [matrix helper](tests/common/mod.rs) defaults to
`-O0` and `-O2`. The feature adds `-g`, `-O1` and `-g -O2`. Individual
tests can select their own configurations. Run heavy suites separately.

For a fix, include a failing example and an end-to-end regression in
`cc/tests/`. For changes in `ir/`, `token/` or `parse/` also test the rule
at its owner. For external comparisons see [torture](scripts/c17_torture.sh),
[fuzzing](scripts/c17_fuzz.sh) and [frames](scripts/c17_frames.sh).
Record the external revision, target, options and skips with results.
Follow [CONTRIBUTING](../CONTRIBUTING.md) for formatting and linting.

### Qualification record

Verified across the three native target platforms and external suites:

- **Native Rust suites (`cargo test --locked --release -p posixutils-cc`)**:
  - Linux x86-64 (`ubuntu-latest`, `rustc 1.101.0`, `clang 21.1.8`):
    2,651 lib + 60 bin + 2,405 integration passed (`0` failed), plus full
    `--features test_matrix` with `C17_VERIFY_IR_EACH=1`.
  - Linux AArch64 (`ubuntu-24.04-arm`, `rustc 1.101.0`, `clang 18.1.3`):
    2,650 lib + 60 bin + 2,320 integration passed (`0` failed).
  - Apple Silicon macOS (`macos-latest`, `Xcode 26.6`, Apple `clang 21.0.0`):
    2,650 lib + 60 bin + 2,227 integration passed (`0` failed).
- **GCC torture baselines**: x86-64 `7,491 / 7,702` passed (`211` skipped,
  `0` failures) and AArch64 `7,482 / 7,702` passed (`220` skipped, `0`
  failures).
- **Differential fuzzing (`c17_fuzz.sh`)**: `25/25` seeds (`1..=25`)
  matched GCC and Clang.
- **Optimization & scaling**: `172/214` (80.4%) on x86-64 and `176/217`
  (81.1%) on AArch64; all seven `growth.py` shapes scale linearly up to
  `n = 2048` with `0` optimizer caps.
- **Debian working set & clean install**: all 18/18 amd64 and arm64
  package combinations passed ([debian.md](debian.md)); `c17_behavior.sh`
  (8/8 captures) and clean-install `c17_generators.sh` passed.

### Debian compatibility

The [package guide](debian.md) covers Debian source builds, compiler
selection, configuration differences and assembler measurements.

### Scaling checks

Use [the scaling guide](scaling.md) to reproduce compiler growth, frame
and loop comparisons. With `-S --stats`, stderr includes three instruction
counts and one note per optimizer cutoff.

### Optimization comparisons

The [approved optimization scorecard](optimization.md) pairs each
technique with a C example and a generated-code criterion. Run
`nice cc/scripts/optimization/references.sh` on the pinned Linux setup to
check both reference compilers on both targets. The [measurements](optimization-results.md)
include the c17 command and the stopping scores of 172/214 on x86-64 and
176/217 on AArch64.

Optimized register-only integer leaf functions can omit their frames.
Use `-fno-omit-frame-pointer` or `-mno-omit-leaf-frame-pointer` to retain
them. Debug builds and functions needing stack protection keep frames.

### Linking generated scanners and parsers

The Unix build uses the workspace's existing `cc` build tool to embed
two small archives in `c17`. A preceding `-L` directory or a host library
takes priority. If the host lacks `libl` or `liby`, the driver supplies the
matching archive at that point in the link. Each hook is a separate member
so an application can replace `main`, `yywrap` or `yyerror` independently.
No auxiliary files need installation.

Use the [project scanner](../dev/lex/README.md) and
[parser generator](../dev/yacc/README.md) together as follows. The two
defines disable the scanner's standalone defaults. Put `-ly` first to
select the parser's `main`.

```sh
lex scan.l
yacc parse.y
c17 -DYY_NO_DEFAULT_MAIN -DYY_NO_DEFAULT_YYWRAP y.tab.c lex.yy.c -ly -ll
```

To verify an installation containing all three tools, run
`nice cc/scripts/c17_generators.sh /path/to/bin`. It generates and builds
programs in an empty temporary directory with default and custom hooks.

### Refactor comparisons

Before and after a refactor, run the [behavior check](scripts/c17_behavior.sh)
from Linux x86-64 with GCC, AArch64 cross GCC and QEMU user mode.

```sh
nice cargo build --locked --release -p posixutils-cc --bin c17
nice cc/scripts/c17_behavior.sh
C17_TEST_REQUIRE=aarch64 nice cargo test --locked -p posixutils-cc \
  --test integration compiler_behavior_baseline
```

The last command tests the debug Rust compiler. On Linux x86-64 the
integration test uses the current Cargo profile and skips when cross
tools are absent unless required. The standalone script requires both
targets and accepts `C17=/path/to/c17`. Use `bash -x` to trace commands.

The [fixtures](scripts/behavior) record `e4894bad` on Linux x86-64
with GCC 13.3 on both targets and QEMU 8.2.2 for AArch64. Each target
uses `-O0` and `-O2`, each with and without `-g`. The duplicate case
must exit 1 with the recorded diagnostic and no assembly. The valid
input must compile silently, print `total=37` and exit 0. The script
checks for debug information with `-g` and compares the complete
`score` function including frame and line directives. This excludes
the build directory in the file header. Debug builds at `-O0` spill
the second argument on both targets.

Review every difference. Explain assembly changes in the commit and
keep intentional behavior fixes separate from refactors. To inspect
a candidate capture, pass `--capture NEW_DIRECTORY` and compare with
`diff -ru cc/scripts/behavior/expected NEW_DIRECTORY`. Replace only
reviewed files. Keep the conformance and torture checks in place.

### GCC torture baselines

Use the clean GCC checkout pinned in [the harness](scripts/c17_torture.sh).
Run both targets from Linux x86-64 with the release binary built above.

```sh
bash cc/scripts/c17_torture.sh -j 16
bash cc/scripts/c17_torture.sh -j 16 -t aarch64
```

The harness uses the C locale. Every previously passing configuration
must still pass, including cases that disappear or become skips. Exit 1
reports a regression. Exit 2 reports a harness or input error. Use
`KEEP=1` to retain the results and sorted pass list.

Use `-s compile`, `-O -O2` or `-f 931004` to narrow a run. A name filter
can select cases outside the baseline. For another revision or a private
fixture, set `TORTURE_SUITE` and a separate `BASELINE` path. Use `-b`
only to deliberately replace a baseline. Review changes to the pass list.
