# c17 architecture audit

Reviewed source at `8723eb40` on Linux x86-64. This is a top-down review
of ownership, representations, control flow and test evidence. It samples
semantics at their boundaries. It does not certify every clause, opcode,
header or compatibility flag. [The plan](TODO.md) owns the remaining work.

**Architectural strengths.** The strongest parts are typed identities and
units, a single SSA representation, shared analysis engines, verified
allocation and two explicit instruction selectors. Most of the difficulty
is where decisions survive across stages without a clear owner. A source
pragma can vanish before folding. A library name can vanish before linking.
Fix those contracts before buying more optimization machinery.

The [finish plan](TODO.md) records subsequent decisions. F2 and F3
describe gaps in the original invocation. The default retains these
compatibility choices. See F1 and F6 for follow-up results.

## Findings at a glance

| Finding | Consequence | Plan |
|---|---|---|
| F1 | Wrong result with dynamic rounding at `-O2` on both targets | B1 |
| F2 | Valid C rejected under current defaults | B2 |
| F3 | Missing mandatory diagnostics | B3 |
| F4 | Generated parser fails to link on this host | B4 |
| F5 | Regression comparison can incorrectly report success | A1 |
| F6 | [Quadratic allocator storage](#f6-quadratic-storage-on-a-low-pressure-function) | E |

## Reproduced failures

These are independent of the design recommendations below. Use the
release binary built as in the [guide](README.md). Clause numbers refer
to C17. [N1570](https://www.open-std.org/jtc1/sc22/wg14/www/docs/n1570.pdf)
helps locate common C11 text. Use ISO/IEC 9899:2018 and applicable
corrections for final decisions.

### F1. Floating environment lost before optimization

```c
#include <fenv.h>
#pragma STDC FENV_ACCESS ON
int main(void) {
    if (fesetround(FE_UPWARD)) return 2;
    double one = 1.0;
    volatile double x = one + 0x1p-54;
    return x != 0x1.0000000000001p0;
}
```

Compile with `c17 -O0 round.c -lm -o round` and repeat at `-O2`. Exit
codes were 0 and **1**. Clang returned 0 at both levels on x86-64. The same
`c17` failure reproduced on Linux AArch64 under `qemu-aarch64-static` using
`--target=aarch64-linux-gnu -isystem /usr/aarch64-linux-gnu/include -S`
and `aarch64-linux-gnu-gcc -static` to link with `-lm`. Exit 2 means the
mode could not be installed. The variable operand keeps this out of the
translation-time constant-expression case. At binary64 precision the
increment is one quarter of a step. Rounding upward must give the next
representable number. Optimized assembly calls `fesetround` but stores the
bits of 1.0 directly.

`token/preprocess_directive.rs` consumes the STDC setting after checking
its spelling. `pipeline.rs` supplies a compilation-wide rounding policy.
`token/preprocess.rs` advertises `__STDC_IEC_559__` on this configuration.
Review 7.6.1 and Annex F, especially F.7 and F.8. The defect is observable
even with a volatile destination. Fixing a single arithmetic rewrite leaves
other folds, speculation, call replacement and inlining exposed.

**Follow-up.** The parser now carries the setting into each definition.
The optimizer retains potentially observable FP operations, even when
their results go unused. See `tests/simd_fp/rounding_math.rs` for mode
changes across an inline boundary and exception flags, and
`tests/driver/driver_core.rs` for the two-step compilation probe.
A follow-up review reproduced dropped case labels, rejected asm
immediates and lost flags in conditions and casts at all three levels.
The fix gives translation-time operands a common rounding policy and
keeps observable runtime operations out of constant evaluation. This
includes block memory lengths folded before the function is complete.
At `-O0` the parser also replaced `sqrt(2.0)` and
`fma(1.0, 1.0, 0x1p-80)` with nearest-rounded literals. Lowering now
decides whether to fold after the whole function has been parsed.
The compiler now withholds `__STDC_IEC_559__` on every target.
The F1 follow-up covers directed rounding, observable flags, signaling
comparisons, guarded evaluation, negative roots, signed zero and
`nearbyint` versus `rint`. See `tests/simd_fp/{rounding_math,
fp_compare_traps,fp_untaken_arms}.rs`. Reinstatement requires evidence
for the entire compiler and target library together, including decimal
conversions, contraction, subnormals, exception handling at each
precision and special cases across the math library.

### F2. Valid source changes meaning before parsing

For each snippet use `c17 -fsyntax-only -` on stdin, with a final newline.

| Input | Observed | Contract and owner |
|---|---|---|
| `??=define N 1` followed by `int n=N;` on the next line | Rejected. `--trigraphs` succeeds. | 5.1.1.2 and 5.2.1.1. `pipeline::source_tokens` and the include path gate phase 1. Preserve the `.i` bypass. |
| `int linux, unix;` | Rejected on Linux. `-dM -E -` shows both defined as 1. | 6.10.8 and 7.1.3. `os/linux.rs` and `os/mod.rs` introduce ordinary names. `tests/lex_pp/std_dialect.rs` currently protects this behavior. |

**Follow-up.** `--strict` now passes both F2 reproducers. One configuration
selects phase 1 for source and includes. The driver tests direct and split
translation, the macro dump on all three release targets and ordinary names
created by token pasting.

### F3. Extensions mask required diagnostics

Each of `int a[0];`, `int f(void){return sizeof(void);}` and
`int f(void){return ({1;});}` succeeds silently, separately, with
`-fsyntax-only` and `-S`, also with `--trigraphs -pedantic`. Compare
6.7.6.2, 6.5.3.4 and the grammar in 6.5.1. See `parse/declarator.rs`,
`parse/expression.rs` and the warning policy in `diag.rs`. Under 5.1.1.3
a syntax or constraint violation requires a diagnostic. A warning can
satisfy that obligation. A test demanding failure for every extension
would encode a stronger policy. Test one violation per translation unit.

**Follow-up.** The strict driver test checks the three F3 cases and
nineteen related extensions separately, including compilation through
assembly, diagnostic locations, promoted errors and system headers.

### F4. Successful library lookup can leave required symbols unresolved

Build `posixutils-dev`'s `yacc` and run in an empty temporary directory
with both release binaries first on `PATH`.

```sh
printf '%s\n' '%%' 'start : ;' '%%' 'int yylex(void){return 0;}' \
  'int main(void){return yyparse();}' > s.y
yacc s.y
c17 y.tab.c -l y -o parser
```

Here the generated parser fails to link with unresolved `yyerror`.
[POSIX c17, Standard Libraries](https://pubs.opengroup.org/onlinepubs/9799919799/utilities/c17.html)
and the [yacc library](https://pubs.opengroup.org/onlinepubs/9799919799/utilities/yacc.html)
require this service. `linkargs::drop_standard_library` assumes an absent
library's interfaces already exist in the implicit runtime.
`driver_finds_every_standard_library` links an empty main with each name.
That checks name acceptance only. A separate `yywrap` probe with `-l l`
linked on this host. The gap depends on the installed environment.

**Conformance follow-up.** The [inventory](conformance.md) maps F2–F4
to acceptance tests and outstanding requirements. Linux now has separate
runtime probes for five library names. The [generator check](scripts/c17_generators.sh)
passes the original F4 case and combines the workspace generators with
an installed compiler. The driver supplies missing generator libraries
from embedded archives. The integration test forces both fallbacks,
reverses library order and checks a user-supplied `liby.a`.

### F5. The regression comparison can silently lose cases

`scripts/c17_torture.sh` sorts current results in the caller's locale and
uses `comm` against checked-in lists. Under `C.UTF-8` both lists fail
`sort -c` at line 1519. The host run reported sort errors, counted only
7,307 of 7,491 baseline entries as attempted and still printed success.
The harness intersects with attempted cases to support filters. That can
also hide a vanished case in a full run. Compare complete sets separately
for full runs. Never regenerate a baseline to explain a discrepancy.

**Follow-up.** Both pass lists now sort in the C locale. Full runs require
every baseline pass. Only an explicit name filter intersects the baseline
with attempted cases. Suite and optimization filters select expected tags
directly. The Linux integration test
`torture_baseline_requires_every_selected_pass` exercises an unsorted
list, missing and empty files, a failed comparison tool, a compile failure,
a new skip and a vanished source. The checked-in pass lists are unchanged.

## Architecture by responsibility

### Invocation and source lifetime

`main.rs` owns operand classification, scratch files, output safety, host
commands and failure recovery. `driver/args.rs` rewrites compatibility
arguments for clap. `driver/config.rs` resolves target, preprocessor and
code generation choices. `linkargs.rs` retains order that grouped flags
cannot recover. Preserve ordered link operands, including repeated names.
The driver decides once whether sources need object files and whether to
link. The pure link planner substitutes object paths by position in the
original `LinkArg` stream so repeated inputs stay distinct. File identity
checks and host I/O stay in the driver. Invocation setup replaces diagnostic
policy and target resolution replaces builtin policy. Each operand starts
with fresh counts, note visibility and stream state, even after a panic.

`cflow`, `ctags` and `cxref` use `pipeline::parse_source` and keep their
own raw-text passes and error recovery. The compiler shares tokenization,
layout pragmas and parser construction, then applies its own language
options and statement checks.

The driver chooses one `StopAfter` point up front. Notifications report
results. AST dumps stop after checking, syntax-only runs linearization,
and `optimized-ssa` exposes verified IR immediately before mapping.
The legacy `post-opt` dump includes mapping and profiling.

### Representation and front end

Keep interned strings, scoped symbols, `TypeId`, `RecordId` and `EnumId`.
Qualified views share completion of a tagged type. `Bits`, `ByteSize`,
`ElemCount` and `Align` prevent a class of layout mistakes. Preserve the
separation of type identity, compatibility, conversions and ABI layout.
The recursive-descent parser has good reasons to bind while parsing C,
including typedef disambiguation. A second full semantic tree would add
considerable code.

`Parser::pending` holds declaration attributes. A comma declarator
inherits only the specifier snapshot, leaving alignment specific to
a declarator and its asm label behind. Nested type names take and
restore the whole group. Written attributes remain queryable separately.

`kw.rs` supplies the builtin tag for both string and ID queries.
`builtins.rs` owns availability policy. Family grammar, shadowing and
lowering stay explicit. Test each new query alongside a real use.

### From checked C to control flow

`parse/stmt_check.rs` diagnoses invalid jumps even for AST-only clients.
Lowering also accepts independently parsed trees. It reuses the same
`JumpScopeWalk` algorithm to collect written labels and cleanup scopes
on demand. Retaining those maps across the whole unit would require a
function key, clone handling and a second path for unchecked clients.
Keep the local traversal unless profiling makes that trade worthwhile.

`Linearizer` owns module definitions, clone-shared statics and literal
pools. Each definition or clone gets a fresh `FunctionState` for block
and pseudo allocation, labels, scopes, VLA bounds, unwinding and return
transport. Header construction precedes parameter binding and ordered
bound evaluation. After body emission, resolve indirect and forward
transfers, complete fallthrough and close the function scope before SSA.
Only the IR function travels onward. Restore unit FP and ISA settings.

### SSA and transformations

Keep one `Module → Function → BasicBlock → Instruction` hierarchy until
selection. `IrForm` marks the loss of SSA. `Instruction` has common fields
and boxed rare data. Keep the shared operand walks, including asm outputs
and storage references. `uses` and `mentioned` answer different questions.
`cfg.rs` maintains edges derived from terminators, mid-block transfers and
indirect targets. `DomTree` is a snapshot. A CFG mutation invalidates it.
See the [IR guide](ir/README.md#pipeline) for the actual stage order.

The structural validator checks call metadata and dominance as well as
types, edges and phis. Its dominance check skips functions containing
address-taken blocks and uses without a unique recorded definition.
That is a boundary on what verification proves. Require targeted tests
there before widening code motion. `ssa.rs` promotes variables.
`prune_locals.rs` removes unreferenced slots and their lifetime markers.

The existing optimizer already covers most high-value scalar work.
`dataflow.rs` shares worklists and executable edges between SCCP and
range propagation. `facts`, `constfold`, `escape`, `effects` and `memloc`
support independent transforms. Keep those shared rules. Avoid collapsing
source constant-expression legality, arithmetic evaluation and runtime
speculation into one predicate. They answer different questions.

`opt.rs` schedules 14 passes per round with up to three separately bounded
runs after builtin settlement. `still_changing` is cleared each round.
An earlier cap can disappear from the final report. `inline.rs` already
limits ordinary growth. Track cap hits and growth before changing the
scheduler. There is no evidence here that a general analysis manager,
another IR or a full global code motion framework would pay for itself.

After the scalar rounds, `ir/memexpand.rs` combines constant byte
stores, `ir/loops.rs` handles counted loops and invariant expressions,
and `ir/cfg.rs` converts switch tables and sinks divisions. Module
cleanup reuses deterministic private calls and removes write-only
private data before the static sweep. The [results](optimization-results.md)
record where the work stopped and the cost of each change.

The [approved rubric](optimization.md) separates useful output
from pass names. Inspect `opt.rs` for the scalar rounds and module order,
`ir/ssa.rs` for promotion, `arch/mapping.rs` for legalization and each
target’s LIR and allocator for the final instruction sequence. A pass
can exist without producing the desired code on a given target.

### Machine boundary

`abi/` classifies the actual carrier after vector and transparent-union
conversion. The return class decides whether to add a hidden pointer.
Size alone misses small memory returns and large register returns.
`CallAbiInfo` records the classes in source operand order including that
pointer. SysV uses `CallLayout::sysv_amd64` for caller and callee placement,
including rollback when a split argument exhausts either register bank.
AArch64 consumes the recorded classes, reserves X8 for the hidden result
and carries element widths through stack placement. The Darwin variadic
tail starts after named stack arguments and uses its own slot rules.

Both `va_arg` emitters classify the requested type once to skip empty
arguments and select the register save area or overflow path. Keep
register moves, frame offsets and scratch choices with each emitter.
`interop_stacked_variadic_hidden_return` crosses the compiler boundary
in both directions with a stacked pair, a hidden return, a 32-byte
aligned frame, TLS and an atomic update. The host pairs use `-fPIC`.
The Linux AArch64 pairs use the standard cross harness.

`arch/mapping.rs` legalizes operations after optimization. `lower.rs`
schedules parallel copies before allocation. The shared allocator and
verifier depend on each target describing fixed registers, scratch uses
and calls correctly. Both `emit_insn` matches are exhaustive and reject
unresolved placeholders. The remaining risk is a valid instruction with
incorrectly described clobbers. Cross-check calls, inline asm and
legalizer scratch registers with live values under pressure. Share policy
where it is identical. Keep ISA encodings, ABI exceptions, x87 and
AArch64 branch relaxation local.

## Size and performance evidence

At the reviewed revision, 593 tracked Rust files under `cc/` contain
403,848 physical lines. Count with
`git ls-files -z 'cc/*.rs' | xargs -0 cat | wc -l`.
Partition by path in the order below. These are review areas, including
comments and inline tests. Describing the total as production LOC would
overstate it.

| Area | Lines |
|---|---:|
| `tests/` | 144,991 |
| Remaining `test_*.rs` including the test harness | 36,040 |
| `arch/` and `abi/` | 67,292 |
| `ir/linearize*.rs` | 24,064 |
| Other `ir/` | 49,668 |
| `parse/` and `token/` | 43,088 |
| Root Rust files including sibling utilities, `driver/` and `os/` | 38,705 |

Bundled headers add 30,901 physical lines. Count those separately.
The most promising reductions remove duplicated facts or lifecycle code.
Splitting a large file alone saves nothing.

An exploratory release run with `-O2 -S -o - -` measured one input of each
size via GNU time, capturing assembly. Numbers are seconds and peak KiB
on this host, with no statistical claim.

| Generated shape | 1,000 | 2,000 | 4,000 |
|---|---:|---:|---:|
| Separate `int fN(int x){return x+N;}` functions | 0.03 / 27,232 | 0.06 / 37,192 | 0.12 / 57,476 |
| One switch, case i returns i² mod 3299 | 0.01 / 20,736 | 0.02 / 26,512 | 0.05 / 38,064 |
| One unsigned function, successive `if(x&i)x+=i;` for i from 1 | 0.06 / 27,412 | 0.13 / 41,408 | 0.28 / 83,128 |

### F6. Quadratic storage on a low-pressure function

Extending the branch chain to 8,000 and 16,000 statements took 0.79 s /
215,660 KiB and 2.10 s / 606,436 KiB. At 32,000 the compiler aborted
under the address-space limit below, reporting a single allocation request
of 2,049,040,008 bytes. The limit makes the failure reproducible without
exhausting the host. It is not a proposed general resource limit.

```sh
python3 - <<'PY' | (ulimit -c 0; ulimit -v 1500000; target/release/c17 -O2 -S -o /dev/null -)
print("unsigned f(unsigned x){")
for i in range(1, 32001):
    print(f"if(x&{i})x+={i};")
print("return x;}")
PY
```

At the audited revision, [InterferenceGraph::from_vertices](arch/regalloc.rs)
allocated `8 × n × ceil(n/64)` bytes plus neighbor lists per bank
regardless of edge count. The request matches that formula exactly for
128,001 vertices.
`add_edges_from_bitset` also scanned a full row per insertion.

**Follow-up.** Both targets now allocate only nonempty words in the
upper triangle and visit only live candidates. Repeating the probe with
the same limit, using a generated file and `/usr/bin/time -f '%e %M'`,
gave these single-run measurements at `2db42670` on Linux x86-64.

| Branches | x86-64 seconds | Peak KiB | AArch64 seconds | Peak KiB |
|---:|---:|---:|---:|---:|
| 4,000 | 0.42 | 62,524 | 0.32 | 61,296 |
| 8,000 | 0.80 | 111,036 | 0.81 | 112,012 |
| 16,000 | 1.95 | 203,200 | 1.79 | 207,392 |
| 32,000 | 4.41 | 420,184 | 4.18 | 443,404 |

On both targets the 4,000-branch assembly matched the old compiler.
Repeated 32,000-branch compilations gave byte-identical assembly.
A second probe read 512 volatile unsigned elements into separate locals
before summing them. Both compilers took 0.07 seconds per target and
produced identical assembly. The sum of 0 through 511 was 130,816 on
x86-64 and under AArch64 QEMU. Keep one graph representation for now.
Truly dense graphs still need storage for every neighbor. The separate
local-slot conflict matrix and DSE bitsets were unchanged.

## Verification record

- Both commands in the [guide](README.md#verification) passed 2,634 library,
  59 binary and 2,357 integration tests each, with one ignored doc test.
  These are Rust test counts. Some helpers run multiple configurations,
  others can skip when a prerequisite is missing.
- GCC checkout `b6ae4436`, `-O0` and `-O2`, with `LC_ALL=en_US.UTF-8`,
  `KEEP=1` and `bash cc/scripts/c17_torture.sh -j 16`, repeated with
  `-t aarch64` under QEMU. Of 7,702 configurations per target, x86-64
  passed 7,491 and skipped 211. AArch64 passed 7,482 and skipped 220.
  No compile failures, runtime failures or timeouts. Independently sorting
  each retained `passing.txt` and its baseline in the C locale gave exact
  matches. Skips remain outside the claim.
- No native macOS or FreeBSD run, full application rebuild, exhaustive
  ISO review or cross-platform performance study in this audit.

## Documentation findings

The previous guides reversed optimization and mapping, omitted the TLS
dump, and understated what syntax-only mode does. The builtin guide
described a removed fallback pass and silent opcode defaults. The
attribute guide named a removed conditional evaluator. The revised guides
point to the executing code. Extension tables remain references, with
individual rows subject to verification. When implementing the plan also
correct stale comments in `Cargo.toml` (test matrix), `pipeline.rs`
(`-O0`), `ir/validate.rs` (invariant list and backend catch-alls) and
the target `regalloc.rs` files (verification described as debug-only).
