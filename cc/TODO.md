# When c17 is finished

**Finished means ready for maintenance.** Plain `c17` builds real Debian
server software. `c17 --strict` provides the conforming invocation. Both
use the same C17 compiler. Keep implementation LOC low and the ownership
of each rule clear. Require 80% weighted optimization coverage on each
architecture and investigate pathological behavior independently.

The [audit](audit.md) records the initial failures and reproducers.
The sections group related work and give dependencies. The letters do
not specify execution order.

## Agreed scope

- Preserve current defaults, including which extensions compile
  silently. Keep `-std=`
  behavior unchanged. Use `--strict` for [POSIX.1-2024](https://pubs.opengroup.org/onlinepubs/9799919799/utilities/c17.html)
  and hosted ISO/IEC 9899:2018. Verify and document how the conforming
  environment invokes the utility. Limit conformance claims to the
  tested invocation. Share implementation and select policy explicitly.
- Provide expected standards behavior by default wherever reasonable.
  For floating point, reserve strict-only behavior for exceptionally
  costly, rarely used cases, with evidence and documentation. Match
  feature claims to actual behavior in each mode.
- Require native qualification on Linux x86-64, Linux AArch64 and Apple
  Silicon macOS. Intel macOS and FreeBSD are outside this release gate.
  Preserve existing cross-target assembly output.
- Keep the compiler core self-contained. Add no dependencies. The long-term
  goal is zero external tool invocations. Continue using target headers,
  startup objects, libc and runtime libraries. Host linking is acceptable
  for this milestone. Decide assembler scope after the study below.

## A. Establish trustworthy checks

- [x] **A1 — Baselines (F5).** Pin GCC, compare full pass lists in the
  C locale and fail on missing passes or comparison errors. See the
  [verification guide](README.md#gcc-torture-baselines) for subset runs.
- [x] **A2 — Conformance inventory.** The [clause index](conformance.md)
  maps the POSIX utility, C17 translation, language, control flow, library
  and implementation choices to owners, test IDs, targets and expected
  observations. Keep gaps open under B5 until qualified on each target.
- [x] **A3 — Capture behavior before reorganizing.** The
  [comparison procedure](README.md#refactor-comparisons) records commands,
  diagnostics, program output, status and function assembly on both Linux
  targets at `-O0` and `-O2` with and without `-g`. Run it for each
  refactor, explain assembly changes and keep intended fixes separate.

## B. Close the observed semantic gaps

Each item starts with the [audit reproducer](audit.md) as a regression.
These fixes can proceed independently of broad source reorganization.

- [x] **B1 — Dynamic rounding (F1).** Protect whole functions containing
  FENV_ACCESS ON, including through preprocessing and inlining. Test
  mode changes, scope restoration, unused results and exception flags.
- [x] **B1 — Annex F claim.** Withhold the optional macro on every
  target. Exercise builtin replacement, speculation and exceptional
  operands. See [F1](audit.md) before reconsidering the claim.
- [x] Repeat the F1 tests under `--strict`, including split preprocessing.
- [x] **B2 — Translation and namespace (F2).** Use the same phase policy
  for primary files and includes. Test all nine trigraphs, splicing,
  literals and `-E` followed by `.i`. Audit the entire macro dump per
  target, bare builtins and contextual GNU keywords with legal identifier
  uses. In `--strict` enable trigraphs and protect ordinary identifiers.
  Keep compatibility defaults intact. Test each mode independently.
- [x] **B3 — Diagnostics (F3).** Check the [tested extensions](tests/driver/conformance.rs)
  against syntax and constraints. Diagnose at the rule that knows the violation. Under
  `--strict` warn and continue where safe, with `-pedantic-errors` to
  reject. Keep existing default diagnostics. Test stderr, location, exit
  status and valid neighboring constructs, including system headers.
- [x] **B4 — Host library contract (F4).** Run generated lex and yacc
  programs with and without application-supplied hooks, including default
  `main`. Supply missing runtime services through the smallest appropriate
  packaging or driver solution. Preserve user `-L` precedence and avoid
  duplicate definitions. Exercise actual interfaces for all seven standard
  library names and test a missing ordinary library. Verify installed use
  outside the build tree.
- [x] **B5 — Strict regression coverage.** Exercise mixed operands,
  hosted startup, termination, header inclusion, runtime services,
  translation limits, constant expressions and constraint boundaries.
  See the [index](conformance.md) for target scope and remaining checks.
- [ ] **B5 — Close the inventory gaps.** Resolve mandatory gaps with focused
  tests. For optional facilities implement the advertised semantics or
  narrow the claim and test the fallback. Document target choices and
  dependencies. A green application build cannot waive a required clause.

## C. Reduce source and simplify control flow

Use A3 as a comparison point. Pursue substantial LOC reductions. Use
compact tables and Rust macros where they remove repetition. A major
subsystem redesign is welcome when it promises a substantially simpler
compiler. Compare against a smaller local change and verify in stages.
For each item record the duplicated decision removed, the owner afterward and the net
change in implementation lines. Count tests, headers and documentation
separately. A smaller diff that hides rules in generated code, removes
coverage or creates another parallel representation fails this review.

- [x] **C1 — Invocation.** Separate ordered operand/output decisions from
  host I/O. Give diagnostic and builtin state explicit invocation and file
  lifetimes. Test two invocations on the same thread with opposite switches,
  failed then valid files and repeated link operands.
- [x] **C2 — Front end.** Factor common token, pragma and parser setup
  across the compiler and sibling utilities. Keep consumer-specific
  recovery. Derive string and ID builtin recognition from one table.
  Group pending attributes by declaration and declarator lifetime. Test
  nested type names, comma declarations, shadowing and target queries.
- [x] **C3 — Function construction.** Replace reset lists with fresh
  per-function state. Split parameter setup, body and exits along their
  existing ownership boundaries. Reuse checked label facts if simpler.
  Verify adjacent functions and target clones, VLA bounds evaluated once,
  forward jumps, cleanup ordering, aggregate returns and exceptional exits.
- [x] **C4 — IR contracts.** Separate stop decisions from notifications.
  Expose optimized SSA before mapping and verify it there. Preserve existing
  dump spellings or document migration. Clarify local-slot pruning versus
  SSA promotion. Test use/definition walkers, cached edges, asm, phis,
  address-taken blocks and unwind paths. Keep target matches exhaustive.
- [x] **C5 — Machine boundary.** Trace aggregate and variadic transport
  from classification through both emitters. Remove repeated decisions
  where the ABI already supplies the answer. Compare both directions of
  mixed-toolchain calls, including register exhaustion, hidden returns,
  frame alignment, TLS, PIC, atomics and live values across scratch uses.

The five commits after `e353c82c` preserve all eight A3 assembly captures.
The table counts physical lines including comments and blanks, using
`git show --numstat` with rename detection. Tests include `test_compile.rs`,
test files and inline test changes, including the old tag enumeration
helper. Documentation includes this table. No headers changed.

| Step | Decision and owner | Implementation | Tests | Headers | Docs |
|---|---|---:|---:|---:|---:|
| C1 | The driver decides object emission once and substitutes paths in the existing ordered link arguments. Invocation setup replaces switches. | −67 | +40 | 0 | −3 |
| C2 | The keyword table answers both builtin queries. The parser snapshots attributes by lifetime. Four clients share token and parser setup. | −832 | −40 | 0 | −7 |
| C3 | Fresh function state replaces manual reset lists. Keep the local label walk for independent lowering clients, as explained in the audit. | −52 | −14 | 0 | −2 |
| C4 | The driver selects one stop point. The pipeline verifies optimized SSA before mapping and separates slot pruning from promotion. | +29 | +29 | 0 | −2 |
| C5 | ABI return and argument classes drive hidden pointers, AArch64 placement and both variadic readers. | −219 | +45 | 0 | +25 |
| Total | | −1,141 | +60 | 0 | +11 |

## D. Reach 80% weighted optimization coverage per architecture

- [ ] **Propose the scorecard for maintainer review before scoring.**
  Inventory the optimization techniques used by pinned GCC and Clang/LLVM
  at `-O2`. Take the union and count equivalent techniques once. Include
  front-end simplifications, scalar and memory optimizations, interprocedural
  and loop work, vectors, instruction selection and backend transforms.
  For every row propose a weight, applicability by CPU, target flags,
  generated-code examples and explicit success criteria. Record exclusions
  and reasons. Include costly techniques in the inventory even when they
  are poor implementation candidates.
- [ ] **Rank the full inventory.** Favor broad usefulness and expected
  benefit per added implementation line. Discount complexity and correctness
  risk. Keep ranking separate from coverage weights so an expensive missing
  technique cannot disappear from the denominator.
- [ ] **After review, freeze the rubric and measure the existing compiler.**
  Use comparable targets and flags, inspect generated code, and test
  observable results. Include counterexamples involving volatility,
  atomics, aliasing, exceptions and calls with effects. Equivalent results
  can earn credit regardless of pass name. Report each CPU separately.

  `coverage = 100 × sum(earned weights) / sum(applicable weights)`

- [ ] **Stop immediately when both x86-64 and AArch64 reach 80%, including
  at baseline.** Otherwise implement one highest-ranked useful missing
  technique for a deficient architecture, verify correctness, record LOC
  and rescore both. Repeat one at a time. Redirect remaining effort to
  correctness, simplification and pathological cases. Runtime outliers
  remain a separate concern under E.

The following examples illustrate possible experiments. Ranking and
inclusion await the scorecard review.

| Candidate | Smallest useful experiment and stopping rule |
|---|---|
| Redundant computations | Try dominator-scoped value numbering on pure, nontrapping expressions with identical type and flags. Require a dominating definition. Stop before moving instructions unless important repeated loop work remains. |
| Loop motion | First inspect optimized loop bodies. Consider restricted invariant hoisting only with an existing safe placement and explicit legality proof. Defer general GVN plus global code motion and a new loop framework without compelling examples. |
| Floating SCCP | After B1, try joins of identical typed floating bit patterns using existing folding rules. Preserve signed zero, NaNs, rounding and exceptions. Defer if local folding already handles the useful cases. |
| Redundant branches and moves | Check typed LIR for branches to the next label and missed coalescing. Respect sections, labels, unwind information, partial registers and clobbers. Prefer an existing emission or allocation rule to a new pass. |

## E. Bound pathological behavior

- [x] **Allocator (F6).** See the [audit](audit.md) for measurements.
  Use sparse interference storage and walk live candidates. Check edges
  and coloring against reference graphs, keep the assignment verifier,
  and test deterministic output, high pressure and stack-slot conflicts.
  Both targets completed the 32,000-branch probe under its original limit.
- [ ] **Compiler growth.** Exercise macro expansion, nested expressions,
  wide initializers, switches, CFG joins, inline chains and many locals.
  Track time, peak RSS, stack, IR growth and every iteration cap hit,
  including earlier rounds hidden by builtin settlement. Double input
  size repeatedly. Investigate sustained near-quadratic growth where
  output and live work grow linearly. Bound optional analyses and fall
  back conservatively. Required translation limits still apply.
- [ ] **Generated code.** Compare frame sizes, emitted text, hot-loop
  operations and runtime on representative programs against the previous
  release and a host compiler. Investigate stack exhaustion, runaway
  spills, code duplication, repeated helper calls and asymptotic slowdowns.
  Keep a reduced test for each confirmed pathology. Ordinary speed
  differences are acceptable.

## F. Debian compatibility and toolchain independence

- [ ] **Debian working set.** Pin one Debian stable snapshot and source
  versions for zlib, xz-utils, libevent, SQLite, curl, OpenSSH, nginx,
  PostgreSQL and CPython. Qualify all nine on both amd64 and arm64.
  Build Debian sources with normal patches and flags using default `c17`
  for the package's C code. Use Debian binary dependencies and host tools
  for other languages. Verify compiler selection in build logs. Run
  relevant upstream or Debian package tests and record results for all
  18 combinations. Compare failures with the same build using Debian's
  compiler.
- [ ] **Minimum compatibility.** Use these builds to identify which GNU
  and Clang features matter. Review costly features and unsupported flags
  individually. Document any approved build adjustments and demonstrate
  equivalent behavior and required protections. Track feature probes
  that silently disable functionality. Keep the smallest compatibility
  surface that supports the working set.
- [ ] **Assembler feasibility study required before closure.** Trace
  ordinary generated instructions, inline and file-scope assembly,
  assembly source files and external tool use across those builds.
  Compare direct object emission from typed LIR, selective assembler
  fallback and a complete internal assembler. Cover ELF and Mach-O,
  relocations, symbols, debug and unwind records, TLS, branch ranges,
  target-specific directives and instruction syntax. Estimate LOC,
  maintenance cost, test burden and residual external invocations per
  option under the no-new-dependencies constraint. Present the evidence
  for a maintainer decision on whether assembler independence blocks
  completion. Record the decision and verify any resulting requirements.
  Replacing the host linker belongs to a later milestone.

## G. Release decision

- [ ] Every applicable mandatory row in A2 has evidence. No open known
  wrong-code, compiler crash on supported input or mandatory conformance
  defect. Every optional claim matches the qualified target.
- [ ] Both [test configurations](README.md#verification) pass on provisioned
  Linux. Record native results for the three required platforms. Run the
  two pinned torture comparisons, review skips and run reproducible
  differential tests with defined inputs and recorded seeds.
- [ ] Complete the Debian matrix and assembler decision in F. Confirm
  both architecture scores meet D under the reviewed rubric.
- [ ] Review C through E with source deltas and growth evidence. Refresh
  the guide, implementation choices, extension references, CLI help and
  stale comments identified in the audit. Verify documented commands on a
  clean install. Publish the qualification record with the revision.

At that point close this plan. Continue with bug fixes, portability and
small simplifications. New features need their own justification.
