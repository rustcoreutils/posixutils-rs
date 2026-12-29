# Optimization coverage proposal

**Awaiting maintainer review.** The baseline is unscored. Decide on the
examples, weights, applicability and acceptance rules together before
inspecting c17 output. The question is how much useful optimized code
shape a small C compiler can cover at `-O2`. Runtime, compilation cost
and scaling have separate checks in [section E](TODO.md#e-bound-pathological-behavior).

| Linux target | Applicable rows | Available weight | Minimum for 80% |
|---|---:|---:|---:|
| X, x86-64 | 78 | 214 | 172 |
| A, AArch64 | 79 | 217 | 174 |

## Reproduce the reference evidence

From Linux x86-64 run the following with a **new** output directory.
Omit the argument for a temporary run. Each reference compiles the same
[cases](scripts/optimization/cases.c) to assembly and records its pass
pipeline. GCC links that assembly to an independent [observer](scripts/optimization/check.c)
compiled at `-O0`. Run natively on X and under QEMU user mode on A.
A failing build, version mismatch or assertion fails the script.

```sh
nice cc/scripts/optimization/references.sh /tmp/c17-reference
cd /tmp/c17-reference
sed -n '/^invariant:/,/\.size.*invariant/p' x86_64-gcc.s
sed -n '/^slp:/,/\.size.*slp/p' aarch64-clang.s
```

[Compiler pins and commands](scripts/optimization/references.sh) apply
to every row. Ubuntu GCC 13.3.0-6ubuntu2~24.04.2 (native and cross)
and Ubuntu Clang 18.1.3 (1ubuntu1) target Linux ELF LP64. Use
`-std=c17 -O2 -fno-pie -fno-stack-protector -ffp-contract=off` and
`-march=x86-64` or `-march=armv8-a`. GCC X disables default CET with
`-fcf-protection=none`. Clang suppresses assembler-specific address
significance metadata with `-fno-addrsig`. These controls isolate code
generation for this experiment. Debian qualification keeps its own flags.

All four assembly files passed the observer. Inspect `*.log` for GCC
`-fdump-passes` and Clang's pass manager and machine pipeline. GCC
lists disabled passes too. A scheduled pass alone earns nothing.
For example, GCC X puts `divl` before the loop in `invariant`.
Clang A emits two Q loads, `add v0.4s, v1.4s, v0.4s` and a Q store in
`slp`. GCC A uses `ldrb` and `br` in `dispatch`, where Clang A uses
a comparison tree. Either reference can establish the opportunity.

## Scoring and priority

- Each of the 80 rows represents one observable capability. XA means
  both targets. G or C names a positive GCC or Clang witness on the
  listed targets. The examples name assembly labels. Inspect
  callees, constants, relocations and all paths where relevant.
- W estimates usefulness for ordinary server C. Give 4 to pervasive
  transformations or major recurring savings, 3 to common substantial
  wins, 2 to narrower recurring patterns and 1 to specialist cases.
  These are proposed judgments, without measured workload frequencies.
- Rank is the order to try **missing** rows on deficient CPUs. Sort by
  descending `W / (cost × risk)`, then higher W, then example name.
  Cost estimates the smallest useful implementation with existing IR
  facilities. Use 1 for a local rule, 2 for a bounded walk or several
  rules, 4 for analysis plus rewriting, 8 for new infrastructure or
  coordinated passes. Risk 1 is local and easy to check, 2 requires
  nonlocal facts or target constraints, 3 needs delicate memory, FP,
  control-flow or ABI reasoning. Replace estimates with actual added
  implementation lines and findings in the experiment log. Keep W fixed.
- After approval record the rubric commit. Compile the cases once per
  CPU with the release c17, the common flags and `--target=x86_64-linux-gnu`
  or `--target=aarch64-linux-gnu`. Link and run the resulting assembly
  exactly as above. Use `--dump-ir=optimized-ssa` to locate missed
  opportunities and `--dump-ir=post-opt` to check mapping. Judge final
  assembly, allowing different register names and equivalent sequences.
  Credit a result already present at `-O0` if it meets the same rule.
- Award all W or zero for each applicable row. Require both examples
  for value numbering. For each CPU record the compiler commit, flags,
  test outcome and relevant instructions or precise reason for a miss.
  A missed opportunity stays in the denominator. Block scoring on
  a failed build, wrong result or unreviewed safety check. Resolve
  ambiguous examples by review before changing the rubric for both CPUs.
- Compute `100 × earned / available` separately, without rounding up.
  Stop as soon as both reach 80%, even on the first measurement.
  Otherwise try one highest-ranked useful gap, review legality, measure
  LOC, rerun the observer, regression suites and both scores. Revert
  ineffective experiments. Avoid special cases for these exact inputs.

## Correctness gates

The observer exercises every example. Also inspect the five guard
functions, since a correct final value can hide lost accesses.

| Guard | Required evidence |
|---|---|
| `aliases` | Equal pointers see the intervening store. Preserve the second read or prove equality with a runtime check. |
| `devices` | Two ordered volatile stores and two distinct volatile reads. |
| `atomicpair` | Two sequentially consistent read-modify-write operations. Check both results and the final object. |
| `effects` | Both calls survive and increment the external counter. |
| `guarded` | With `FENV_ACCESS ON`, the untaken division by negative zero raises no divide-by-zero flag and the result keeps its sign. |

The pragma matters. In the initial AArch64 Clang probe without it,
`fdiv` preceded `fcsel`. With it, `cbz` bypasses `fdiv`. Also check the
unchosen null pointer in `pointed`, overlapping spans in `version` and
zero iterations in `accumulate`. These are minimum checks. Continue
using the compiler's atomic, volatile, exception and unwind suites.

## Inventory

### Front end and scalar values

| Example | CPU | Ref | W | Rank | Cost | Risk | Required result |
|---|---|---|---:|---:|---:|---:|---|
| `literal` | XA | G | 4 | 3 | 1 | 1 | Constant evaluation. Return 22 directly. |
| `known` | XA | G | 2 | 10 | 1 | 1 | Constant query. Return 4 without calling effect. |
| `bound` | XA | G | 2 | 38 | 2 | 2 | Object extent. Return 21 without allocating b. |
| `promote` | XA | G | 4 | 34 | 4 | 2 | Scalar promotion. Compute x+5 without taking a local address or accessing the stack. |
| `copies` | XA | G | 4 | 2 | 1 | 1 | Copy propagation. No temporary moves beyond ABI transfer. |
| `scalarize` | XA | G | 3 | 57 | 4 | 3 | Aggregate replacement. Add the fields without building a Pair. |
| `join` | XA | G | 4 | 17 | 2 | 2 | Constant propagation through a join. Return 4 with no test. |
| `fpjoin` | XA | G | 2 | 50 | 2 | 3 | Floating propagation. Materialize 6.0 with no branch or multiply. |
| `range` | XA | G | 4 | 48 | 4 | 3 | Edge ranges. Drop the inner comparison and unreachable call. |
| `bits` | XA | G | 3 | 20 | 2 | 2 | Known bits. Return 3 independently of x. |
| `algebra` | XA | G | 4 | 1 | 1 | 1 | Identity folding. Neither XOR survives. |
| `reassoc` | XA | G | 3 | 30 | 2 | 2 | Reassociation. One subtraction, no offsets. |
| `narrow` | XA | G | 3 | 14 | 1 | 2 | Redundant conversions. At most one byte extension or mask. |
| `common`, `redundant` | XA | G | 4 | 15 | 2 | 2 | Value numbering. One product across the call and across the diamond in the respective examples. |
| `partial` | XA | G | 2 | 76 | 8 | 3 | Partial redundancy. One product before the fork, or one per path with none repeated at the join. |
| `unused` | XA | G | 4 | 8 | 2 | 1 | Dead computation. Return x without the multiply or XOR. |

### Control flow

| Example | CPU | Ref | W | Rank | Cost | Risk | Required result |
|---|---|---|---:|---:|---:|---:|---|
| `deadpath` | XA | G | 4 | 7 | 2 | 1 | Unreachable blocks. No call and no conditional transfer. |
| `thread` | XA | G | 2 | 69 | 4 | 3 | Jump threading. Branch once on c, no second test of t. |
| `selectval` | XA | G | 3 | 31 | 2 | 2 | If conversion. Select with cmov or csel, no branch. |
| `pointed` | XA | C | 2 | 52 | 2 | 3 | Load motion. Select the address then load once, including a null unchosen arm. |
| `table` | XA | G | 2 | 44 | 2 | 2 | Switch conversion. One bounds check and indexed constant lookup. |
| `membership` | XA | G | 2 | 19 | 1 | 2 | Bit tests. One range guard and mask test for the set. |
| `dispatch` | XA | G | 3 | 25 | 2 | 2 | Jump table. Range check and indexed indirect branch. |
| `sink` | XA | G | 2 | 53 | 2 | 3 | Sinking. No division on the zero path. |
| `merge` | XA | C | 2 | 60 | 4 | 2 | Tail merging. A single shared call site for effect after left or right. |
| `layout` | XA | G | 2 | 39 | 2 | 2 | Block placement. Nonzero path falls through to right without jumping over the cold block. |
| `fallthrough` | XA | C | 3 | 4 | 1 | 1 | Branch cleanup. No unconditional jump to the next instruction, at most one internal unconditional jump. |

### Memory

| Example | CPU | Ref | W | Rank | Cost | Risk | Required result |
|---|---|---|---:|---:|---:|---:|---|
| `forward` | XA | G | 4 | 16 | 2 | 2 | Store forwarding. Store x and return it without reloading. |
| `reload` | XA | G | 4 | 18 | 2 | 2 | Load elimination. One read of p serves both uses. |
| `overwrite` | XA | G | 4 | 33 | 2 | 3 | Dead stores. Only the store of x remains. |
| `disjoint` | XA | G | 3 | 55 | 4 | 3 | Restricted pointers. One read of p across the store to q. |
| `typed` | XA | G | 2 | 71 | 4 | 3 | Type-based aliasing. One U read across the float store. |
| `fields` | XA | G | 3 | 37 | 2 | 3 | Offset disambiguation. One read of x across the y store. |
| `packed` | XA | G | 2 | 51 | 2 | 3 | Store merging. One four-byte destination store. |
| `smallcopy` | XA | G | 3 | 32 | 2 | 2 | Fixed block expansion. No helper, at most two loads and two stores. |
| `copychain` | XA | G | 3 | 23 | 2 | 2 | Copy elimination. One word load, no temporary or call. |
| `stringlen` | XA | G | 3 | 6 | 1 | 1 | Library folding. Return 6 without reading the string. |
| `constdata` | XA | G | 3 | 22 | 2 | 2 | Read-only data propagation. Add 11 without an array load. |

### Calls and translation unit

| Example | CPU | Ref | W | Rank | Cost | Risk | Required result |
|---|---|---|---:|---:|---:|---:|---|
| `inlinecall` | XA | G | 4 | 63 | 8 | 3 | Inlining. Compute 3a+2 locally with no call. |
| `direct` | XA | G | 3 | 24 | 2 | 2 | Indirect call resolution. Direct transfer to left, no function pointer load. |
| `tail` | XA | G | 3 | 59 | 4 | 3 | Sibling call. Jump to effect without a returning call. |
| `recur` | XA | G | 2 | 66 | 4 | 3 | Tail recursion. No self call, constant stack depth. |
| `specialize` | XA | G | 2 | 68 | 4 | 3 | Interprocedural constant propagation. adjust uses 13 without the caller passing k. |
| `infer` | XA | G | 3 | 56 | 4 | 3 | Effect inference. At most one evaluation of pure, including any clones. |
| `split` | XA | G | 1 | 80 | 8 | 3 | Argument reduction. Pass just the first field, no Pair packing or transfer of b. |
| `global` | XA | G | 3 | 27 | 2 | 2 | Dead private data. No reference or storage for hidden. |
| `identical` | XA | G | 1 | 79 | 8 | 3 | Identical code folding. One body for both twins, aliases allowed. |

### Loops and SIMD

| Example | CPU | Ref | W | Rank | Cost | Risk | Required result |
|---|---|---|---:|---:|---:|---:|---|
| `invariant` | XA | G | 4 | 46 | 4 | 3 | Loop invariant motion. At most one division per invocation, outside all cycles. |
| `stride` | XA | G | 3 | 58 | 4 | 3 | Induction strength reduction. Advance by seven words, no scaling by seven in the loop. |
| `trip` | XA | G | 2 | 70 | 4 | 3 | Recurrence simplification. Compute 1+3n with no back edge. |
| `accumulate` | XA | G | 3 | 54 | 4 | 3 | Loop memory promotion. At most one read and one final write of p, none for n=0. |
| `emptyloop` | XA | G | 2 | 49 | 2 | 3 | Loop deletion. Return n without a loop or load. |
| `clearbuf` | XA | G | 3 | 35 | 2 | 3 | Fill recognition. A memset transfer or bulk stores, no scalar main loop. |
| `copyloop` | XA | G | 3 | 36 | 2 | 3 | Copy recognition. A memcpy transfer or bulk copy, no scalar main loop. |
| `unroll` | XA | C | 2 | 61 | 4 | 2 | Full unrolling. Four dependent steps without loop control. |
| `unswitch` | XA | G | 2 | 72 | 4 | 3 | Invariant branch removal. Test flag outside the loop, never call effect when false. |
| `loopcarry` | XA | G | 2 | 75 | 8 | 3 | Loop load elimination. Carry the prior sum, one new array read per iteration. |
| `vector` | XA | G | 4 | 64 | 8 | 3 | Loop vectorization. Packed four-lane integer additions in the main loop. |
| `version` | XA | C | 2 | 78 | 8 | 3 | Loop versioning. Guard overlap, vectorize disjoint spans, preserve forward overlap and tail. |
| `reduce` | XA | G | 3 | 73 | 8 | 3 | Vector reduction. Packed sums and horizontal finish, including shuffle and add sequences. |
| `slp` | XA | G | 3 | 74 | 8 | 3 | Straight-line vectorization. Four adjacent sums in one packed add. |

### Instruction selection

| Example | CPU | Ref | W | Rank | Cost | Risk | Required result |
|---|---|---|---:|---:|---:|---:|---|
| `divide` | XA | G | 3 | 26 | 2 | 2 | Constant division. Multiply and shift, no hardware divide or helper. |
| `quotient` | XA | G | 2 | 42 | 2 | 2 | Quotient and remainder sharing. One divide produces both results. |
| `rotate` | XA | G | 2 | 12 | 1 | 1 | Rotate idiom. Single roll or ror. |
| `swap` | XA | G | 2 | 13 | 1 | 1 | Byte reversal. Single bswap or rev. |
| `indexload` | XA | G | 3 | 28 | 2 | 2 | Address folding. One scaled load with no separate address arithmetic. |
| `scale` | XA | G | 3 | 5 | 1 | 1 | Constant multiplication. One lea or shifted add for 9x. |
| `extract` | XA | G | 2 | 9 | 1 | 1 | Bit extraction. At most shift and mask on X, one ubfx on A. |
| `compare` | XA | G | 3 | 21 | 2 | 2 | Flag reuse. Branch on subtraction flags without a new test. |
| `product` | A | G | 2 | 11 | 1 | 1 | Fused integer multiply-add. Single madd. |
| `pairload` | XA | G | 2 | 40 | 2 | 2 | Memory operands. Fold one load into add on X or use one ldp on A. |
| `postinc` | A | C | 2 | 41 | 2 | 2 | Updating addresses. Post-indexed load advances the pointer in the loop. |
| `aligned` | X | C | 1 | 62 | 2 | 2 | Alignment facts. One aligned 16-byte load (movdqa) for the four inputs. |

### Allocation and machine code

| Example | CPU | Ref | W | Rank | Cost | Risk | Required result |
|---|---|---|---:|---:|---:|---:|---|
| `leaf` | XA | G | 3 | 29 | 2 | 2 | Leaf frame elimination. No stack adjustment or frame traffic. |
| `coalesce` | XA | G | 3 | 45 | 4 | 2 | Move coalescing. Two arithmetic instructions, no register copies. |
| `cold` | XA | G | 2 | 65 | 4 | 3 | Shrink wrapping. No save, restore or frame adjustment on the nonzero path. |
| `slots` | XA | G | 2 | 67 | 4 | 3 | Stack coloring. Same address for both 64-byte arrays. |
| `pressure` | XA | G | 4 | 47 | 4 | 3 | Live ranges across calls. Preserve the partial result in a register across effect, allowing ABI saves. |
| `schedule` | XA | G | 2 | 77 | 8 | 3 | Scheduling. Issue the second load before completing the first quotient. |
| `remat` | XA | G | 2 | 43 | 2 | 2 | Constant rematerialization. Recreate 333 at the XOR without saving it over the call. |

## Scope of the union

Group repeated GCC tree, IPA and RTL passes and LLVM IR and machine
passes by result. For example, early CSE, FRE, GVN and machine CSE can
all satisfy the common-expression row. PRE has a separate example
because the product is available on only one incoming path. Scalar
promotion, SROA and private argument reduction have different boundaries.
Inlining an indirect call earns the direct-call row only if the known
target replaces dispatch. The noinline helpers isolate IPA effects.

- Count alias, escape, dominance, loop, range and effect analyses through
  the transformations consuming their facts. Rebuilding SSA, loop
  rotation, canonicalization, legalizing instructions, verification and
  pass scheduling get no separate points for internal representation.
- Keep expensive vectorization, runtime versioning, PRE, interprocedural
  specialization, stack coloring and scheduling in the denominator.
  Alignment-specific SSE loads apply to X. Baseline A has no corresponding
  aligned-only load. Integer fused multiply-add and post-indexed scalar
  loads apply to A. The X baseline lacks those instruction forms.
- Exclude C++ dispatch, coroutines, OpenMP, optional ISA extensions, LTO,
  profile-driven transforms, fast math, instrumentation, debug metadata
  and linker relaxation. They need different languages, inputs or flags.
- Neither a pass name nor a flag establishes a separate
  capability. Partial inlining, loop distribution beyond idiom recognition,
  function partitioning and spill rematerialization under sustained
  pressure lack isolated witnesses here. Keep these open for review.
  The `remat` row tests only constant materialization across a call.
