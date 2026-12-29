# Optimization measurements

The [rubric](optimization.md) and baseline compiler are pinned at
`ba263867`. Use the common options and references in that guide.
From the repository root run the following on Linux x86-64.

```sh
nice cargo build --locked --release -p posixutils-cc --bin c17
nice cc/scripts/optimization/references.sh --candidate target/release/c17 /tmp/c17-output
```

## Stop decision

At `02c0678a` both targets reached the approved weights. The last
change replaced multiplication by seven inside `stride` with an
unsigned word index increment. The preceding build scored 169 and
173. Stop here. These percentages measure coverage of the approved
examples. They say nothing about relative runtime.

| Area | x86-64 | AArch64 |
|---|---:|---:|
| Front end and scalar values | 50/52 | 50/52 |
| Control flow | 23/27 | 23/27 |
| Memory | 32/34 | 32/34 |
| Calls and translation unit | 13/22 | 13/22 |
| Loops and SIMD | 18/38 | 18/38 |
| Instruction selection | 22/23 | 26/26 |
| Allocation and machine code | 14/18 | 14/18 |
| **Total** | **172/214 (80.37%)** | **176/217 (81.11%)** |

Count 58 of 78 rows on X and 60 of 79 on A. To check the arithmetic
independently, sum all applicable rows ranked 1 through 58 and the
two later baseline successes `inlinecall` and `slots`. All other rows
still miss. The two examples for value numbering share a single score.
The ledger includes a frame-policy correction with zero point change.

The 39 optimization commits and the frame-policy correction added
2,302 net implementation lines through `02c0678a`. Each iteration used
a debug compiler at `-O2`, compared every changed function with its
predecessor and ran both complete observers with IR verification.
Release assembly matched the debug compiler byte for byte at baseline
and at the stopping point. The five safety checks below still hold,
including both reads through potentially aliasing pointers. The added
[boundary test](tests/opt/optimizer.rs) covers wraparound, unaligned
stores, overlapping copies, negative zero and null pointers on zero
trips. A subsequent correction at `4db32c82` counts all instructions
in AArch64 jump tables for branch relaxation.

The largest remaining gap is loop and SIMD coverage. Scoped results
include a zero-based unsigned induction variable, guarded bulk transfers
and a restricted accumulator. The compiler still misses the vector
and general loop transformations marked zero below. The one-time loop
walk caps full-function live-out scans at eight and ends after one
structural rewrite. Jump tables cover dense zero-based 32-bit switches
with 8 to 256 entries. Indirect-branch protection keeps tree dispatch.

## Baseline

Both emitted files passed the observer. Both preserve the second
aliased read, two volatile writes and two reads, two calls to effect
and a branch around the floating division. X emits two locked xadds.
A emits two ldaxr/stlxr retry loops. The untaken division preserved
negative zero and left the divide-by-zero flag clear.

X earned **71/214** and A earned **72/217**, 22 rows each. Count ABI
frame setup separately from copies between arithmetic operations.
An en dash means the technique does not apply. Zero means it missed.

| Example | X | A | Observed assembly |
|---|---:|---:|---|
| **Front end and scalar values** | **35/52** | **35/52** | |
| `literal` | 4 | 4 | 22 in eax or w0. |
| `known` | 2 | 2 | 4, no effect call. |
| `bound` | 2 | 2 | 21, no buffer. |
| `promote` | 4 | 4 | One add of 5 to the argument. |
| `copies` | 4 | 4 | ABI move on X, input register on A. |
| `scalarize` | 3 | 3 | Direct register add, no Pair. |
| `join` | 4 | 4 | Immediate 4, no test. |
| `fpjoin` | 0 | 0 | Both retain a diamond, conversion and multiply. |
| `range` | 4 | 4 | One compare with 7. No call. |
| `bits` | 0 | 0 | Shift, OR and mask remain. |
| `algebra` | 4 | 4 | Both XORs gone. |
| `reassoc` | 0 | 0 | Two adds of 13 precede subtraction. |
| `narrow` | 0 | 0 | X masks three times and extends. A extends twice and masks twice. |
| `common`, `redundant` | 0 | 0 | Each example repeats its multiply. |
| `partial` | 0 | 0 | True path multiplies before and after effect. |
| `unused` | 4 | 4 | Argument returned unchanged. |
| **Control flow** | **7/27** | **7/27** | |
| `deadpath` | 4 | 4 | Neither branch nor call. |
| `thread` | 0 | 0 | Second comparison after the effects. |
| `selectval` | 3 | 3 | cmovnel on X, csel on A. |
| `pointed` | 0 | 0 | Two load sites in separate arms. |
| `table` | 0 | 0 | Six equality comparisons. |
| `membership` | 0 | 0 | Six equality comparisons. |
| `dispatch` | 0 | 0 | Comparison tree with no indexed branch. |
| `sink` | 0 | 0 | Divide precedes the zero test. |
| `merge` | 0 | 0 | Two calls to effect at distinct sites. |
| `layout` | 0 | 0 | Conditional then unconditional branch, cold call first. |
| `fallthrough` | 0 | 0 | Three internal unconditional jumps including one to the next label. |
| **Memory** | **12/34** | **12/34** | |
| `forward` | 0 | 0 | Store followed by a reload of p. |
| `reload` | 0 | 0 | Two reads of p. |
| `overwrite` | 0 | 0 | Both 42 and x are stored. |
| `disjoint` | 0 | 0 | Reload after writing 4. |
| `typed` | 0 | 0 | Reload after floating store. |
| `fields` | 0 | 0 | Reload after offset-four store. |
| `packed` | 0 | 0 | Four byte stores. |
| `smallcopy` | 3 | 3 | Two eight-byte loads and stores, no call. |
| `copychain` | 3 | 3 | Single 32-bit load. |
| `stringlen` | 3 | 3 | Immediate 6. |
| `constdata` | 3 | 3 | Immediate 11 and register add. |
| **Calls and translation unit** | **7/22** | **7/22** | |
| `inlinecall` | 4 | 4 | Multiply by 3 and add 2, no call. |
| `direct` | 3 | 3 | call left@PLT on X, bl left on A. |
| `tail` | 0 | 0 | Returning call to effect. |
| `recur` | 0 | 0 | Calls recur. |
| `specialize` | 0 | 0 | Caller sets second argument to 13. |
| `infer` | 0 | 0 | Two calls to pure. |
| `split` | 0 | 0 | Pair stored and passed to first. |
| `global` | 0 | 0 | Store and common symbol hidden remain. |
| `identical` | 0 | 0 | Separate twin1 and twin2 bodies. |
| **Loops and SIMD** | **0/38** | **0/38** | |
| `invariant` | 0 | 0 | divl or udiv inside the loop. |
| `stride` | 0 | 0 | Multiply by 7 inside the loop. |
| `trip` | 0 | 0 | Back edge and add of 3 remain. |
| `accumulate` | 0 | 0 | Reads and writes p each iteration. |
| `emptyloop` | 0 | 0 | Load removed but counter loop remains. |
| `clearbuf` | 0 | 0 | Scalar store loop. |
| `copyloop` | 0 | 0 | Scalar load and store loop. |
| `unroll` | 0 | 0 | Counter branch after one step. |
| `unswitch` | 0 | 0 | Flag test inside the loop. |
| `loopcarry` | 0 | 0 | Two indexed reads per iteration. |
| `vector` | 0 | 0 | Scalar add loop. |
| `version` | 0 | 0 | Single scalar loop. |
| `reduce` | 0 | 0 | Scalar accumulator. |
| `slp` | 0 | 0 | Four scalar sums. |
| **Instruction selection** | **2/23** | **0/26** | |
| `divide` | 0 | 0 | divl or udiv by 10. |
| `quotient` | 0 | 0 | Two divides. |
| `rotate` | 0 | 0 | Two shifts and OR. |
| `swap` | 0 | 0 | Shifts, masks and ORs. |
| `indexload` | 0 | 0 | Separate shift and address add. |
| `scale` | 0 | 0 | imull or mul by 9. |
| `extract` | 2 | 0 | X shifts by 7 and masks by 31. A does the same without ubfx. |
| `compare` | 0 | 0 | Separate compare after subtract. |
| `product` | – | 0 | A emits mul and add. |
| `pairload` | 0 | 0 | Separate loads and register add. |
| `postinc` | – | 0 | A increments separately from ldr. |
| `aligned` | 0 | – | X loads four words. |
| **Allocation and machine code** | **8/18** | **11/18** | |
| `leaf` | 0 | 0 | X pushes rbp. A saves x29 and x30. |
| `coalesce` | 0 | 3 | X copies edi to eax. A uses w0 for both results. |
| `cold` | 0 | 0 | Both set up frames before testing the input. |
| `slots` | 2 | 2 | Both addresses at rbp−64 on X and x29+48 on A. |
| `pressure` | 4 | 4 | Partial XOR survives in ebx or w19. |
| `schedule` | 0 | 0 | Second load after first divide. |
| `remat` | 2 | 2 | X uses immediate XOR. A materializes 333 after the call. |

## Experiments

Each entry counts net physical implementation lines separately from
test and documentation changes. Scores are cumulative earned points.
Recheck changed assembly and all runtime assertions on each iteration.

| Change | LOC | X / 214 | A / 217 | Evidence |
|---|---:|---:|---:|---|
| fold jumps to the next block in typed LIR | 18 | 74 | 75 | fallthrough now has one conditional and one internal jump on each target. No directive crossed. |
| select scaled adds for small constant products | 81 | 77 | 78 | scale uses lea on x86 and a shifted add on Arm. |
| select AArch64 unsigned bit field extracts | 94 | 77 | 80 | extract becomes ubfx w0, w0, #7, #5. |
| fuse single-use AArch64 multiply and add | 36 | 77 | 82 | product becomes one madd. |
| combine complementary shifts into integer rotates | 67 | 79 | 84 | rotate emits rorl and ror respectively. |
| recognize byte reversals through whole-byte masks and shifts | 63 | 81 | 86 | swap emits one bswap or rev plus moves. |
| remove redundant masks and repeated integer extensions | 29 | 84 | 89 | narrow keeps a single andl or uxtb. |
| reuse dominating integer expressions across calls and branches | 30 | 88 | 93 | common and redundant both retain just one multiply per function. |
| forward integer stores through identical pointer parameters | 37 | 92 | 97 | forward retains the store with no load. Named object forwarding still eliminates Pair in scalarize. |
| reuse repeated integer reads through unchanged pointer parameters | 6 | 96 | 101 | reload now reads p once. |
| lower small switch membership sets to a guarded bit test | 92 | 98 | 103 | membership uses one unsigned guard then btl or variable shift and mask. |
| fold masked bits through constant shifts and bitwise operations | 37 | 101 | 106 | bits returns constant 3 on both CPUs. |
| reuse arithmetic zero flags for equality comparisons | 49 | 104 | 109 | compare branches from subl or subs without another test. |
| dispatch dense zero-based switches through bounded jump tables | 85 | 107 | 112 | dispatch checks 12 entries and jumps by index. Protected indirect branches retain the tree. |
| strength-reduce exact unsigned constant division with a wide product | 70 | 110 | 115 | divide uses 3435973837 and shift 35. The first quotient in schedule still precedes the second load. |
| discard unobservable writes to private integer objects | 68 | 113 | 118 | global has neither a reference nor storage for hidden. |
| fold scaled integer array loads into addressing modes | 87 | 116 | 121 | indexload uses one scaled memory operand. Loop examples still require their own transformations. |
| omit empty frames on register-only integer leaves | 68 | 119 | 124 | leaf uses only xor, add, register moves and return. Frame traffic also disappeared in 23 other examples. |
| cancel common constant offsets across subtraction | 9 | 122 | 127 | reassoc keeps only a subtraction and any return move. |
| eliminate overwritten stores through identical pointer parameters | 25 | 126 | 131 | overwrite stores x once. Non-pure intervening instructions stop the search. |
| lower counted integer zero fills to guarded memset | 204 | 129 | 134 | clearbuf guards zero length and issues one memset outside any cycle. |
| honor explicit frame retention and check frameless stack reports | 17 | 129 | 134 | Both default outputs unchanged. Verified positive and negative flags on both targets. |
| recognize guarded copies through restricted destinations | 30 | 132 | 137 | copyloop uses a zero-trip guard and memcpy. Both bulk idioms respect disabled builtins. |
| retain available loads across stores to disjoint fields | 29 | 135 | 140 | fields reads the first member once across a write to the second. |
| place the likely arm of direct builtin expect conditions first | 16 | 137 | 142 | layout falls through to right. The frame in cold remains. |
| combine integer loads with memory adds or paired loads | 111 | 139 | 144 | pairload uses a memory add on x86 and ldp on Arm. Folded memory operands in typed and disjoint still read twice. |
| select post-indexed AArch64 loads for pointer increments | 47 | 139 | 146 | postinc advances the pointer with ldr w0, [x2], #4. |
| share adjacent quotient and remainder calculations | 56 | 141 | 148 | quotient reuses edx after one divl or consumes one udiv with msub. |
| convert dense constant returns into guarded byte lookups | 85 | 143 | 150 | table uses one unsigned bounds check and one byte lookup indexed by x. |
| coalesce x86 integer leaf results into the return register | 76 | 146 | 150 | coalesce uses leaq and xorl directly in rax. Arm was already at two instructions. |
| hoist invariant integer expressions with proven safe divisors | 83 | 150 | 154 | invariant performs one division in the preheader. Its OR guarantees a nonzero divisor even for zero iterations. |
| delete finite counted loops with no observable work or live results | 13 | 152 | 156 | emptyloop returns n directly without a load or back edge. |
| propagate equal floating encodings and exact integer conversions | 19 | 154 | 158 | fpjoin materializes 6.0 without a branch or multiply. Signed zeros remain distinct. |
| merge adjacent constant byte stores into unaligned integer stores | 69 | 156 | 160 | packed writes 0x04030201 in one four-byte store. |
| select an address before matching conditional loads | 76 | 158 | 162 | pointed uses cmov or csel followed by a single load. The null unchosen arm stays safe. |
| sink single-use division into its consuming branch | 51 | 160 | 164 | sink branches around divl or udiv for zero x. |
| promote restricted loop accumulators with a zero-trip guard | 130 | 163 | 167 | accumulate loads p in the setup block and writes once in the exit block. The zero path skips both. |
| forward loads across writes through independent restricted parameters | 15 | 166 | 170 | disjoint reads p once across the store to q. Potentially aliasing pointers retain the second read. |
| reuse calls to private deterministic integer functions | 80 | 169 | 173 | infer calls pure once and doubles its result. Weak and noipa functions remain excluded. |
| strength-reduce unsigned induction products at their original width | 44 | 172 | 176 | stride advances a 32-bit word index by seven each iteration before widening for the load. |
