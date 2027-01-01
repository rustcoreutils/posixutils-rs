# C17 implementation-defined behavior

This document records the ISO/IEC 9899:2018 Annex J.3 implementation-defined
choices, numeric limits, optional facility claims, and host dependencies for
`c17` on its three baseline targets: Linux x86-64, Linux AArch64, and macOS
arm64.

Use `c17 --strict` when strict C17 translation rules, predefined namespace
isolation, and pedantic extension diagnostics are required. Plain `c17` keeps
GNU/Clang compatibility defaults; see [NONPOSIX.md](../NONPOSIX.md#c17) and
[conformance.md](conformance.md).

## Baseline target data models and numeric limits

All three baseline targets use the LP64 data model (`short` 16-bit, `int`
32-bit, `long` 64-bit, `long long` 64-bit, object and function pointers
64-bit), little-endian byte order, two's complement signed integers with no
trap representations, and 8-bit bytes (`CHAR_BIT == 8`).

| Property | Linux x86-64 | Linux AArch64 | macOS arm64 |
|---|---|---|---|
| Triple | `x86_64-linux-gnu` | `aarch64-linux-gnu` | `aarch64-apple-darwin` |
| Object format / symbol prefix | ELF64 / none | ELF64 / none | Mach-O / `_` |
| Plain `char` | signed (`-128..127`) | unsigned (`0..255`) | signed (`-128..127`) |
| `wchar_t` type and width | `int` (32-bit) | `unsigned int` (32-bit) | `int` (32-bit) |
| `wint_t` type and width | `unsigned int` (32-bit) | `unsigned int` (32-bit) | `int` (32-bit) |
| `int64_t` underlying type | `long` | `long` | `long long` |
| `int_fast16_t` / `int_fast32_t` | `long` / `long` | `long` / `long` | `short` / `int` |
| `size_t` / `ptrdiff_t` | `unsigned long` / `long` | `unsigned long` / `long` | `unsigned long` / `long` |
| `sig_atomic_t` | `int` (32-bit) | `int` (32-bit) | `int` (32-bit) |
| `max_align_t` / `__BIGGEST_ALIGNMENT__` | 16 bytes | 16 bytes | 16 bytes |
| `FLT_RADIX` / `FLT_EVAL_METHOD` | `2` / `0` | `2` / `0` | `2` / `0` |
| `float` (`MANT_DIG` / `DIG` / `DECIMAL_DIG`) | 24 / 6 / 9 | 24 / 6 / 9 | 24 / 6 / 9 |
| `double` (`MANT_DIG` / `DIG` / `DECIMAL_DIG`) | 53 / 15 / 17 | 53 / 15 / 17 | 53 / 15 / 17 |
| `long double` format | x87 80-bit extended | IEEE binary128 | IEEE binary64 |
| `long double` size / alignment | 16 / 16 bytes | 16 / 16 bytes | 8 / 8 bytes |
| `LDBL_MANT_DIG` / `LDBL_DIG` / `DECIMAL_DIG` | 64 / 18 / 21 | 113 / 33 / 36 | 53 / 15 / 17 |
| `LDBL_MIN_EXP` / `LDBL_MAX_EXP` | `-16381` / `16384` | `-16381` / `16384` | `-1021` / `1024` |

Integer limits in `<limits.h>` match two's complement widths:
`SCHAR_MIN = -128`, `SCHAR_MAX = 127`, `UCHAR_MAX = 255`,
`SHRT_MIN = -32768`, `SHRT_MAX = 32767`, `USHRT_MAX = 65535`,
`INT_MIN = -2147483648`, `INT_MAX = 2147483647`, `UINT_MAX = 4294967295U`,
`LONG_MIN = LLONG_MIN = -9223372036854775807L - 1`,
`LONG_MAX = LLONG_MAX = 9223372036854775807L`,
`ULONG_MAX = ULLONG_MAX = 18446744073709551615UL`.
`MB_LEN_MAX` is supplied by the host C library (default fallback `16`).

## Optional facilities and feature macros

Run `c17 --strict -dM -E - </dev/null` on the target to inspect active
predefined macros.

- **In scope (unclaimed `__STDC_NO_*__`)**: C17 hosted environment
  (`__STDC__ == 1`, `__STDC_HOSTED__ == 1`, `__STDC_VERSION__ == 201710L`),
  variable-length arrays, complex arithmetic (`_Complex`), and C11 atomics
  (`<stdatomic.h>`). All integer and pointer lock-free macros report `2`
  (always lock-free) on x86-64 and AArch64.
- **Unicode (`6.10.8.2`)**: `__STDC_ISO_10646__` is `201706L`;
  `__STDC_UTF_16__` and `__STDC_UTF_32__` are `1`.
- **Threads (`7.26`)**: `__STDC_NO_THREADS__` is omitted when `<threads.h>`
  resolves in the target include search path (glibc on Linux) and defined to
  `1` otherwise (such as macOS SDKs without `<threads.h>`).
- **Unclaimed annexes**: `__STDC_IEC_559__`, `__STDC_IEC_559_COMPLEX__`,
  `__STDC_ANALYZABLE__`, and `__STDC_LIB_EXT1__` are not predefined by `c17`.
  IEC 559 Annex F/G and Annex K/L are outside the compiler's conformance claim.

## Annex J.3 implementation-defined behavior

### J.3.1 Translation

Diagnostics are written to `stderr` in `file:line:col: severity: message`
format, where `severity` is `error`, `warning`, or `note`. When a diagnostic
originates in an included header, `c17` prints the `In file included from`
include chain. Under `--strict`, syntax and constraint violations produce
diagnostics; compatibility extensions emit pedantic warnings (`-pedantic-errors`
promotes them to errors). Any error exits with a nonzero status and suppresses
linking and destructive replacement of existing outputs.

### J.3.2 Environment

- **Hosted startup (`5.1.2.2.1`)**: Program startup, `argc`/`argv` setup,
  environment (`environ`), and `main` return termination are provided by the
  host C runtime (`crt*.o` and `libc`). Falling off `main` returns `0`.
  `argv` strings are writable and `argv[argc]` is `NULL`.
- **Termination and signals**: `exit`, `_Exit`, `quick_exit`, `abort`, and
  signal handling delegate to the host `libc` and OS kernel.
- **Interactive devices**: Determined by the host `libc` (typically `isatty`
  line buffering on terminals, full buffering on non-interactive streams).
- **Temporary files**: `c17` honors `TMPDIR` for intermediate assembly and
  object files and removes scratch files on both success and failure.

### J.3.3 Identifiers

All characters in internal and external identifiers are significant inside
`c17` (no internal truncation below the system assembler and linker limits,
exceeding the C17 minimums of 63 internal and 31 external characters). Case is
always significant in external names. Extended identifier characters via
UTF-8 source bytes and universal character names (`\uXXXX`, `\UXXXXXXXX`) are
supported per C17 Annex D.

### J.3.4 Characters

- **Source and execution character sets**: UTF-8 / 8-bit ASCII-compatible
  bytes (`CHAR_BIT == 8`). Plain `char` is signed on Linux x86-64 and macOS
  arm64, and unsigned on Linux AArch64 (`-fsigned-char` and `-funsigned-char`
  override the default).
- **Single-byte character constants**: Type `int`, converted as plain `char`
  (sign-extended when `char` is signed, zero-extended when unsigned).
- **Multi-character constants**: Type `int`, packed big-endian one byte per
  character (`val = (val << 8) | byte`), truncated to 32 bits if more than
  four bytes are present.
- **Prefixed character and string literals**: `L'...'` and `L"..."` hold
  Unicode scalar values (`wchar_t`, 32-bit); `u"..."` encodes UTF-16 code
  units (with surrogate pairs above U+FFFF); `U"..."` encodes UTF-32 code
  units; `u8"..."` encodes UTF-8 bytes. A lone universal character name in a
  plain character constant preserves its code point value.
- **Numeric escapes**: Out-of-range hex/octal escapes are diagnosed and
  truncated to the low target unit width.

### J.3.5 Integers

- **Representation**: Exact two's complement with no padding bits or trap
  values for all standard signed and unsigned integer types.
- **Out-of-range signed conversion (`6.3.1.3`)**: Modulo `2^N` wrap-around
  (bit-pattern truncation / reinterpretation), both in constant evaluation
  and at runtime. No signal is raised.
- **Right shift of negative signed integers (`6.5.7`)**: Arithmetic shift
  right (sign bit replicated), e.g., `(-3 >> 1) == -2`, in constant
  evaluation and generated code.
- **Bitwise operations on signed integers**: Operate directly on the two's
  complement bit representation.

### J.3.6 Floating point

- **Formats**: IEEE 754 binary32 (`float`) and binary64 (`double`) on all
  targets; `long double` is x87 80-bit extended on Linux x86-64, IEEE
  binary128 on Linux AArch64, and IEEE binary64 on macOS arm64. Subnormal
  numbers, infinities, signed zeros, and quiet NaNs are supported.
- **Translation-time rounding and `FLT_ROUNDS`**: Floating constants and
  static initializers round to nearest-even at translation time. `FLT_ROUNDS`
  expands to `1` (nearest) to match GCC's `<float.h>`; dynamic rounding
  programs query `fegetround()`.
- **Expression evaluation and contraction**: `FLT_EVAL_METHOD` is `0`
  (evaluate to the range and precision of each type). `c17` does not
  silently fuse separate multiply-add expressions into FMA (`FP_CONTRACT` is
  effectively off).
- **`FENV_ACCESS`**: `#pragma STDC FENV_ACCESS ON` (and `_Pragma`) enables
  dynamic rounding and preserves observable floating-point exceptions across
  the enclosing function and callers into which it is inlined.
- **Conversions**: Out-of-range float-to-integer conversions emit target
  hardware truncation (`cvtt*` on x86-64, `fcvtzs`/`fcvtzu` on AArch64) or
  helper calls for binary128. Narrowing float conversions round according to
  the active rounding mode.

### J.3.7 Arrays and pointers

- **Pointer/integer conversions (`6.3.2.3`)**: Converting a pointer to an
  integer of sufficient width (`uintptr_t`, `intptr_t`, `long`, `unsigned
  long`) or back preserves the flat 64-bit virtual address bit pattern;
  converting to a narrower integer truncates low bits; converting from a
  narrower integer sign- or zero-extends according to the source integer's
  signedness.
- **`ptrdiff_t` and `size_t`**: 64-bit signed `long` and unsigned `unsigned
  long`. Pointer subtraction divides the signed byte difference by the
  element size using arithmetic shift or signed division.

### J.3.8 Hints

- **`register`**: Enforces the C17 constraint that the address (`&`) cannot
  be taken and the variable cannot be declared at file scope; the register
  allocator makes its own placement decisions.
- **`inline`**: Treated as an inlining heuristic hint at `-O1` and above
  while preserving C17 6.7.4 external/inline linkage rules (`-fgnu89-inline`
  selects GNU89 linkage).

### J.3.9 Structures, unions, enumerations, and bit-fields

- **Padding and alignment**: Follows the System V AMD64 ABI on Linux x86-64,
  AAPCS64 on Linux AArch64, and Apple ARM64 ABI on macOS arm64. Padding bytes
  have unspecified values unless zero-initialized.
- **Bit-fields**: Plain `int` bit-fields are signed. Bit-fields are packed
  least-significant-bit first within storage units matching the declared
  type's natural width and alignment. A bit-field that does not fit in the
  remaining bits of the current storage unit starts in the next aligned unit
  (unless `#pragma pack` or `__attribute__((packed))` overrides alignment).
  An unnamed zero-width bit-field (`: 0`) aligns the next member to a new
  storage unit boundary of its type. Integer and enumeration types other
  than `_Bool`/`int` are accepted as bit-field types.
- **Enumerations (`6.7.2.2`)**: Underlying type is `unsigned int` when no
  enumerator is negative and all fit in 32 bits, `int` when any enumerator
  is negative and all fit in `int`, and 64-bit (`unsigned long`/`long` on
  all LP64 targets) when an enumerator exceeds 32-bit range.
  `__attribute__((packed))` selects the smallest integer type holding all
  enumerators.
- **Designated initializer overrides (`6.7.9`)**: Overridden initializer
  expressions are not evaluated at runtime, matching GCC and Clang.

### J.3.10 Qualifiers

- **`volatile`**: Every read or write through a `volatile`-qualified lvalue
  emits a non-elided, non-reordered memory access of the accessed scalar's
  width (1, 2, 4, or 8 bytes; 16 bytes for `long double` / `__int128` /
  128-bit vectors). A discarded `volatile` expression still performs the
  load. Volatile aggregate assignments copy member/word-wise without elision.

### J.3.11 Preprocessing directives

- **Header search order**:
  1. Quoted `#include "file"`: directory of the current source file, then
     `-iquote` directories.
  2. Both quoted and angled `#include <file>`: `-I` directories in
     command-line order, `c17` bundled compiler headers (`float.h`,
     `iso646.h`, `limits.h`, `stdalign.h`, `stdarg.h`, `stdatomic.h`,
     `stdbool.h`, `stddef.h`, `stdint.h`, `stdnoreturn.h`, `tgmath.h`,
     `complex.h`, and target intrinsics), `-isystem` directories, OS
     default system directories, `-idirafter` directories, and (on Linux
     host builds) the host GCC private include directory.
- **Default system include paths** (prefixed by `--sysroot` when set):
  - Linux x86-64: `/usr/local/include`, `/usr/include/x86_64-linux-gnu`,
    `/usr/include`.
  - Linux AArch64: `/usr/local/include`, `/usr/include/aarch64-linux-gnu`,
    `/usr/include`.
  - macOS arm64: `/usr/local/include`,
    `/Library/Developer/CommandLineTools/SDKs/MacOSX.sdk/usr/include`,
    `/usr/include`.
- **Recognized pragmas**: `#pragma once`, `#pragma STDC FENV_ACCESS`
  (`ON`/`OFF`/`DEFAULT`), `#pragma STDC FP_CONTRACT` and
  `#pragma STDC CX_LIMITED_RANGE` (recognized per C17 6.10.6; contraction
  remains off), `#pragma pack(...)`, `#pragma scalar_storage_order`,
  `#pragma weak`, `#pragma push_macro` / `pop_macro`, `#pragma GCC
  visibility push/pop`, and `#pragma GCC diagnostic` (for warning control).
  Unrecognized pragmas are ignored.
- **Predefined macros and extension keywords**: Under `--strict`, `c17`
  defines `__STRICT_ANSI__`, omits unreserved compatibility macros (`linux`,
  `unix`), and disables bare GNU extension keywords (`typeof`, `asm`) so
  they remain ordinary identifiers. In default mode, Linux defines `linux`
  and `unix`; macOS defines neither. `__DATE__` and `__TIME__` are always
  available from the host clock.

### J.3.12 Library functions

Standard library behavior beyond compiler-supplied headers and builtins is
provided by the target C library and math library:

- **Linux (x86-64 and AArch64)**: GNU C Library (`glibc`, `libm`,
  `libpthread`, `librt`) and `libgcc` / compiler runtime helpers for 128-bit
  integer division and AArch64 binary128 soft-float routines.
- **macOS arm64**: Apple `libSystem` (`libc`, `libm`, `libpthread`) and the
  Command Line Tools / Xcode SDK headers.
- **POSIX generator libraries (`-ll`, `-ly`)**: When the host lacks `libl` or
  `liby`, `c17` supplies embedded fallback archives providing default `main`,
  `yywrap`, and `yyerror` hooks; explicit `-L` paths and host libraries take
  precedence.

### J.3.13 Architecture

- **Hardware targets**: 64-bit x86-64 (baseline SSE2) and 64-bit AArch64
  (ARMv8-A baseline with FP/AdvSIMD), both little-endian.
- **Object sizes and alignment**: Maximum object size is `PTRDIFF_MAX`
  (`2^63 - 1` bytes). Fundamental alignment up to `alignof(max_align_t)`
  (16 bytes) is guaranteed; extended `_Alignas` up to `2^28` bytes is
  supported for static and stack objects (stack frames dynamically realign
  when requested alignment exceeds the ABI stack alignment of 16 bytes).
- **ABI exceptions**:
  - macOS arm64 places variadic arguments on the stack after named arguments
    (Darwin AAPCS64 variadic rule) and uses 8-byte `long double`.
  - Linux AArch64 passes and returns 16-byte `long double` in Q registers
    and uses `X8` for indirect aggregate returns.
  - Linux x86-64 follows System V AMD64 eightbyte classification, x87
    return in `st(0)` for `long double`, and hidden pointer in `%rdi` for
    memory-classified returns.

## External toolchain dependencies

`c17` generates native assembly directly and relies on the host toolchain
for:

- System C headers and startup objects (`crt*.o`).
- Target assembler (`as`, or `cc -c` for macOS debug assembly where needed).
- Host link driver (`cc`, overridable via `C17_HOST_CC`) for linking and
  library search queries.
- Host C/math/thread runtime libraries (`libc`, `libm`, `libgcc` /
  `libSystem`).
