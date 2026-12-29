# C17 conformance inventory

Use this index to choose tests, locate the code responsible for a rule
and see what still needs evidence. It covers the six areas in the
[finish plan](TODO.md#a-establish-trustworthy-checks). The release gate
remains open. In particular, plain `c17` has known deviations and
`--strict` is under development. A passing compatibility test can preserve a
deviation intentionally.

Use [POSIX.1-2024 c17](https://pubs.opengroup.org/onlinepubs/9799919799/utilities/c17.html)
for utility requirements and ISO/IEC 9899:2018 for language and library
clause numbers. Annex J.3 indexes implementation choices. Distinguish the
compiler's own behavior from the target ABI, SDK, linker and runtime.

## Using the index

The test IDs below are exact names in the integration binary. For example,

```sh
cargo test --locked --release -p posixutils-cc --test integration -- --list
cargo test --locked --release -p posixutils-cc --test integration -- \
  driver::conformance::inline_and_object_identity --exact
```

On Linux x86-64, `inventory_test_ids_resolve` checks the table IDs against
the compiled test list. Check that the requested test actually ran.
A filtered run with zero matches gives no evidence. Use both
[test configurations](README.md#verification)
for qualification. Record the revision, target, host tools, flags and
skips. Inspect the indicated subcase in a combined test. Other subcases
can exercise unrelated extensions.

| Target | Evidence |
|---|---|
| H | Run natively on Linux x86-64, Linux AArch64 and macOS arm64 where supported. Record each host separately. |
| L | Native Linux, both architectures. The corresponding macOS behavior needs separate qualification. |
| Q | Host execution plus AArch64 Linux via QEMU when available. Require the cross tools on Linux x86-64. |
| T | Compile for the three target triples without linking. |
| S | Inspect x86-64 and AArch64 assembly. |

The target column specifies where to check the row. It does not claim
that every target has passed. Host and target guards still apply. Each
row gives a selected witness and the remaining question. Keep a gap
open if its only evidence is parsing, a macro, or a skipped test.
[Audit F2–F4](audit.md#findings-at-a-glance) have standalone reproducers.

## POSIX utility

`driver/args.rs` and `driver/config.rs` parse options. `main.rs` owns
operand processing, outputs, tool invocation and status. `linkargs.rs`
owns link ordering and library resolution. `token/` owns preprocessing.

| POSIX area | Target | Test ID | Expected observation | Open checks |
|---|---|---|---|---|
| Options, `-D -U -I` | H | `driver::conformance::definitions_and_include_order` | 256 definitions totaling 2,048 bytes contribute to the result. First matching header wins, directory ten is reachable and undefinition wins in both orders. | Repeated values and interaction with predefined names |
| Header search | H | `lex_pp::conformance::preprocessor_local_header_wins_over_builtin` | Quoted local header takes precedence. | Nested relative includes and installed paths |
| `-E`, stdout | H | `lex_pp::conformance::preprocessor_emits_line_markers_for_includes` | Output identifies included files. | Exact marker grammar, multiple operands and write failures |
| `.i` operand | H | `driver::driver_core::driver_fenv_access_survives_preprocessing` | Preprocessed input preserves the upward rounding result. | Direct versus split diagnostics and trigraph modes |
| `-c`, object naming | H | `driver::driver_core::driver_dash_c_names_one_object_per_source` | Separate source operands produce separate objects. | Object names across directories |
| `-o`, default output | H | `driver::driver_core::driver_links_objects_without_dash_o` | Object inputs link to the default executable. | Replacement of existing outputs and directory errors |
| `-O 0`, `-O 1` | H | `driver::conformance::inline_and_object_identity` | Both levels produce the same address and result across translation units. | Inspect disabled optimization passes at level zero |
| `-G` with and without `-c`, `-B dynamic`, `-R`, permissions | L | `driver::conformance::shared_object_and_executable_mode` | Link a shared object using a global. Find it via the tenth `-L`, call it at runtime and create a fresh executable with mode 0750 under umask 027. | Multiple runtime paths, more masks and native Darwin linking |
| `-g` | L | `driver::debug_info::codegen_debug_qualifiers_are_modifier_dies` | Debug entries encode type qualifiers. | Debugger lookup across optimized units |
| `-s` | H | `driver::driver_core::driver_dash_s_strips_symbols` | Remove symbols from a linked executable. | Object-only output and debugger interactions where specified |
| Operand order, `-l` | H | `driver::driver_core::driver_library_order_is_significant` | Reversing libraries changes which definition wins. | Mixed explicit archive and shared library operands |
| Archive search | H | `driver::driver_core::driver_library_named_before_its_user_does_not_resolve` | A library searched too early leaves the later reference unresolved. | Repeated search and cyclic dependencies |
| Standard libraries | L | `driver::conformance::library_interfaces` | Link and call interfaces separately with `-l c`, `m`, `rt`, `pthread` and `xnet`. | Remaining interfaces and installed environment |
| Lex and yacc | H | `driver::driver_core::driver_finds_every_standard_library` | All seven names link an empty program. | Check availability on each SDK. |
| Generator libraries | H | `driver::conformance::generator_library_fallback` | Exercise both main functions, yywrap, yyerror, overrides and search order. | Run [installed tools](scripts/c17_generators.sh) per release host |
| Library overrides | H | `driver::driver_core::driver_prefers_a_supplied_standard_library` | Honor an explicit search path. | Multiple directories with competing versions |
| Errors and stderr | H | `driver::driver_core::driver_still_fails_on_a_missing_ordinary_library` | Missing ordinary library gives nonzero status. | Check diagnostics and output cleanup for each tool failure |
| Consequences of errors | H | `driver::driver_core::driver_continues_past_a_failing_operand` | Fail overall but compile the valid later operand. | Multiple independent diagnostics |
| Mixed .c and .i | H | `driver::conformance::strict_mixed_operands` | Compile, link and run. Preserve hard-linked source and suppress output after late errors. | Read-only directories |
| Link suppression | H | `driver::conformance::failed_input_preserves_output` | A bad operand yields a diagnostic and failure. A valid main does not replace an existing output. | Link driver launch failures |
| Output protection | H | `driver::gcc_flags::driver_rejects_output_same_as_input` | Reject a destructive output alias and preserve the input. | Permission failures |
| Environment | H | `driver::driver_core::driver_honors_tmpdir_and_cleans_up` | Use the requested temporary directory and remove scratch files. | Locale, signal cleanup and installed tool discovery |

Exclude combinations whose result POSIX leaves unspecified, such as a
joint `-g -s` policy, from mandatory pass criteria. Treat nonstandard
options like `-B static` as compatibility behavior.

## Valid translation and execution

The source paths in this and subsequent tables are relative to `cc/`.
The expected result describes a defined input. A fixture that compares
with another compiler is useful only where the specification or selected
target contract fixes the answer.

| C17 | Owner | Target | Test ID | Expected observation | Open checks |
|---|---|---|---|---|---|
| 5.1.1.2, 6.4 | `driver/`, `strings.rs` | H | `driver::driver_core::strict_translation_and_names` | Strict translation handles all nine trigraphs, includes, splicing and .i input. | Wider spelling and source character coverage |
| 6.10.8, 7.1.3 | `token/` | T | `lex_pp::std_dialect::strict_predefined_namespace` | Check every predefined name and explicit -D overrides. | Header macros after inclusion |
| 4, 5.1.1.2, 5.2.1 | `pipeline.rs`, `token/` | H | `lex_pp::literals::c17_trigraphs_work_when_enabled` | Explicit trigraph mode translates all nine forms. | Splicing in directives and comments |
| 5.1.1.2, 6.4.2 | `token/lexer.rs` | H | `lex_pp::identifiers::c99_extended_identifier_across_a_line_splice` | Spliced identifier retains its identity. | Other source encodings and file boundaries |
| 5.1.2.2, 7.22, 7.24 | `main.rs`, target startup and libc | Q | `driver::conformance::hosted_execution` | Check argument sentinel, indirect sort and callback, overlapping move and implicit success on falling off main. | Interactive stream behavior |
| 5.1.2.2, 7.22 | Startup, libc | H | `driver::conformance::strict_startup_and_termination` | Preserve arguments including spaces and empty strings, allow modification, run exit handlers in reverse and flush streams. | Abnormal termination |
| 5.2.4.1 | `token/`, `parse/`, `ir/` | H | `lex_pp::translation_limits::c99_translation_limits_mega` | One C17 program combines 15 includes, 4,095 macros and external names, 127 arguments, 1,023 members, enumerators and cases, and the other minimum sizes and depths. | Repeat on each native stack and SDK |
| 5.2.4.2 | `include/`, `target.rs` | H | `lex_pp::stdlib_headers::c99_limits_h_mega` | Integer limits agree with the target. | Publish complete numerical limits per ABI |
| 6.10, 6.5, 6.7 | `token/`, `parse/`, `ir/` | H | `driver::conformance::strict_preprocessing_and_scope` | Check recursive macros, inactive includes, file and line control, UCNs, generic selection, VLA typedefs and compound literal reuse via both input paths. | Other execution encodings |
| 6.10.1–2 | `token/preprocess_directive.rs` | H | `lex_pp::conformance::preprocessor_logical_and_short_circuits` | Untaken expression does not issue a division diagnostic. | Header search through symlinks |
| 6.10.3 | `token/` | H | `lex_pp::conformance::preprocessor_pasted_macro_name_takes_arguments_from_the_file` | Rescan a pasted name together with following tokens. | Long recursive replacement lists |
| 6.10.4–6.10.9 | `token/`, `os/` | H | `lex_pp::macros::preprocessor_pragma_stdc_mega` | Recognize STDC pragma forms. | Check effects, line control, error directives and namespace separately |
| 6.1, 6.2.1–4 | `parse/`, `symbol.rs` | Q | `types_decls::declarations::c89_tag_scope_everywhere_mega` | Resolve shadowed tags in the correct scopes. | Thread storage duration |
| 6.2.5–8, 6.7.2 | `types.rs` | H | `types_decls::conformance_cases::types_decls_conformance_suite` | Aligned objects, offsets and anonymous member selection agree. | All compatible and composite type combinations |
| 6.3 | `types.rs`, `ir/linearize.rs` | H | `exprs_ops::expressions::c99_expressions_conversions_mega` | Defined integer and floating conversions give expected values. | Boundary values, signedness and excess precision |
| 6.4 | `token/lexer.rs`, `parse/` | H | `lex_pp::literals::c11_literals_mega` | Preserve literal values and character widths. | Universal character names, escapes and concatenation boundaries |
| 6.5 | `parse/expression.rs`, `ir/` | H | `exprs_ops::conformance_cases::exprs_ops_conformance_suite` | Short-circuit and comma expressions execute only the sequenced effects. | Aliasing, pointer bounds and effective types |
| 6.5.1.1 | `parse/`, `types.rs` | H | `exprs_ops::generic::c11_generic_mega` | Select the compatible generic association. | Nested associations |
| 6.6 | `constexpr.rs` | H | `init::initializers_static::c99_initializers_static_folding_mega` | Static initializers retain folded values. | Address constants, overflow and translation-time rounding |
| 6.7.1–5 | `parse/`, `types.rs` | H | `types_decls::alignment::c11_alignment_mega` | Alignment requests affect layout. | Restrict, atomic qualifiers, storage and function specifiers |
| 6.7.6–8 | `parse/declarator.rs`, `ir/` | H | `exprs_ops::c99_features::c99_features_vla_mega` | Runtime array extents survive evaluation. | Variably modified typedefs, prototype scope and parameter adjustment |
| 6.7.9–10 | `parse/`, `ir/` | H | `init::brace_elision::c99_designator_chain_mega` | Designators reach the intended subobject. | Override side effects and static assertion constraints |
| 6.8.1–6 | `parse/stmt_check.rs`, `ir/linearize.rs` | H | `control_flow::statements::c89_control_flow_mega` | Branches, loops, jumps and returns reach the expected paths. | Converted case values and lifetime on every scope exit |
| 6.8.4.2 | `constexpr.rs`, `ir/linearize_stmt.rs` | Q | `simd_fp::rounding_math::fenv_translation_constants` | Dynamic rounding leaves case bounds and asm immediates intact. | Overflow and conversion across targets |
| 6.5.2.2, 6.8.6.4, 6.9.1 | `ir/`, `arch/` | H | `abi_calls::functions::c89_functions_mega` | Calls return the expected results. | Aggregate, prototype and cross-compiler ABI boundaries |
| 6.7.4, 6.9 | `symbol.rs`, `ir/`, linker | H | `driver::conformance::inline_and_object_identity` | Three units share one object. Inline and external definitions have matching behavior. | More declaration orders and tentative definitions |

## Required diagnostics

Apply 5.1.1.3 to a translation unit with a syntax or constraint violation.
Require a diagnostic. A warning may suffice. Check severity, location and
status against the selected policy separately. Use one defect per input
and a legal neighbor. Do not run invalid programs as result oracles.

| C17 | Owner | Target | Test ID | Expected observation | Open checks |
|---|---|---|---|---|---|
| 6.5–6.8 | `parse/` | H | `driver::conformance::strict_constraint_boundaries` | Exercise converted duplicate labels, nested variably modified typedefs, zero-width fields and variadic arity with legal neighbors. | Additional declaration contexts |
| 6.4.3 | `token/` | H | `lex_pp::conformance::preprocessor_forbidden_ucn_is_reported_once` | Diagnose the forbidden universal character name once. | Include and macro origin |
| 6.10.3 | `token/` | H | `lex_pp::conformance::preprocessor_incompatible_redefinition_is_diagnosed` | Report an incompatible macro redefinition. | Identical spellings, whitespace and system headers |
| 6.5.2.2 | `parse/` | H | `types_decls::constraints_core_diag::diagnostics_call_arity_mismatch_is_rejected` | Diagnose an argument count mismatch with a prototype. | Variadic and old-style declaration boundaries |
| 5.1.1.3 | `parse/` | H | `driver::conformance::strict_extension_diagnostics` | Check each extension separately for default silence, strict warning, promotion and source location. | Continue auditing extensions beyond the 22 cases |
| 6.5.3.4 | `parse/expression.rs` | H | `control_flow::jumps_and_characters_diag::diagnostics_sizeof_of_an_incomplete_type_is_rejected` | Diagnose incomplete operand type. | Check variably modified types |
| 6.7.2.1 | `parse/`, `types.rs` | H | `types_decls::conformance_cases::types_decls_inline_diag_constraints` | Diagnose negative and excessive bit-field widths on the marked lines. | Distinguish zero-width unnamed fields |
| 6.7.2.4, 6.7.3 | `parse/` | H | `types_decls::constraints_core_diag::diagnostics_atomic_qualifier_on_array_or_function_typedef_is_rejected` | Diagnose invalid atomic qualification. | Valid adjacent pointer forms |
| 6.7.6.2 | `parse/declarator.rs` | H | `types_decls::constraints_core_diag::diagnostics_plain_vla_is_accepted` | Accept the valid neighboring VLA. | Prototype scope and adjusted parameter bounds |
| 6.8.4.2 | `parse/stmt_check.rs` | H | `types_decls::constraints_core_diag::diagnostics_duplicate_switch_labels_are_rejected` | Diagnose duplicate cases or defaults. | Cross-target enum widths |
| 6.8.6.1 | `parse/stmt_check.rs` | H | `control_flow::jumps_and_characters_diag::diagnostics_jump_into_variably_modified_scope_is_rejected` | Reject an inward jump across a variably modified declaration. | Jump exits requiring cleanup |
| 6.7.4 | `parse/`, `diag.rs` | H | `types_decls::inline_static_reference_diag::inline_definition_may_not_update_a_file_scope_static` | Diagnose a forbidden reference with internal linkage. | Confirm consistent severity in each mode |

## Library and conditional facilities

`builtin_headers.rs` supplies the files in `include/`. The target supplies
the remaining headers and libc. Check declarations in isolation, then
check emitted calls and addresses. An accepted header alone leaves the
runtime contract open. A missing optional facility is acceptable only
when the target's feature declarations permit its absence.

| C17 | Owner | Target | Test ID | Expected observation | Open checks |
|---|---|---|---|---|---|
| 7.1.2, 7.2–7.30 | Headers and SDK | L | `driver::conformance::hosted_headers_twice` | Each of 28 headers other than threads parses twice as the first include in its own unit. | Darwin and mixed header order |
| 7.1.3, 7.31 | Headers, `os/` | H | `lex_pp::stdlib_headers::c99_headers_declare_only_their_own_names` | Check the sampled namespace boundaries. | Reserved and future names for every header, F2 |
| 7.1.4, 7.12, 7.22 | `builtins.rs`, `rtlib.rs`, libc and libm | L | `driver::conformance::library_interfaces` | Call strtol and sqrt through volatile function pointers. | Library fallback and macro suppression for all replaceable calls |
| 7.3, 7.25 | `include/`, `ir/`, libm | H | `lex_pp::c11_headers::c17_tgmath_mega` | Type-generic dispatch handles real and complex inputs. | Every precision, imaginary values where supported |
| 7.6 | `constexpr.rs`, `ir/` | Q | `simd_fp::rounding_math::fenv_condition_flags` | Conditions and casts preserve observable flags on evaluated paths. | Wider exception coverage |
| 7.6, Annex F | `float.rs`, `ir/`, libm | Q | `simd_fp::rounding_math::fenv_access_rounding_and_exceptions` | Directed rounding survives inlining and discarded expressions set observable flags. | B1. Exceptional operands, contraction and all advertised IEC guarantees |
| 7.6, 7.12 | `parse/library_builtin.rs`, `ir/` | Q | `simd_fp::rounding_math::fenv_library_calls` | sqrt and fma honor runtime rounding and inexact flags. | Remaining libm operations |
| 7.6, 7.12 | `ir/`, libm | Q | `simd_fp::rounding_math::fenv_exceptional_library_operands` | Check rounding functions, invalid roots, guarded evaluation and signed zero. | Host differences in exception behavior |
| 7.7–10, 7.15, 7.18–21 | Headers, `types.rs`, libc | H | `lex_pp::c11_headers::c17_headers_mega` | Check integer types, format interoperability and long double round trips. | Alternative tokens, alignment macros, Boolean values, stream errors and full limits |
| 7.13 | `ir/`, `arch/`, libc | H | `control_flow::setjmp::misc_setjmp_mega` | Nonlocal returns deliver the expected control flow. | Signal interactions and register preservation |
| 7.16 | `ir/`, `arch/` | H | `abi_calls::varargs::va_copy_from_a_parameter_in_a_loop` | Each copy traverses its arguments independently. | Cross-library calling conventions, variadic aggregates and stack alignment |
| 7.17, 5.1.2.4 | `include/stdatomic.h`, `arch/`, runtime | Q | `atomics::c11_atomics::c11_atomics_everywhere_mega` | Compare atomic values and return values with explicit expectations. | Memory orders, lock-free claims and race-free multithread cases |
| 7.23 | `include/stdnoreturn.h`, `parse/` | H | `types_decls::c11_core::c11_noreturn_mega` | Accept the macro and keyword and run the returning branch. | Exercise termination through the nonreturning function |
| 7.26 | `token/preprocess.rs`, SDK | H | `lex_pp::c11_headers::c11_no_threads_macro_agrees_with_the_host` | Thread availability agrees with header lookup. | Cross sysroots and header-only installations |
| 7.26 | libc and thread runtime | L | `driver::conformance::advertised_threads` | When enabled, include twice, create a thread and join with result 42. | Count disabled branch as unavailable. Cover synchronization, TLS and Darwin separately |
| 7.28–30 | Headers, libc | H | `lex_pp::stdlib_headers::c99_wint_t_matches_the_platform` | Check the target wide integer type. | Unicode conversions, locales and classification |
| 7.2, 7.4, 7.11 | SDK and libc | Q | `driver::conformance::hosted_execution` | Re-including assert after removing NDEBUG restores evaluation. Initial C locale uses decimal point and uppercases a. | Further classifications and locale changes |
| 7.5, 7.14, 7.27–30 | Target libc | L | `driver::conformance::strict_runtime_interfaces` | Verify ERANGE, signal delivery, TIME_UTC and both directions of C locale UTF-16/32 conversion. | Other locales and macOS |
| 7.5, 7.14, 7.27 | SDK, libc | L | `driver::conformance::hosted_headers_twice` | Check header usability only. | Darwin SDK availability |

### Feature claims

Check with `c17 -dM -E - </dev/null` for each target and actual sysroot.
Recheck after changing headers, ABI or floating-point options.

| C17 area | Target | Test ID | Current default and follow-up |
|---|---|---|---|
| 6.10.8.1 | T | `driver::conformance::target_choices` | Hosted C17, version 201710L. Check date/time lengths. File and line follow #line in the scope test. |
| 6.10.8.2 | H | `lex_pp::c11_headers::c17_conditional_feature_macros` | ISO 10646 advertises 201706L and UTF-16/32 macros are 1. The test checks presence and UTF flags. Verify code units, conversion routines and repertoire. |
| 6.10.8.3, F | H | `lex_pp::c11_headers::c17_conditional_feature_macros` | Annex F and G macros are absent. Recheck host libm, conversions and exception behavior before advertising either. |
| 6.10.8.3, G | H | `lex_pp::c11_headers::c17_does_not_claim_annex_g_complex` | IEC 559 complex is unclaimed. Keep ordinary complex arithmetic in scope. |
| 6.10.8.3, K | H | `driver::driver_core::driver_dash_dm_dumps_macro_definitions` | Check the dump mechanism. The three target probes also check absence of Annex K and L claims. Verify after SDK headers. |

The absence of `__STDC_NO_ATOMICS__`, `__STDC_NO_COMPLEX__` and
`__STDC_NO_VLA__` leaves those features in scope. Check the tests above
and the VLA row. `__STDC_NO_THREADS__` depends on header discovery.
Check `__STDC_MB_MIGHT_NEQ_WC__` against the execution encoding.
The default Linux dump omits `__STDC_ANALYZABLE__` and
`__STDC_LIB_EXT1__`. Recheck Annex L and K availability per SDK.

## Implementation-defined choices

Record what the implementation does before asking whether it meets its
documentation obligations. Use these defaults for the three baseline
targets. Changing ABI or dialect flags can change an answer.

| Default | Linux x86-64 | Linux AArch64 | macOS arm64 |
|---|---|---|---|
| Data model | LP64 | LP64 | LP64 |
| Plain char | signed | unsigned | signed |
| Floating radix and evaluation method | 2, 0 | 2, 0 | 2, 0 |
| Float and double precision in bits | 24, 53 | 24, 53 | 24, 53 |
| DECIMAL_DIG | 21 | 36 | 17 |
| wchar_t size in bytes | 4 | 4 | 4 |
| Long double precision in bits | 64 | 113 | 53 |
| Long double size and alignment in bytes | 16 | 16 | 8 |

| J.3 index | Owner | Target | Test ID | Observed choice or check | Still to document |
|---|---|---|---|---|---|
| 1 Translation | `diag.rs` | H | `lex_pp::conformance::preprocessor_diagnostic_in_a_header_names_the_include_chain` | Include chain accompanies the diagnostic. | Diagnostic identification and location policy for all phases |
| 2 Environment | `main.rs`, OS | H | `driver::driver_core::driver_honors_tmpdir_and_cleans_up` | Host assembler and link driver use temporary files. | Startup arguments, termination status, signals, interactive streams and hosted dependencies |
| 3 Identifiers | `strings.rs`, `token/` | H | `lex_pp::translation_limits::c99_translation_limits_mega` | Internal names distinct at character 63, external names at 31. | Upper limits, extended names and linker significance |
| 4 Characters | `target.rs`, lexer | T | `driver::conformance::target_choices` | Eight-bit bytes, ASCII A, UTF-8 encoding length and plain char as above. | Full source and execution mappings, multicharacter constants and wide encodings |
| 5 Integers | `types.rs`, `constexpr.rs` | T | `driver::conformance::target_choices` | In constant evaluation, signed char conversion of 255 yields −1 and −3 shifted right one yields −2. | Wider conversions and runtime behavior for each representation |
| 6 Floating point | `float.rs`, `target.rs` | T | `driver::conformance::target_choices` | Long double layout and precision as above. | Literal rounding, NaNs, subnormals, accuracy and contractions |
| 7 Arrays and pointers | `types.rs`, ABI | T | `driver::conformance::target_choices` | Object pointers and long occupy eight bytes, int four. | Pointer conversions and bounds on differences |
| 8 Hints | `ir/inline.rs`, allocator | H | `driver::conformance::inline_and_object_identity` | Result independent of whether a call is inlined. | Effect of register and inline hints |
| 9 Records and enums | `types.rs`, ABI | H | `types_decls::conformance_cases::types_decls_conformance_suite` | Verify field offsets and requested alignment. | Bit-field units, allocation order, plain int fields, enumeration types and padding |
| 10 Qualifiers | `ir/`, `arch/` | S | `opt::memopt_asm::memopt_a_discarded_volatile_read_is_still_performed` | A discarded volatile read still emits a load. | Access widths, aggregates and volatile assignment |
| 11 Preprocessing | `token/`, `os/` | H | `lex_pp::conformance::preprocessor_dash_i_wins_over_builtin` | Explicit include paths precede bundled headers. | Per-OS default paths, header-name mapping, pragmas and predefined extensions |
| 12 Library functions | Host runtime | H | `lex_pp::stdlib_headers::c99_wint_t_matches_the_platform` | Check wide integer correspondence. | Record target libc version, locale, error handling and stream behavior |
| 13 Architecture | `target.rs`, `types.rs` | T | `driver::conformance::target_choices` | Check the default models and alignment above. | Object sizes, alignment limits, byte order and ABI-specific exceptions |

## Compatibility and extensions

These tests describe the default invocation. Keep their results separate
from strict conformance evidence. For extensions that violate a syntax
rule or constraint, B3 calls for a diagnostic under `--strict` and rejection
with `-pedantic-errors`. A reserved spelling does not by itself imply a
diagnostic obligation.

| C17 | Owner | Target | Test ID | Default observation | Open checks |
|---|---|---|---|---|---|
| 4, 5.1.1.2 | `pipeline.rs` | H | `lex_pp::literals::c17_trigraphs_are_off_by_default` | Leave trigraphs off. | Keep --strict separate |
| 6.10.8, 7.1.3 | `os/`, preprocessor | H | `lex_pp::std_dialect::c17_always_predefines_the_unreserved_os_macros` | Linux defines linux and unix. Darwin defines neither. | Recheck new OS targets |
| 6.5.1 | `parse/expression.rs` | H | `exprs_ops::stmt_expr::misc_stmt_expr_mega` | GNU statement expressions execute. | Check evaluated local declarations |
| 6.7.4, 6.9 | `parse/`, `ir/` | H | `driver::driver_core::driver_fgnu89_inline_flips_which_inline_emits_a_body` | Explicit GNU inline mode changes definition emission. | Verify interaction with strict mode |
| 4, 6.10.8 | `driver/` | H | `lex_pp::std_dialect::c17_version_macro_is_c17_whatever_std_says` | Accepted standard spellings retain the C17 version. | Recheck new standard spellings |

Use [the finish plan](TODO.md#b-close-the-observed-semantic-gaps) for
remediation. Before closing a row, replace its open checks with named
evidence for each applicable target. An absent test, unavailable feature
or unsupported platform must remain explicit.
